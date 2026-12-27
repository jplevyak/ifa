#include "ast.h"
#include "builtin.h"
#include "dom.h"
#include "fa.h"
#include "fail.h"
#include "fun.h"
#include "if1.h"
#include "ifa.h"
#include "ifadefs.h"
#include "pattern.h"
#include "pdb.h"
#include "pnode.h"
#include "prim.h"
#include "var.h"

/*
  It is intended that this file contain 2 implementations,
  one based on the AVars and another based on Vars (post concretize_program()).
  Only the former is currently extent.
*/

static int mark_live_again = 0;

static void print_dead(FA *fa) {
  int ndead_pnodes = 0, ndead_vars = 0;
  int nlive_pnodes = 0, nlive_vars = 0;
  char lfn[512];
  strcpy(lfn, fa->fn);
  strcat(lfn, ".dead_log");
  FILE *fp = fopen(lfn, "w");
  fa_dump_types(fa, fp);
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_all_PNodes) if (!p->live) {
      ndead_pnodes++;
      fprintf(fp, "PNode %d %s:%d DEAD\n", p->id, p->code->filename(), p->code->line());
    }
    else nlive_pnodes++;
    for (Var *v : f->fa_all_Vars) if (!v->live) {
      ndead_vars++;
      fprintf(fp, "Var %d:%d %s %s:%d DEAD\n", v->sym->id, v->id, v->sym->name ? v->sym->name : "", v->sym->filename(),
              v->sym->line());
    }
    else nlive_vars++;
  }
  fprintf(fp, "%d PNodes DEAD\n", ndead_pnodes);
  fprintf(fp, "%d Vars DEAD\n", ndead_vars);
  fprintf(fp, "%d PNodes LIVE\n", nlive_pnodes);
  fprintf(fp, "%d Vars LIVE\n", nlive_vars);
  fclose(fp);
}

static void mark_live_avar(AVar *av) {
  if (av->var->sym->is_fake) return;
  av->live = 1;
  av->var->live = 1;
  mark_live_again = 1;
  if (av->var->def) av->var->def->live = 1;
  // Issue 026 Path B: liveness and constness are
  // orthogonal.  An AVar with a single-constant value can
  // still need its backing storage live if any consumer
  // accesses it via struct (the union-receiver case for
  // ivs).  The previous `!get_constant(aav)` short-circuit
  // conflated the two — skipping backward propagation for
  // constants, on the assumption that consumers inline the
  // literal.  For function-locals that assumption held
  // because the producer PNode itself was elided too
  // (writing `5 = _CG_prim_X(...)` would otherwise be a
  // C error since the lval's cg_string IS the literal).
  // For ivs it failed because struct slots are shared
  // across CSs.
  //
  // The right separation: keep liveness independent of
  // constness here, and let the codegen explicitly elide
  // PNodes whose result is constant (see
  // `is_const_folded_send` in cg.cc).
  for (AVar *aav : av->backward) if (aav) {
    if (!aav->live) mark_live_avar(aav);
  }
}

static void mark_live_avars(FA *fa) {
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_all_PNodes) {
      // if a pnode is live, and it is not a function call, it's inputs (rvals)
      // must be live
      Vec<Fun *> *calls = f->calls.get(p);
      // issues/218: a raiser primitive's call is to its raiser, applied with
      // no arguments; its operands are read by the primitive itself.
      bool raiser_prim = p->prim && p->prim->raiser;
      if (p->live && (!calls || raiser_prim)) {
        // issues/022: a `P_prim_await` operand must stay live even
        // when FA has proven the awaited RESULT is a compile-time
        // constant (constant-propagated through the awaited
        // function's body) -- the operand itself is the coroutine
        // handle a real call constructed, and awaiting it is what
        // actually RUNS that coroutine's body (including any side
        // effects). Every other nonfunctional send's "consumer
        // inlines the literal instead" assumption (the `!v->constant`
        // guard below) is sound because evaluating a pure operand and
        // observing its value are the same thing -- for `await`
        // they're not: skipping backward liveness here starved the
        // awaited call's own result Var of a real C variable, so
        // codegen (cg.cc/cg_emit_llvm.cc) had nothing but a bare,
        // orphaned coroutine construction to work with and the
        // suspend/resume never happened at all.
        bool is_await = p->code && p->code->kind == Code_SEND && p->prim && p->prim->index == P_prim_await;
        // An OPAQUE primitive (a registered non-functional one, i.e.
        // __pyc_c_call__) reads its arguments' CONTENTS where FA cannot
        // see it. A list's element store is live only if something
        // downstream reads the element (`forward_live` on the store's
        // tval), so a list whose only reader is a C helper had every
        // store deleted: bytes.join collected its pieces into a list,
        // handed it to _CG_string_join, and joined N empty strings
        // (minpng). Keep the contents of every opaque call's arguments.
        bool opaque = false;
        bool reads_fields = false;
        if (p->code && p->code->kind == Code_SEND && p->prim && p->prim->index == P_prim_primitive &&
            p->code->rvals.n > 1) {
          RegisteredPrim *rp = prim_get(p->code->rvals[1]->name);
          opaque = rp && rp->is_visible && !rp->is_functional;
          reads_fields = rp && rp->reads_fields;
        }
        auto mark_record_fields_live = [&](auto &self, AVar *a, int depth) -> void {
          if (!a || !a->out || depth > 8) return;
          for (CreationSet *cs : a->out->sorted) {
            if (!cs || !cs->sym) continue;
            if (cs->sym->is_meta_type || cs->sym->is_fun) continue;
            if (cs->type && cs->type->type_kind == Type_RECORD) {
              for (AVar *iv : cs->vars) {
                if (iv && !iv->live) {
                  mark_live_avar(iv);
                  self(self, iv, depth + 1);
                }
              }
            }
          }
        };
        int rv_end = prim_operand_end(p->prim, p->rvals.n);
        for (int rv_i = 0; rv_i < rv_end; rv_i++) if (Var *v = p->rvals[rv_i]; is_await || !v->constant) {
          form_AVarMapElem(x, v->avars) {
            AVar *av = x->value;
            if (!av->live) mark_live_avar(av);
            // Containers only (a sym with an element channel): marking a
            // CLASS value's or closure's fields live materialized a type
            // as an expression -- `defaultdict(int)` emitted `f(int64)`
            // (shedskin_examples/life).
            if (opaque && av->out)
              for (CreationSet *cs : av->out->sorted) if (cs && cs->sym && cs->sym->element) {
                if (cs->added_element_var) {
                  AVar *e = get_element_avar(cs);
                  if (e && !e->live) mark_live_avar(e);
                }
                for (AVar *iv : cs->vars) if (iv && !iv->live) mark_live_avar(iv);
              }
            if (reads_fields) mark_record_fields_live(mark_record_fields_live, av, 0);
          }
        }
      }
      // ifa/issues/030: a POLYMORPHIC call site (multiple candidate
      // Funs) must keep its dispatch operand (rvals[0], the
      // callable/receiver value) live even when no candidate's body
      // reads its formals -- the *choice* of callee still depends on
      // the operand's runtime type (e.g. `self.l.val()` where l is
      // N2|N4 and both leaf val()s ignore self: the results differ,
      // so codegen must load self.l and dispatch through its method
      // slot). Without this, the period-load chain goes dead and
      // codegen has no receiver to dispatch on.
      if (p->live && calls && calls->n > 1 && p->rvals.n) {
        Var *v = p->rvals[0];
        if (!v->constant) {
          form_AVarMapElem(x, v->avars) {
            AVar *av = x->value;
            if (!av->live) mark_live_avar(av);
          }
        }
        // issues/223: the operand that chooses may be an ARGUMENT, not
        // rvals[0]: clones of one function split by an argument's class
        // (poly_dispatch_class_plan) or tuple layout (the arity plan) are
        // chosen by testing that argument at the call site. Each clone may
        // have folded the formal to a constant and stopped reading it, as
        // `f(n)` does when every A's `value` is a literal, which left the
        // tested operand dead and the test reading `null`. So keep live
        // every argument at which the candidates' formals differ in type:
        // that is exactly what any dispatch could test there.
        // pyc issues/225: a method call `self.visit(child)` is still the
        // closure call `[closure, child]` here; formal positions index the
        // direct send `[visit, self, child]` the inliner rewrites it to
        // (nil_receiver_var's mapping), so look through the closure.
        Vec<Var *> direct;
        direct_send_rvals(p, direct);
        // pyc issues/254: a direct send (`o + 2`) reads no attribute, but
        // its dispatch calls through the slot of the selector's name in each
        // receiver class, so that slot is read here. `o.__add__(2)` has the
        // attribute read that marks it.
        // One class, or one and None, needs no slot: a null test and a
        // direct call decide it.
        Map<cchar *, Vec<CreationSet *> *> recvs;
        auto add_receivers = [&](cchar *selector, AVar *a) {
          Vec<CreationSet *> *r = recvs.get(selector);
          if (!r) recvs.put(selector, (r = new Vec<CreationSet *>));
          for (CreationSet *cs : a->out->sorted)
            if (cs && cs->sym && !cs->sym->is_meta_type && cs->type && cs->type->type_kind == Type_RECORD && !r->in(cs))
              r->add(cs);
        };
        if (p->rvals[0]->sym && p->rvals[0]->sym->is_symbol && p->rvals.n > 1) {
          form_AVarMapElem(x, p->rvals[1]->avars) add_receivers(p->rvals[0]->sym->name, x->value);
        } else {
          // pyc issues/255: a bound method kept as a value. The object it
          // holds decides, so the closure must keep it even when no method
          // reads its `self` (split_callees loads it). And its
          // first part, which says which method it is (issues/260).
          form_AVarMapElem(x, p->rvals[0]->avars) for (CreationSet *cs : x->value->out->sorted) {
            if (!cs || cs->sym != sym_closure || !cs->vars.n || cs->vars[0]->out->sorted.n != 1) continue;
            Sym *s = cs->vars[0]->out->sorted[0]->sym;
            if (!s) continue;
            if (!cs->vars[0]->live) mark_live_avar(cs->vars[0]);
            if (!s->is_symbol || cs->vars.n != 2) continue;
            if (!cs->vars[1]->live) mark_live_avar(cs->vars[1]);
            add_receivers(s->name, cs->vars[1]);
          }
        }
        for (int i = 0; i < recvs.n; i++) {
          if (!recvs[i].key) continue;
          Vec<Sym *> classes;
          for (CreationSet *cs : *recvs[i].value) if (!classes.in(cs->sym)) classes.add(cs->sym);
          if (classes.n > 1)
            for (CreationSet *cs : *recvs[i].value) {
              AVar *iv = cs->var_map.get(recvs[i].key);
              if (iv && !iv->live) mark_live_avar(iv);
            }
        }
        for (MPosition *pos : calls->v[0]->positional_arg_positions) {
          if (pos->pos.n != 1) continue;
          int i = (int)Position2int(pos->pos[0]) - 1;
          if (i <= 0 || i >= direct.n) continue;
          Var *a = direct[i];
          if (!a || a->constant || (a->sym && a->sym->is_symbol)) continue;
          Sym *t0 = nullptr;
          bool differ = false;
          for (Fun *c : *calls) {
            Var *fv = c ? c->args.get(pos) : nullptr;
            Sym *t = fv ? fv->type : nullptr;
            if (c == calls->v[0]) t0 = t;
            else if (t != t0) differ = true;
          }
          if (!differ) continue;
          form_AVarMapElem(x, a->avars) {
            AVar *av = x->value;
            if (!av->live) mark_live_avar(av);
          }
        }
      }
      // ifa/issues/165: a receiver that may be None, sent a method None
      // does not have, is checked by codegen at the call site -- so it must
      // stay live even when the callee's `self` formal is a constant (the
      // dispatch filter dropped None, leaving e.g. `"x"`, and the callee
      // no longer reads its argument).
      // ifa/issues/184: and through a bound-method closure (`x.m(k)`), the
      // shape a method call has HERE, before the inliner rewrites it.
      if (p->live && calls && calls->n == 1) {
        if (Var *recv = nil_receiver_var(p, calls->v[0])) {
          form_AVarMapElem(x, recv->avars) {
            AVar *av = x->value;
            if (!av->live) mark_live_avar(av);
          }
        }
      }
    }
    for (Var *v : f->fa_all_Vars) {
      if (!v->constant) {
        form_AVarMapElem(x, v->avars) {
          // if an instance variable is live, then the containing object must be
          // live
          AVar *av = x->value;
          if (!av->live) {
            for (CreationSet *cs : *av->out) if (cs) {
              for (AVar *iv : cs->vars) {
                if (iv->live) {
                  mark_live_avar(av);
                  goto Lbreak2;
                }
              }
            }
          }
        Lbreak2:;
        }
      }
    }
  }
}

// Is an AVar within `dist` + 1 forward steps of `v` live? AVar liveness is
// written only by mark_live_avars, so within one mark_live_pnodes the answer
// is a function of (v, dist) and is remembered (0 unknown, 1 no, 2 yes). The
// walk fans out by every contour's forward edges at each step, and every
// dead setter asked again from scratch: 30 s on othello3.
static Map<Var *, int> forward_live_memo[3];

static bool forward_live(Var *v, int dist = 2) {
  if (dist < 0) return false;
  if (int r = forward_live_memo[dist].get(v)) return r == 2;
  bool live = false;
  form_AVarMapElem(x, v->avars) for (AVar *av : x->value->forward) if (av) {
    if (av->live || forward_live(av->var, dist - 1)) {
      live = true;
      goto Ldone;
    }
  }
Ldone:
  forward_live_memo[dist].put(v, live ? 2 : 1);
  return live;
}

bool fassume_loops_terminate = false;
// Signed integer arithmetic wraps, instead of being undefined as in C (langwb).
bool fint_wraps = false;

// FT-38: the tests that leave a loop. Whether a loop ends is observable (a
// loop that never ends hangs the program), so unless the language assumes
// loops finish, a test that can leave a loop is live even when nothing
// after the loop reads what it computed: otherwise `while d == 0 { d =
// f.set; }` on a flag nothing writes is removed and the program ends
// instead of hanging. A loop is natural: a back edge x -> h, with h
// dominating x, and the nodes that reach x without passing h. A test with
// a successor outside such a loop leaves it. (A CFG that isn't reducible
// has loops with no such header; IFA's front ends make structured ones.)
static Vec<PNode *> loop_exit_tests;

static void find_loop_exit_tests(FA *fa) {
  loop_exit_tests.clear();
  for (Fun *f : fa->funs) {
    if (!f) continue;
    for (PNode *x : f->fa_all_PNodes) {
      if (!x || !x->dom) continue;
      for (PNode *h : x->cfg_succ) {
        if (!h || !h->dom || !x->dom->is_dominated_by(h->dom)) continue;
        // The loop of the back edge x -> h.
        Vec<PNode *> body, work;
        body.set_add(h);
        if (body.set_add(x)) work.add(x);
        while (work.n) {
          PNode *n = work.pop();
          for (PNode *p : n->cfg_pred) if (p && body.set_add(p)) work.add(p);
        }
        for (PNode *n : body) {
          if (!n || !n->code || n->code->kind != Code_IF) continue;
          for (PNode *s : n->cfg_succ)
            if (s && !body.set_in(s)) {
              loop_exit_tests.set_add(n);
              break;
            }
        }
      }
    }
  }
}

// FT-38, the same for recursion: a call to a function in a cycle of the
// call graph may not return, so it is live whatever its result. (A call to
// a function that reaches such a call is live already: its callee has a
// live node.) The cycles are the call graph's strongly connected
// components with two functions or more, or a call to itself (Tarjan).
static Vec<Fun *> recursive_funs;

static void find_recursive_funs(FA *fa) {
  recursive_funs.clear();
  Map<Fun *, int> index, low;
  Vec<Fun *> stack;
  Map<Fun *, int> on_stack;
  int next = 1;
  struct Frame { Fun *f; Vec<Fun *> callees; int i; };
  for (Fun *root : fa->funs) {
    if (!root || index.get(root)) continue;
    Vec<Frame *> frames;
    auto push = [&](Fun *f) {
      index.put(f, next);
      low.put(f, next);
      next++;
      stack.add(f);
      on_stack.put(f, 1);
      Frame *fr = new Frame;
      fr->f = f;
      fr->i = 0;
      f->calls_funs(fr->callees);
      frames.add(fr);
    };
    push(root);
    while (frames.n) {
      Frame *fr = frames.last();
      Fun *f = fr->f;
      if (fr->i < fr->callees.n) {
        Fun *g = fr->callees[fr->i++];
        if (!g) continue;
        if (g == f) recursive_funs.set_add(f);
        if (!index.get(g)) push(g);
        else if (on_stack.get(g) && index.get(g) < low.get(f)) low.put(f, index.get(g));
        continue;
      }
      frames.pop();
      if (frames.n) {
        Fun *parent = frames.last()->f;
        if (low.get(f) < low.get(parent)) low.put(parent, low.get(f));
      }
      if (low.get(f) == index.get(f)) {
        Vec<Fun *> scc;
        Fun *g;
        do {
          g = stack.pop();
          on_stack.put(g, 0);
          scc.add(g);
        } while (g != f);
        if (scc.n > 1) for (Fun *x : scc) recursive_funs.set_add(x);
      }
    }
  }
}

static void mark_live_pnodes(FA *fa) {
  for (auto &m : forward_live_memo) m.clear();
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_all_PNodes) {
      if (!p->live) {
        for (Var *v : p->lvals) if (v->live) goto Live;
        if (p->code) switch (p->code->kind) {
            default:
              break;
            case Code_LABEL:
              if (p->cfg_pred.n != 1) for (PNode *x : p->cfg_pred) if (x->live) goto Live;
              break;
            case Code_GOTO:
              if (p->cfg_succ[0]->cfg_pred.n != 1)
                for (PNode *x : f->fa_all_PNodes)  // potentially expensive
                    if (x->live || x == f->exit) if (p->dom->is_dominated_by(x->dom)) goto Live;
              break;
            case Code_SEND:
              // issues/218: a checked index can raise, whatever its result.
              // issues/219: a checked attribute read whose raiser FA did
              // not apply (every receiver's class sets the field when it is
              // constructed) cannot, and is an ordinary read.
              if (p->prim && p->prim->raiser && f->calls.get(p)) goto Live;
              if (p->prim) {
                switch (p->prim->index) {  // handle side effects
                  default:
                    break;
                  case P_prim_reply:
                    for (Var *v : f->rets) if (v->live) goto Live;
                    break;
                  case P_prim_setter: {
                    // issues/219: a store to a field some receiver may lack
                    // marks it set, which a checked read tests, whether or
                    // not the value stored is ever read.
                    if (p->rvals.n > 3 && p->rvals[3]->sym && p->rvals[1]->avars.n) {
                      cchar *nm = p->rvals[3]->sym->name;
                      form_AVarMapElem(x, p->rvals[1]->avars) {
                        AVar *av = x->value;
                        if (av && av->out)
                          for (CreationSet *cs : av->out->sorted)
                            if (cs_field_may_be_unset(cs, nm)) goto Live;
                      }
                    }
                    // tvals can be empty when FA never completed this
                    // send's analysis (programs with type violations
                    // proceed under fruntime_errors); an unanalyzed
                    // setter has no target to keep live.
                    if (p->tvals.n && (p->tvals.v[0]->live || forward_live(p->tvals.v[0]))) goto Live;
                    break;
                  }
                  case P_prim_set_index_object: {
                    if (p->tvals.n && forward_live(p->tvals.v[0])) goto Live;
                    break;
                  }
                }
              } else {
                Vec<Fun *> *calls = f->calls.get(p);
                if (calls) for (Fun *x : *calls) if (x->live) goto Live;
                if (calls && !fassume_loops_terminate)
                  for (Fun *x : *calls) if (x && recursive_funs.set_in(x)) goto Live;
              }
              break;
            case Code_IF:
              if (!fassume_loops_terminate && loop_exit_tests.set_in(p)) goto Live;
              for (PNode *x : f->fa_all_PNodes)  // potentially expensive
                  if (x->live) if (x->dom->is_dominated_by(p->dom))
                      for (PNode *s : p->cfg_succ) if (!x->dom->is_dominated_by(s->dom)) goto Live;
              // The rule above misses a block another branch also reaches:
              // in `if a or b: S`, b's test does not dominate S, yet S runs
              // or not by it. S is control dependent on p exactly when p is
              // in S's reverse dominance frontier.
              if (p->rdom)
                for (PNode *x : f->fa_all_PNodes)
                  if (x->live && x->rdom && x->rdom->front.in(p->rdom)) goto Live;
              break;
          }
        continue;  // handle fall through non-live
      Live:
        p->live = 1;
        f->live = 1;
        mark_live_again = 1;
      } else if (!f->live) {
        f->live = 1;
        mark_live_again = 1;
      }
    }
  }
}

static void mark_initial_dead_and_alive(FA *fa, int init = 0) {
  for (Fun *f : fa->funs) {
    f->live = init;
    for (Var *v : f->fa_all_Vars) {
      v->constant = get_constant(v);
      v->live = init;
      for (int i = 0; i < v->avars.n; i++)
        if (v->avars[i].key) v->avars[i].value->live = false;
      if (v->type) {  // mark all instance variables not live
        for (CreationSet *cs : v->type->creators) if (cs) { for (AVar *iv : cs->vars) iv->var->live = init; }
      }
    }
    for (PNode *p : f->fa_all_PNodes) {
      p->live = init;
      if (p->code && p->code->kind == Code_SEND && p->prim &&
          (p->prim->index == P_prim_await || p->prim->index == P_prim_yield)) {
        // issues/014: `yield`'s result is unused in v1 scope (no
        // .send()), same shape as an await whose result is discarded
        // -- but the yield itself is never dead: it's the entire
        // reason the generator's coroutine body exists.
        p->live = 1;
      }
      // ifa/issues/184: an attribute read that can find None raises there,
      // so it is never dead even when its result is unused or folded to a
      // constant (`print(x.f)` with A.f always 3 printed 3). Live, its
      // receiver stays live too (mark_live_avars), so codegen can test it.
      if (nil_period_receiver(p)) p->live = 1;
      if (p->code && p->code->kind == Code_SEND && p->prim && p->prim->index == P_prim_primitive) {
        cchar *name = p->code->rvals[1]->name;
        RegisteredPrim *rp = prim_get(name);
        if (rp && rp->is_visible) p->live = 1;
      }
    }
  }
  // ifa/issues/212: the outside caller of an exported function reads its
  // result, as a live call would. After every reset above: a later
  // function's reset clears the instance variables of the types it holds,
  // which would undo a field this marks live.
  // Only the contour the root edge enters: another clone serves the
  // program's own calls, whose results are live only if read.
  for (AEdge *e : fa->export_edges) {
    Fun *f = e->to->fun;
    f->live = 1;
    if (f->sym->export_ret)
      for (Var *v : f->rets)
        if (AVar *av = make_AVar(v, e->to); !av->live) mark_live_avar(av);
  }
}

void mark_live_types(FA *fa) {
  for (CreationSet *cs : fa->css) cs->type->type_live = 0;
  for (CreationSet *cs : fa->css) if (cs->type && cs->type->creators.n) {
    for (CreationSet *x : cs->type->creators) {
      for (AVar *av : x->defs) if (av) if (av->var->live && !cs->type->type_live) cs->type->type_live = 1;
    }
  }
}

int mark_live_code(FA *fa) {
  mark_initial_dead_and_alive(fa);
  if (!fassume_loops_terminate) {
    find_loop_exit_tests(fa);
    find_recursive_funs(fa);
  } else {
    loop_exit_tests.clear();
    recursive_funs.clear();
  }
  do {
    mark_live_again = 0;
    mark_live_avars(fa);
    mark_live_pnodes(fa);
  } while (mark_live_again);
  mark_live_types(fa);
  if (ifa_verbose > 2) print_dead(fa);
  return 0;
}

// ifa/issues/055: the propagation below can mark a callee live that is
// NOT in fa->funs -- that list holds only the functions the LAST pass
// reached (collect_results builds it from entry_set_done), while
// `f->calls` names every callee FA ever resolved at a live PNode. The
// old rebuild filtered the OLD list, so such a function stayed live and
// UNLISTED, and every per-function structure keyed on fa->funs then read
// null for it. Three crashes, one cause:
//
//   optimize/dom.cc     only fa->funs get a Dom      -> null succ entry
//   optimize/inline.cc  only covered funs get a      -> null loop_node
//                       loop_node
//   codegen/cg.cc       only fa->funs get a name     -> fputs(NULL) on
//                                                       a live call
//
// Latent: it needs a function that is live but absent from the final
// pass's reached set, which is why it surfaced only once PYC_CSSPLIT
// raised the contour count (pystone). Rebuilding from every function
// seen live -- not from the incoming list -- makes fa->funs agree with
// the `live` flags it just computed.
void mark_live_funs(FA *fa) {
  for (Fun *f : fa->funs) f->live = 0;
  if1->top->fun->live = 1;
  Vec<Fun *> seen;
  for (Fun *f : fa->funs) if (f) seen.set_add(f);
  seen.set_add(if1->top->fun);
  // ifa/issues/212: an exported function is a root, as the top is: the
  // clone its root edge enters. Another clone is live only if called.
  for (AEdge *e : fa->export_edges) e->to->fun->live = 1;
  int changed = 1;
  while (changed) {
    changed = 0;
    // Snapshot: `seen` grows inside the loop, and it is a set-mode Vec
    // (iterating one yields its empty slots as nulls, hence the guards).
    Vec<Fun *> cur;
    for (Fun *f : seen) if (f) cur.add(f);
    for (Fun *f : cur) {
      if (!f->live) continue;
      for (PNode *p : f->fa_all_PNodes) if (p->live) {
        Vec<Fun *> *fns = f->calls.get(p);
        if (fns) for (Fun *x : *fns) if (x && !x->live) {
            x->live = 1;
            seen.set_add(x);
            changed = 1;
          }
        // A function passed to a primitive that may call it (an external
        // callback, RegisteredPrim::calls_functions) is live: its address
        // is its value, whether or not the program calls it too.
        if (p->code && p->code->kind == Code_SEND && p->prim && p->prim->index == P_prim_primitive &&
            p->rvals.n > 1 && p->rvals[1]->sym && p->rvals[1]->sym->name) {
          RegisteredPrim *rp = prim_get(p->rvals[1]->sym->name);
          if (rp && rp->calls_functions)
            for (int i = 2; i < p->rvals.n; i++) {
              Sym *t = p->rvals[i] ? p->rvals[i]->type : nullptr;
              Fun *x = t ? t->fun : nullptr;
              if (x && !x->live) {
                x->live = 1;
                seen.set_add(x);
                changed = 1;
              }
            }
        }
      }
    }
  }
  fa->funs.clear();
  for (Fun *f : seen) if (f && f->live) fa->funs.add(f);
  qsort_by_id(fa->funs);  // collect_results' order, kept deterministic
}

// -------------------------------------------------------------
// Constant-condition dead-branch elimination primitives -- see
// dead.h's declarations for the full rationale.
// -------------------------------------------------------------

void mark_var_constant(Var *v, Sym *constant_sym) {
  if (v) v->sym = constant_sym;
}

static void reclaim_var_producer(Var *v) {
  if (!v || !v->def) return;
  if (v->uses.n > 1) return;  // still needed by another consumer
  PNode *def = v->def;
  if (!def->live) return;  // already handled -- avoid redundant work
  def->live = 0;
  for (Var *rv : def->rvals) reclaim_var_producer(rv);
}

void reclaim_dead_producer_chain(Var *v) {
  if (!v || !v->def) return;
  PNode *def = v->def;
  def->live = 0;
  for (Var *rv : def->rvals) reclaim_var_producer(rv);
}

/*
  INCOMPLETE VAR BASED VERSION
*/

#if 0
static void 
mark_live_vars(FA *fa) {
  for (Fun *f : fa->funs) {
    for (PNode *p : f->fa_all_PNodes) {
      // if a pnode is live, it's inputs (rvals) must be live
      if (p->live) {
        for (Var *v : p->rvals) {
          if (!v->live) {
            v->live = 1;
            mark_live_again = 1;
          }
        }
    }
    for (Var *v : f->fa_all_Vars) {
      // if an instance variable is live, then the containing object must be live
      if (!v->live && v->type)
        for (CreationSet *cs : v->type->creators) if (cs) {
          for (AVar *iv : cs->vars) {
            if (iv->var->live) {
              v->live = 1;
              mark_live_again = 1;
            }
          }
        }
      }
    }
  }
}

static void
mark_types_live(FA *fa) {
  for (CreationSet *cs : fa->css)
    if (cs->type && cs->type->creators.n) {
      for (CreationSet *x : cs->type->creators) {
        for (AVar *av : x->defs) if (av)
          if (av->var->live)
            cs->type->type_live = 1;
      }
    }
}

static void 
mark_initial_dead_and_alive(FA *fa, int init = 0) {
  for (Fun *f : fa->funs) {
    f->live = init;
    for (Var *v : f->fa_all_Vars) {
      v->live = INIT;
      if (v->type) { // mark all instance variables not live
        for (CreationSet *cs : v->type->creators) if (cs) {
          for (AVar *iv : cs->vars)
            iv->var->live = init;
        }
      }
    }
    for (PNode *p : f->fa_all_PNodes) {
      p->live = init;
      if (p->code && p->code->kind == Code_SEND && p->prim &&
          (p->prim->index == P_prim_await || p->prim->index == P_prim_yield)) {
        // issues/014: see the identical guard above in this file.
        p->live = 1;
      }
      // ifa/issues/184: an attribute read that can find None raises there,
      // so it is never dead even when its result is unused or folded to a
      // constant (`print(x.f)` with A.f always 3 printed 3). Live, its
      // receiver stays live too (mark_live_avars), so codegen can test it.
      if (nil_period_receiver(p)) p->live = 1;
      if (p->code && p->code->kind == Code_SEND && p->prim && p->prim->index == P_prim_primitive) {
        cchar *name = p->code->rvals[1]->name;
        RegisteredPrim *rp = pdb->fa->primitive_transfer_functions.get(name);
        if (rp && rp->is_visible)
          p->live = 1;
      }
    }
  }
  for (CreationSet *cs : fa->css)
    cs->type->type_live = init;
}

int 
mark_dead_code(FA *fa) {
  mark_initial_dead_and_alive(fa);
  do {
    mark_live_again = 0;
    mark_live_vars(fa);
    mark_live_pnodes(fa);
  } while (mark_live_again);
  mark_types_live(fa);
  if (ifa_verbose > 2)
    print_dead(fa);
  return 0;
}
#endif
