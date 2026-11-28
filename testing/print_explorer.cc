// SPDX-License-Identifier: BSD-3-Clause
// Phase printer for ifa_explorer_data (common/html.h).
//
// Runs FA (and, when it succeeds, clone and liveness, as ifa_analyze does)
// with explorer recording on, then takes the run's data as a value. The
// golden locks what an embedder relies on:
//   - whether liveness was computed (a failed run still shows its
//     functions and AVars: everything recorded counts as live);
//   - the document's source files, its functions and AVars, and that its
//     phase3_ifa.passes is empty (the passes come separately);
//   - each pass: number, summary_only / keyframe, whether it has data.
// Byte sizes and ids are left out (they vary with unrelated changes).

#include "ifadefs.h"

#include "clone.h"
#include "dead.h"
#include "dom.h"
#include "fa.h"
#include "fun.h"
#include "html.h"
#include "ifa.h"
#include "if1.h"
#include "pdb.h"
#include "sym.h"
#include "var.h"
#include "testing/fa_setup.h"
#include "testing/print_explorer.h"

#include <stdio.h>
#include <string.h>

#include <string>


static size_t count(const std::string &s, size_t from, size_t to, const char *needle) {
  size_t n = 0, len = strlen(needle);
  for (size_t at = s.find(needle, from); at != std::string::npos && at < to; at = s.find(needle, at + len)) n++;
  return n;
}

void print_explorer_normalized(FILE *fp, IF1 *p) {
  Vec<Sym *> closures;
  for (Sym *c : p->allclosures) closures.add(c);
  for (Sym *c : closures) {
    if (c == fa_setup_user_entry) continue;
    if (!c->code) continue;
    Fun *f = new Fun(c, FUN_BUILD_ALL);
    if (!c->var) c->var = new Var(c);
    for (Sym *a : c->has) if (!a->var) a->var = new Var(a);
    if (c->ret && !c->ret->var) c->ret->var = new Var(c->ret);
    if (c->cont && !c->cont->var) c->cont->var = new Var(c->cont);
    pdb->add(f);
  }

  fputs(";; phase: explorer\n\n", fp);
  if (!if1->top || !if1->top->fun) {
    fputs("(skipped — no top closure)\n", fp);
    return;
  }

  ifa_explorer_enable(true);
  ifa_live_marked = 0;
  FA *fa = pdb->fa;
  int rc = fa->analyze(if1->top->fun);
  if (rc == 0) rc = clone(fa);
  if (rc == 0) {
    for (Fun *f : fa->funs) build_cfg_dominators(f);
    rc = mark_live_code(fa);
    if (rc == 0) ifa_live_marked = 1;
    // ifa_optimize's first step: Fun::live, which the explorer lists by.
    if (rc == 0) mark_live_funs(fa);
  }
  std::vector<IfaExplorerSource> sources = {{"main.v", {"line one", "line two"}},
                                            {"lib.v", {"lib line"}}};
  IfaExplorerData d = ifa_explorer_data(fa, sources, "LLVM", {"; ir"});
  ifa_explorer_enable(false);

  const std::string &doc = d.document_json;
  size_t p2 = doc.find("\"phase2_cfg\""), p3 = doc.find("\"phase3_ifa\""), p4 = doc.find("\"phase4_cloning\"");
  size_t av = doc.find("\"avar_info\": [", p3);
  size_t ps = doc.find("\"passes\": [", p3);
  bool avars = av != std::string::npos && doc.compare(av + 14, 1, "]") != 0;
  bool passes_empty = ps != std::string::npos && doc.find(']', ps + 11) < doc.find('{', ps + 11);
  fprintf(fp, "(run rc=%d liveness-computed=%d)\n", rc < 0 ? -1 : rc, d.liveness_computed ? 1 : 0);
  fprintf(fp, "(document files=%zu functions=%zu avars=%s passes-in-document=%s)\n",
          count(doc, 0, p2, "\"path\":"), count(doc, p2, p3, "\"cg_name\""), avars ? "yes" : "none",
          passes_empty ? "none" : "some");
  fprintf(fp, "(passes %zu\n", d.passes.size());
  for (const IfaExplorerPass &pass : d.passes) {
    fprintf(fp, "  pass %d summary_only=%d keyframe=%d summary=%s data=%s\n", pass.pass, pass.summary_only,
            pass.keyframe, pass.summary_json.empty() ? "none" : "yes", pass.data_json.empty() ? "none" : "yes");
  }
  fputs(")\n", fp);
  (void)p4;
}
