#ifndef _prim_data_H
#define _prim_data_H

class Prim;

extern Prim *prim_operator;
#define P_prim_operator 0
extern Prim *prim_period;
#define P_prim_period 1
extern Prim *prim_setter;
#define P_prim_setter 2
extern Prim *prim_pow;
#define P_prim_pow 3
extern Prim *prim_mult;
#define P_prim_mult 4
extern Prim *prim_div;
#define P_prim_div 5
extern Prim *prim_mod;
#define P_prim_mod 6
extern Prim *prim_add;
#define P_prim_add 7
extern Prim *prim_subtract;
#define P_prim_subtract 8
extern Prim *prim_lsh;
#define P_prim_lsh 9
extern Prim *prim_rsh;
#define P_prim_rsh 10
extern Prim *prim_less;
#define P_prim_less 11
extern Prim *prim_lessorequal;
#define P_prim_lessorequal 12
extern Prim *prim_greater;
#define P_prim_greater 13
extern Prim *prim_greaterorequal;
#define P_prim_greaterorequal 14
extern Prim *prim_equal;
#define P_prim_equal 15
extern Prim *prim_notequal;
#define P_prim_notequal 16
extern Prim *prim_and;
#define P_prim_and 17
extern Prim *prim_xor;
#define P_prim_xor 18
extern Prim *prim_or;
#define P_prim_or 19
extern Prim *prim_land;
#define P_prim_land 20
extern Prim *prim_lor;
#define P_prim_lor 21
extern Prim *prim_assign;
#define P_prim_assign 22
extern Prim *prim_apply;
#define P_prim_apply 23
extern Prim *prim_by;
#define P_prim_by 24
extern Prim *prim_seqcat;
#define P_prim_seqcat 25
extern Prim *prim_plus;
#define P_prim_plus 26
extern Prim *prim_minus;
#define P_prim_minus 27
extern Prim *prim_not;
#define P_prim_not 28
extern Prim *prim_lnot;
#define P_prim_lnot 29
extern Prim *prim_deref;
#define P_prim_deref 30
extern Prim *prim_cast;
#define P_prim_cast 31
extern Prim *prim_strcat;
#define P_prim_strcat 32
extern Prim *prim_ref;
#define P_prim_ref 33
extern Prim *prim_primitive;
#define P_prim_primitive 34
extern Prim *prim_reply;
#define P_prim_reply 35
extern Prim *prim_make;
#define P_prim_make 36
extern Prim *prim_vector;
#define P_prim_vector 37
extern Prim *prim_new;
#define P_prim_new 38
extern Prim *prim_clone;
#define P_prim_clone 39
extern Prim *prim_clone_vector;
#define P_prim_clone_vector 40
extern Prim *prim_isinstance;
#define P_prim_isinstance 41
extern Prim *prim_issubclass;
#define P_prim_issubclass 42
extern Prim *prim_index_object;
#define P_prim_index_object 43
extern Prim *prim_set_index_object;
#define P_prim_set_index_object 44
extern Prim *prim_meta_apply;
#define P_prim_meta_apply 45
extern Prim *prim_destruct;
#define P_prim_destruct 46
extern Prim *prim_coerce;
#define P_prim_coerce 47
extern Prim *prim_merge;
#define P_prim_merge 48
extern Prim *prim_merge_in;
#define P_prim_merge_in 49
extern Prim *prim_type_assert;
#define P_prim_type_assert 50
extern Prim *prim_len;
#define P_prim_len 51
extern Prim *prim_sizeof;
#define P_prim_sizeof 52
extern Prim *prim_sizeof_element;
#define P_prim_sizeof_element 53
extern Prim *prim_typeof;
#define P_prim_typeof 54
extern Prim *prim_typeof_element;
#define P_prim_typeof_element 55
// Real-identity comparison (CPython `is` semantics on
// non-None operands).  Lowers to pointer equality in C
// codegen.  Issue 028 step 4 — the previous `__is__`
// method dispatch on `__pyc_any_type__` returned False
// unconditionally and silently broke `z is z.next`-style
// single-node-ring checks in mutable data structures.
extern Prim *prim_is;
#define P_prim_is 56
extern Prim *prim_await;
#define P_prim_await 57
extern Prim *prim_copy;
#define P_prim_copy 58
// issues/014: `yield expr` inside a generator function -- lowers to
// co_yield in cg.cc (is_generator), same non-functional/one-arg shape
// as prim_await above (which it's modeled on directly).
extern Prim *prim_yield;
#define P_prim_yield 59
// Python's id(): the operand's address as an int64 (heap objects) or
// its value bits (unboxed scalars -- diverges from CPython's
// every-int-is-an-object identity, fine for the identity-comparison
// idiom id(a) == id(b)). Exposed as `def id(x)` via __pyc_primitive__
// in __pyc__/05_builtins.py (issue 025: timsort, pylife).
extern Prim *prim_id;
#define P_prim_id 60
// (index 62 was prim_tuple_lt/prim_tuple_eq -- removed once tuple
// __lt__/__eq__ became plain-Python constant-index folds, issue 069.)

// issues/110: the DYNAMIC-LENGTH counterpart of prim_make. Given an
// iterable, produce a tuple CreationSet whose generic ELEMENT is seeded
// from that iterable's element, rather than one field per fixed
// argument. Populating the element is what makes tuple_able() false, so
// clone.cc lays the CreationSet out as a list -- variable length, known
// element type -- which is the representation a dynamic `tuple(xs)`
// needs and which shedskin spells `tuple<T>`. Reuses freed index 61.
extern Prim *prim_make_seq;
#define P_prim_make_seq 61
// Every primitive's name (nullptr-terminated), for a front end that
// must not reuse one.
extern const char *const prim_names[];
// issues/219: the name of a class value. Hand-added at the end, as
// make_seq was, so no index moves.
extern Prim *prim_class_name;
#define P_prim_class_name 62
// issues/219: does an object have the attribute a selector names. Appended
// the same way.
extern Prim *prim_has_attr;
#define P_prim_has_attr 63
extern Prim *prim_to_symbol;
#define P_prim_to_symbol 64
#endif
