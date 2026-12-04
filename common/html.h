#ifndef _ifa_html_H_
#define _ifa_html_H_

#include "common.h"
#include <stdio.h>
#include "vec.h"
#include <string>
#include <vector>

class Sym;
class Fun;
class FA;
class PNode;
class EntrySet;
class CreationSet;
class AEdge;
class MPosition;
class ATypeViolation;
class AVar;
class AType;

extern int ifa_dump_html;
extern int ifa_open_html;
extern int ifa_html_max_size_mb;
extern int ifa_dump_json;

// Set by ifa_explorer_enable: an embedder captures each run's explorer data
// with ifa_explorer_data instead of dump_html writing files.
extern int ifa_explorer_recording;

// True when any explorer output was asked for. Every recording hook in
// ifa/analysis tests this and nothing else, so with no output requested
// the hooks cost one branch each.
inline bool html_telemetry_on() {
  return ifa_dump_html || ifa_dump_json || ifa_open_html || ifa_explorer_recording;
}

// Write <source_fn>.html and/or <source_fn>.json. `source_fn` is the
// program as the user named it (read for the source view, and the explorer
// is written beside it); `cg_base` is where codegen wrote <cg_base>.c /
// .ll -- they differ under pyc -x, whose codegen output lives in the cache.
void dump_html(FA *fa, cchar *source_fn, cchar *cg_base);

// The explorer's data for the run just analyzed, as a value, for an embedder
// that runs IFA many times (langwb records each run). Unlike dump_html it
// reads no files: the caller passes the program's source files (the first is
// the entry; a function's "filename" selects among them) and the generated
// code. The document's phase3_ifa.passes is empty; the passes come
// separately, in order, so they can be stored and served one at a time.
// Pass data is delta-v1, as in the document: a reader rebuilds pass N by
// applying passes 1..N (a keyframe replaces the state). If the run failed
// before liveness was computed, everything recorded counts as live, so a
// failed run still has functions and AVars to show. Recording is reset
// after the call, as after dump_html.
struct IfaExplorerSource {
  std::string path;
  std::vector<std::string> lines;
};
struct IfaExplorerPass {
  int pass = 0;
  bool summary_only = false;
  bool keyframe = false;
  std::string summary_json;
  std::string data_json;  // empty when summary_only
};
struct IfaExplorerData {
  std::string document_json;
  std::vector<IfaExplorerPass> passes;
  bool liveness_computed = true;
};
IfaExplorerData ifa_explorer_data(FA *fa, const std::vector<IfaExplorerSource> &sources,
                                  cchar *cg_lang, const std::vector<std::string> &cg_lines);
// How an embedder presents the explorer page: the defaults are pyc's.
struct IfaExplorerPage {
  std::string brand = "pyc Compiler Explorer";  // header and <title>
  std::string home_href;   // when set, the header links back here
  std::string home_label;  // the link's text (default: "back")
  // CSS appended after the explorer's own: typically overrides of its
  // :root custom properties (explorer.css), which every color goes through.
  std::string theme_css;
};
// The standalone explorer page for `json` (an explorer document, with its
// passes), exactly as dump_html writes it.
std::string ifa_explorer_html(cchar *title, const std::string &json, const IfaExplorerPage &look = {});
// Turns per-run recording for ifa_explorer_data on or off (it also enables
// the FA and inlining event sidecars the explorer reads).
void ifa_explorer_enable(bool on);
// Drops everything recorded for the current run (called by ifa_reset, so a
// run that is not captured cannot leak passes into the next).
void ifa_explorer_reset();
void html_record_fa_pass(FA *fa, int pass);
void html_finalize_fa_pass(FA *fa, int pass);
void html_record_es_split(FA *fa, int stage, cchar *sub_kind, EntrySet *es, AVar *trigger_av, MPosition *avpos,
                          int fsetters, int fmark, const Vec<AEdge *> &before_edges,
                          const Vec<EntrySet *> &before_to, int aes_before,
                          CreationSet *demand_cs = nullptr, ATypeViolation *viol = nullptr,
                          cchar *extra_note = nullptr);
void html_record_cs_split(FA *fa, int stage, cchar *sub_kind, CreationSet *cs, CreationSet *new_cs, bool is_new_cs,
                          const Vec<AVar *> &moved_defs, cchar *sig_or_reason = nullptr,
                          CreationSet *demand_cs = nullptr, AVar *trigger_av = nullptr);
void html_record_const_demand(FA *fa, int stage, EntrySet *es, MPosition *pos, const Vec<CreationSet *> &const_keys,
                              bool has_nonconst, ATypeViolation *why);
void html_record_arity_demote(FA *fa, const Vec<CreationSet *> &group, Sym *common_basic);

void dump_sym_name(FILE *fp, Sym *s);
void dump_fun_list(FILE *fp, Vec<Fun *> &funs);

#endif
