// make_prims — build-time tool.
//
// Reads `prim_data.dat` (the IF1 primitive table) and writes
// `prim_data.cc` + `prim_data.h`. Invoked from the Makefile; the
// resulting generated source is then compiled into the IFA library.
// Not part of the runtime codegen — moved out of `codegen/` so the
// directory holds only runtime emission code. See AUDIT §11 /
// CODEGEN_PLAN §3.3.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <vector>
#include <stdint.h>

using namespace std;

static FILE *fp = 0;
static FILE *hfp = 0;

char *dupstr(const char *s, const char *e) {
  int l = e - s;
  char *p = (char *)malloc(l + 1);
  memcpy(p, s, l);
  p[l] = 0;
  return p;
}

char *catstr(char *s, char *ss) {
  int l = strlen(s) + strlen(ss) + 1;
  char *x = (char *)malloc(l + 1);
  strcpy(x, s);
  strcat(x, ss);
  return x;
}

struct Line {
  char *name;
  char *string;
  char *nargs;
  char *pos;
  char *nres;
  char *argtypes;
  char *rettypes;
  char *options;
  int index;
};

#define EOF_TOK ((char *)(intptr_t)-1)

typedef char *charp;

char *get(charp &p, int optnum = 0) {
  while (*p && isspace(*p)) p++;
  char *s = p;
  if (optnum && (*p != '-' && !isdigit(*p))) return NULL;
  if (*s == '{') {
    while (*p && *p != '}') p++;
    if (*p) p++;
  } else if (*s == '"') {
    p++;
    while (*p && *p != '"') p++;
    if (*p) p++;
  } else
    while (*p && !isspace(*p)) p++;
  if (!*p) return EOF_TOK;
  if (*s == ';') return NULL;
  return dupstr(s, p);
}

void get_lines(char *b, vector<Line *> &lines) {
  int index = 0;
  while (1) {
    Line *l = new Line;
    l->index = index++;
    do {
      while (*b && isspace(*b)) b++;
      if (*b != '/') break;
      while (*b && *b != '\n') b++;
    } while (*b);
    if ((l->name = get(b)) == EOF_TOK) {
      delete l;
      return;
    }
    if ((l->string = get(b)) == EOF_TOK) return;
    if ((l->nargs = get(b)) == EOF_TOK) return;
    if ((l->pos = get(b)) == EOF_TOK) return;
    if ((l->nres = get(b, 1)) == EOF_TOK) return;
    if ((l->argtypes = get(b)) == EOF_TOK) return;
    if ((l->rettypes = get(b)) == EOF_TOK) return;
    if ((l->options = get(b)) == EOF_TOK) return;
    lines.push_back(l);
  }
}

void declare_data(vector<Line *> &lines) {
  for (auto l : lines) {
    fprintf(hfp, "extern Prim *%s;\n", l->name);
    fprintf(hfp, "#define P_%s %d\n", l->name, l->index);
  }
}

void define_data(vector<Line *> &lines) {
  for (auto l : lines) fprintf(fp, "Prim *%s = 0;\n", l->name);
}

void build_data(vector<Line *> &lines) {
  for (auto l : lines) {
    int nargs = 0;
    char *rets = l->nres;
    if (!rets) rets = (char *)"1";
    fprintf(fp, "  static PrimType %s_arg_types[] = %s;\n", l->name, l->argtypes);
    fprintf(fp, "  static PrimType %s_ret_types[] = %s;\n", l->name, l->rettypes);
    fprintf(fp,
            "  %s = new Prim(%d, %s, \"%s\", %s, %s, %s, %s_arg_types, "
            "%s_ret_types, %s);\n",
            l->name, l->index, l->string, l->name, l->nargs, l->pos, rets, l->name, l->name,
            l->options ? "PRIM_NON_FUNCTIONAL" : "0");
    fprintf(fp, "  n = (char*)if1->strings.put((char*)%s);\n", l->string);
    nargs = atoi(l->nargs);
    nargs -= 2;
    if (nargs < 0) nargs = 0;
    fprintf(fp, "  p->prims.add(%s);\n", l->name);
    fprintf(fp, "  p->prim_map[%d][%s].put(n, %s);\n", nargs, l->pos, l->name);
  }
}

int buf_read(const char *fn, char **buf, int *len) {
  FILE *f = fopen(fn, "r");
  if (!f) return -1;
  fseek(f, 0, SEEK_END);
  *len = ftell(f);
  fseek(f, 0, SEEK_SET);
  *buf = (char *)malloc(*len + 1);
  if (!*buf) {
    fclose(f);
    return -1;
  }
  int r = fread(*buf, 1, *len, f);
  if (r < 0) {
    fclose(f);
    return -1;
  }
  (*len) = r;
  (*buf)[*len] = 0;
  fclose(f);
  return *len;
}

int main(int argc, char *argv[]) {
  int i = 1, len = 0;
  char *buf = NULL;
  vector<Line *> lines;
  const char *fn = 0;
  if (argc < 2)
    fn = "prim_data.dat";
  else
    fn = argv[1];

  if (argc < 1 || buf_read(fn, &buf, &len) < 0) {
    printf("unable to read file '%s' %d\n", argv[i], argc);
    exit(-1);
  }
  get_lines(buf, lines);

  hfp = fopen("prim_data.h", "w");
  fprintf(hfp, "#ifndef _prim_data_H\n");
  fprintf(hfp, "#define _prim_data_H\n\n");
  fprintf(hfp, "class Prim;\n\n");
  declare_data(lines);
  // Every primitive's name, for a front end that must not reuse one.
  fprintf(hfp, "extern const char *const prim_names[];  // nullptr-terminated\n");
  fprintf(hfp, "#endif\n");
  fclose(hfp);

  fp = fopen("prim_data.cc", "w");
  fprintf(fp, "#include \"prim_data_incs.h\"\n\n");
  define_data(lines);
  fprintf(fp, "\nconst char *const prim_names[] = {\n");
  for (auto l : lines) fprintf(fp, "  %s,\n", l->string);
  fprintf(fp, "  nullptr};\n");
  fprintf(fp, "\nvoid prim_init(Primitives *p, IF1 *if1) {\n");
  fprintf(fp, "  char *n;\n");
  build_data(lines);
  fprintf(fp, "}\n");
  fclose(fp);
}
