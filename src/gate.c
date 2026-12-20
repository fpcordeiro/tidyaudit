/* The gate of the pipeline audit: what can be read from memory.
 *
 * A vector does not have to hold its values. R can keep one in a form that
 * works them out when it is asked ("ALTREP"), and packages use that to put
 * work off: readr with `lazy = TRUE` and vroom parse a column of a file when
 * it is first read, and warn then about what does not parse; arrow converts
 * a column when it is first read. Asking such a vector for a value makes the
 * work happen, and that is the script's to decide. So before the audit reads
 * anything of the script's it asks here, and reads only what is readable:
 *
 *   - a vector in R's ordinary form;
 *   - one of R's own deferred forms (a sequence kept as its two ends, a copy
 *     that is put off, the text of numbers), when everything it holds is
 *     readable. Such a vector computes from what is in its two slots and from
 *     nothing else, so both are looked at, whatever each is used for;
 *   - a vector in any other deferred form, only once R can hand out its data
 *     without work: its values are in memory;
 *   - a list, when every element is readable, at any depth;
 *   - and in every case only when the attributes are readable too.
 *
 * Nothing here reads a value, calls into R, or changes the object. A form
 * that is not known is not readable.
 */

#include <string.h>
#include <stdio.h>
#include <R.h>
#include <Rinternals.h>
#include <Rversion.h>
#include <R_ext/Altrep.h>
#include <R_ext/Rdynload.h>

#define PL_READABLE 0
#define PL_DEFERRED 1 /* values not in memory: reading would make them */
#define PL_UNKNOWN  2 /* a form the gate does not know, or nested too deep */

/* Deeper than any table goes. Past it, nothing is said to be readable. */
#define PL_MAX_DEPTH 100

typedef struct {
  int status;
  /* The first deferred form met that is not R's own, in memory or not. */
  const char *package;
  const char *name;
} pl_seen;

static void pl_look(SEXP x, int depth, pl_seen *seen);

/* "Not in memory" is the firmer answer, and stays once given. */
static void pl_raise(pl_seen *seen, int status) {
  if (seen->status == PL_DEFERRED) return;
  if (status == PL_DEFERRED || status > seen->status) seen->status = status;
}

#if R_VERSION >= R_Version(4, 6, 0)

typedef struct {
  pl_seen *seen;
  int depth;
} pl_attr_walk;

static SEXP pl_attr(SEXP tag, SEXP value, void *data) {
  pl_attr_walk *walk = (pl_attr_walk *) data;
  pl_look(value, walk->depth + 1, walk->seen);
  return NULL;
}

static void pl_look_attributes(SEXP x, int depth, pl_seen *seen) {
  if (!ANY_ATTRIB(x)) return;
  pl_attr_walk walk = { seen, depth };
  R_mapAttrib(x, pl_attr, &walk);
}

static const char *pl_class_name(SEXP x) {
  return CHAR(PRINTNAME(R_altrep_class_name(x)));
}

static const char *pl_class_package(SEXP x) {
  return CHAR(PRINTNAME(R_altrep_class_package(x)));
}

#else

static void pl_look_attributes(SEXP x, int depth, pl_seen *seen) {
  for (SEXP a = ATTRIB(x); TYPEOF(a) == LISTSXP; a = CDR(a)) {
    pl_look(CAR(a), depth + 1, seen);
  }
}

/* The class of a deferred vector carries its name and its package as the
   first two of its attributes. */
static const char *pl_class_part(SEXP x, int second) {
  SEXP info = ATTRIB(ALTREP_CLASS(x));
  if (second && TYPEOF(info) == LISTSXP) info = CDR(info);
  if (TYPEOF(info) != LISTSXP || TYPEOF(CAR(info)) != SYMSXP) return "";
  return CHAR(PRINTNAME(CAR(info)));
}

static const char *pl_class_name(SEXP x) { return pl_class_part(x, 0); }
static const char *pl_class_package(SEXP x) { return pl_class_part(x, 1); }

#endif

/* TRUE for the deferred forms of R itself that hold nothing but what is in
   their two slots: sequences, wrappers and the text of numbers. */
static int pl_own_form(const char *package, const char *name) {
  if (strcmp(package, "base") != 0) return 0;
  return strncmp(name, "compact_", 8) == 0 || strncmp(name, "wrap_", 5) == 0 ||
    strcmp(name, "deferred_string") == 0;
}

static void pl_look_deferred(SEXP x, int depth, pl_seen *seen) {
  const char *package = pl_class_package(x);
  const char *name = pl_class_name(x);
  if (pl_own_form(package, name)) {
    pl_look(R_altrep_data1(x), depth + 1, seen);
    pl_look(R_altrep_data2(x), depth + 1, seen);
    return;
  }
  if (seen->package == NULL) {
    seen->package = package;
    seen->name = name;
  }
  /* A list in a deferred form has no data to point at that would say its
     elements exist. */
  if (TYPEOF(x) == VECSXP) {
    pl_raise(seen, PL_UNKNOWN);
    return;
  }
  /* Another form of R's own, which the gate does not know to be harmless. */
  if (strcmp(package, "base") == 0) {
    pl_raise(seen, PL_UNKNOWN);
    return;
  }
  if (DATAPTR_OR_NULL(x) == NULL) pl_raise(seen, PL_DEFERRED);
}

static void pl_look(SEXP x, int depth, pl_seen *seen) {
  if (seen->status == PL_DEFERRED) return;
  if (depth > PL_MAX_DEPTH) {
    pl_raise(seen, PL_UNKNOWN);
    return;
  }
  switch (TYPEOF(x)) {
  case LGLSXP:
  case INTSXP:
  case REALSXP:
  case CPLXSXP:
  case STRSXP:
  case RAWSXP:
    if (ALTREP(x)) pl_look_deferred(x, depth, seen);
    break;
  case VECSXP:
    if (ALTREP(x)) {
      pl_look_deferred(x, depth, seen);
    } else {
      R_xlen_t n = XLENGTH(x);
      for (R_xlen_t i = 0; i < n && seen->status != PL_DEFERRED; i++) {
        pl_look(VECTOR_ELT(x, i), depth + 1, seen);
      }
    }
    break;
  case LISTSXP: {
    /* A pair list does not have to end in NULL: R's deferred text keeps the
       numbers it is made of and an option as one pair. */
    SEXP at = x;
    for (; TYPEOF(at) == LISTSXP && seen->status != PL_DEFERRED; at = CDR(at)) {
      pl_look(CAR(at), depth + 1, seen);
    }
    if (TYPEOF(at) != LISTSXP && at != R_NilValue) pl_look(at, depth + 1, seen);
    /* The attributes of a pair list are not walked: it is not data. */
    return;
  }
  default:
    /* Environments, functions, symbols, calls, expressions, pointers: nothing
       the audit reads values of, and nothing it looks into. */
    return;
  }
  if (seen->status != PL_DEFERRED) pl_look_attributes(x, depth, seen);
}

static void pl_form(const pl_seen *seen, char *into, size_t size) {
  if (seen->package == NULL) {
    into[0] = '\0';
  } else {
    snprintf(into, size, "%s::%s", seen->package, seen->name);
  }
}

/* TRUE when everything in `x` is readable. */
SEXP tidyaudit_in_memory(SEXP x) {
  pl_seen seen = { PL_READABLE, NULL, NULL };
  pl_look(x, 0, &seen);
  return ScalarLogical(seen.status == PL_READABLE);
}

/* TRUE when the attributes of `x` are readable: for a table, its names, its
   row names and its class, whatever its columns are. */
SEXP tidyaudit_attributes_in_memory(SEXP x) {
  pl_seen seen = { PL_READABLE, NULL, NULL };
  pl_look_attributes(x, 0, &seen);
  return ScalarLogical(seen.status == PL_READABLE);
}

/* An element of a table as far as knowing the table again goes: the column
   itself, and for an ordinary list its attributes and not its elements. A
   list column is known by its class and its length, which reads none of
   them. */
static void pl_look_top(SEXP el, pl_seen *seen) {
  if (TYPEOF(el) == VECSXP && !ALTREP(el)) {
    pl_look_attributes(el, 1, seen);
  } else {
    pl_look(el, 1, seen);
  }
}

/* What is to be said of each element of the list `x`, and of its attributes.
 *
 * With `deep` every element is looked through to its end. Without it the
 * elements of an ordinary list among them are not entered: enough to know a
 * table again by, and no more work than the table has columns.
 *
 * NULL when every element is readable and none is or holds a deferred form
 * that is not R's own, and the attributes are readable: nearly always.
 * Otherwise a list of
 *   - the status of each element (0 readable, 1 not in memory, 2 not known),
 *   - the first deferred form met in each that is not R's own, as
 *     "package::class", in memory or not, and "" when there is none,
 *   - the status of the attributes of `x`,
 *   - the status and the form of each element once more, as they are without
 *     `deep`: the same in both kinds of look.
 */
SEXP tidyaudit_look(SEXP x, SEXP deep) {
  if (TYPEOF(x) != VECSXP || ALTREP(x)) return R_NilValue;
  int all = asLogical(deep) == TRUE;
  R_xlen_t n = XLENGTH(x);
  pl_seen own = { PL_READABLE, NULL, NULL };
  pl_look_attributes(x, 0, &own);
  int plain = own.status == PL_READABLE && own.package == NULL;
  if (plain) {
    for (R_xlen_t i = 0; i < n; i++) {
      pl_seen seen = { PL_READABLE, NULL, NULL };
      if (all) pl_look(VECTOR_ELT(x, i), 1, &seen); else pl_look_top(VECTOR_ELT(x, i), &seen);
      if (seen.status != PL_READABLE || seen.package != NULL) {
        plain = 0;
        break;
      }
    }
  }
  if (plain) return R_NilValue;

  SEXP status = PROTECT(allocVector(INTSXP, n));
  SEXP form = PROTECT(allocVector(STRSXP, n));
  SEXP top_status = PROTECT(allocVector(INTSXP, n));
  SEXP top_form = PROTECT(allocVector(STRSXP, n));
  char text[512];
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP el = VECTOR_ELT(x, i);
    pl_seen top = { PL_READABLE, NULL, NULL };
    pl_look_top(el, &top);
    INTEGER(top_status)[i] = top.status;
    pl_form(&top, text, sizeof(text));
    SET_STRING_ELT(top_form, i, mkChar(text));
    /* Only an ordinary list holds more than the look at its top saw. */
    if (all && TYPEOF(el) == VECSXP && !ALTREP(el)) {
      pl_seen seen = { PL_READABLE, NULL, NULL };
      pl_look(el, 1, &seen);
      INTEGER(status)[i] = seen.status;
      pl_form(&seen, text, sizeof(text));
      SET_STRING_ELT(form, i, mkChar(text));
    } else {
      INTEGER(status)[i] = top.status;
      SET_STRING_ELT(form, i, STRING_ELT(top_form, i));
    }
  }
  SEXP out = PROTECT(allocVector(VECSXP, 5));
  SET_VECTOR_ELT(out, 0, status);
  SET_VECTOR_ELT(out, 1, form);
  SET_VECTOR_ELT(out, 2, ScalarInteger(own.status));
  SET_VECTOR_ELT(out, 3, top_status);
  SET_VECTOR_ELT(out, 4, top_form);
  UNPROTECT(5);
  return out;
}

static const R_CallMethodDef pl_routines[] = {
  {"pl_in_memory", (DL_FUNC) &tidyaudit_in_memory, 1},
  {"pl_attributes_in_memory", (DL_FUNC) &tidyaudit_attributes_in_memory, 1},
  {"pl_look", (DL_FUNC) &tidyaudit_look, 2},
  {NULL, NULL, 0}
};

void R_init_tidyaudit(DllInfo *dll) {
  R_registerRoutines(dll, NULL, pl_routines, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
