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
 *     without work: its values are in memory. Never once what it is made of
 *     is gone, nor while the session closes, when it may be;
 *   - a list or an expression vector, when every element is readable, at any
 *     depth;
 *   - a call, a formula, a pair list, when everything written into it is;
 *   - a function, when its arguments' defaults and its body are, as it was
 *     written, compiled or not;
 *   - and in every case only when the attributes are readable too, which for
 *     an object with slots are its slots.
 *
 * That is everything R goes through when it copies a value, compares two,
 * or takes a part of one, which is all the audit does with a value it may
 * read. R does none of that to what an environment holds, nor to what an
 * external pointer or a weak reference keeps: two of those are the same only
 * when they are the very same one. So they are not entered, and what they
 * hold does not make the value that holds them unreadable. The audit, for
 * its part, hands no value of the script's to anything that does enter them
 * (serialising one would).
 *
 * Anything else (a promise, compiled code on its own, a type R may add) is
 * not said to be readable: the gate allows what it knows, and nothing by
 * default.
 *
 * Nothing here reads a value, runs code of the script's, or changes the
 * object. A long look can be interrupted.
 */

#include <limits.h>
#include <string.h>
#include <stdio.h>
#include <stdint.h>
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

/* How much one look takes in before the gate starts to remember where it has
   been: more than nearly any table holds. */
#define PL_REMEMBER_AFTER 65536

/* What has been looked through already in one look: everything that holds
   something else, or carries an attribute. */
typedef struct {
  SEXP *slots;
  size_t size; /* a power of two, or 0 before the first one is kept */
  size_t used;
} pl_set;

typedef struct {
  int status;
  /* The first deferred form met that is not R's own, in memory or not. */
  const char *package;
  const char *name;
  /* How much has been looked at, and what need not be looked at twice. */
  size_t looked;
  pl_set met;
} pl_seen;

/* Set while the audit is ended by its session closing (see
   tidyaudit_closing()). */
static int pl_closing = 0;

/* TRUE when `x`, a vector in a package's deferred form, has nothing left to
   be asked for: the handle on what it is made of is empty, and it has no
   values of its own. A package lets go of what it holds when the session
   closes, and code of the script's can still run after that, in a finalizer,
   with the audit on. A column of arrow asked for its data then takes the
   whole process down, and nothing can catch it. */
static int pl_gone(SEXP x) {
  SEXP slot = R_altrep_data1(x);
  return TYPEOF(slot) == EXTPTRSXP && R_ExternalPtrAddr(slot) == NULL &&
    R_altrep_data2(x) == R_NilValue;
}

/* TRUE when the values of `x`, a vector in a package's deferred form, are in
   memory. Asking calls the package, so nothing is asked of a vector that has
   nothing left, nor of any while the session closes on the audit. */
static int pl_made(SEXP x) {
  return !pl_closing && !pl_gone(x) && DATAPTR_OR_NULL(x) != NULL;
}

static pl_seen pl_fresh(void) {
  pl_seen seen;
  memset(&seen, 0, sizeof(seen));
  seen.status = PL_READABLE;
  return seen;
}

static void pl_look(SEXP x, int depth, pl_seen *seen);

static size_t pl_slot(SEXP x, size_t size) {
  uint64_t h = (uint64_t) (uintptr_t) x;
  h = (h >> 4) * UINT64_C(0x9E3779B97F4A7C15);
  return (size_t) (h >> 20) & (size - 1);
}

static void pl_keep(pl_set *set, SEXP x) {
  size_t i = pl_slot(x, set->size);
  while (set->slots[i] != NULL) i = (i + 1) & (set->size - 1);
  set->slots[i] = x;
  set->used++;
}

/* TRUE when `x` was looked through before in this look. Otherwise it is on
 * record from now on.
 *
 * One object can be reached in many ways: a list that holds another twice,
 * which holds a third twice, is 3 lists and 4 ways to the last, and 30 such
 * lists are a thousand million ways. The same goes for a vector with two
 * attributes that are such vectors, and one long list held many times over
 * is as much work each time. What a second way finds is what the first
 * found, so an object is looked through once. Nothing is remembered until a
 * look has taken in more than nearly any table holds, which keeps the
 * ordinary look as cheap as it was; from there on the work is bounded by how
 * much there is. The memory is R's, and goes when the call returns.
 */
static int pl_met(pl_seen *seen, SEXP x) {
  if (seen->looked <= PL_REMEMBER_AFTER) return 0;
  pl_set *set = &seen->met;
  if (set->size == 0 || 2 * (set->used + 1) > set->size) {
    size_t size = set->size == 0 ? 1024 : 2 * set->size;
    pl_set grown = { (SEXP *) R_alloc(size, sizeof(SEXP)), size, 0 };
    memset(grown.slots, 0, size * sizeof(SEXP));
    for (size_t i = 0; i < set->size; i++) {
      if (set->slots[i] != NULL) pl_keep(&grown, set->slots[i]);
    }
    *set = grown;
  }
  size_t i = pl_slot(x, set->size);
  while (set->slots[i] != NULL) {
    if (set->slots[i] == x) return 1;
    i = (i + 1) & (set->size - 1);
  }
  set->slots[i] = x;
  set->used++;
  return 0;
}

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

/* TRUE when `x`, which is no string of characters, carries an attribute. */
#if R_VERSION >= R_Version(4, 6, 0)
# define PL_CARRIES(x) ANY_ATTRIB(x)
#else
# define PL_CARRIES(x) (ATTRIB(x) != R_NilValue)
#endif

/* The arguments of a function, each with its default. */
#if R_VERSION >= R_Version(4, 5, 0)
# define PL_FORMALS(x) R_ClosureFormals(x)
#else
# define PL_FORMALS(x) FORMALS(x)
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
  if (TYPEOF(x) == VECSXP || TYPEOF(x) == EXPRSXP) {
    pl_raise(seen, PL_UNKNOWN);
    return;
  }
  /* Another form of R's own, which the gate does not know to be harmless. */
  if (strcmp(package, "base") == 0) {
    pl_raise(seen, PL_UNKNOWN);
    return;
  }
  if (!pl_made(x)) pl_raise(seen, PL_DEFERRED);
}

static int pl_pairs(SEXP x) {
  return TYPEOF(x) == LISTSXP || TYPEOF(x) == LANGSXP || TYPEOF(x) == DOTSXP;
}

static void pl_look(SEXP x, int depth, pl_seen *seen) {
  if (seen->status == PL_DEFERRED) return;
  if (depth > PL_MAX_DEPTH) {
    pl_raise(seen, PL_UNKNOWN);
    return;
  }
  if ((++seen->looked & 0xFFFF) == 0) R_CheckUserInterrupt();
  int type = TYPEOF(x);
  switch (type) {
  case NILSXP:
  case SYMSXP:
  case CHARSXP:
  case BUILTINSXP:
  case SPECIALSXP:
    /* Nothing that holds a value, and nothing that carries one. */
    return;
  case LGLSXP:
  case INTSXP:
  case REALSXP:
  case CPLXSXP:
  case STRSXP:
  case RAWSXP:
    /* Nearly every vector: its values and nothing else. */
    if (!ALTREP(x) && !PL_CARRIES(x)) return;
    break;
  default:
    break;
  }
  /* What is left holds something else or carries something, and is looked
     through once (see pl_met()). */
  if (pl_met(seen, x)) return;
  switch (type) {
  case LGLSXP:
  case INTSXP:
  case REALSXP:
  case CPLXSXP:
  case STRSXP:
  case RAWSXP:
    if (ALTREP(x)) pl_look_deferred(x, depth, seen);
    break;
  case VECSXP:
  case EXPRSXP:
    if (ALTREP(x)) {
      pl_look_deferred(x, depth, seen);
    } else {
      R_xlen_t n = XLENGTH(x);
      for (R_xlen_t i = 0; i < n && seen->status != PL_DEFERRED; i++) {
        pl_look(VECTOR_ELT(x, i), depth + 1, seen);
      }
    }
    break;
  case LISTSXP:
  case LANGSXP:
  case DOTSXP: {
    /* A call is a pair list under another name: the function and each
       argument, which are names, constants, other calls, or whatever value
       was put there. A pair list does not have to end in NULL: R's deferred
       text keeps the numbers it is made of and an option as one pair. */
    SEXP at = x;
    for (; pl_pairs(at) && seen->status != PL_DEFERRED; at = CDR(at)) {
      pl_look(CAR(at), depth + 1, seen);
    }
    if (!pl_pairs(at) && at != R_NilValue) pl_look(at, depth + 1, seen);
    break;
  }
  case CLOSXP:
    /* A function as it was written, which is what R compares and what it
       keeps next to the compiled code. Where it was made is an environment. */
    pl_look(PL_FORMALS(x), depth + 1, seen);
    pl_look(R_ClosureExpr(x), depth + 1, seen);
    break;
  case ENVSXP:
  case EXTPTRSXP:
  case WEAKREFSXP:
    /* Not entered: see the top of this file. What hangs on one is looked at
       like any other attribute. */
    break;
#ifdef OBJSXP
  case OBJSXP:
#else
  case S4SXP:
#endif
    /* An object with slots keeps them as its attributes. */
    break;
  default:
    /* A promise, compiled code on its own, or a type the gate has no rule
       for. */
    pl_raise(seen, PL_UNKNOWN);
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

/* Says whether the session is closing, and returns what was said before.
 *
 * An audit that is still running when its session closes is finished by a
 * function R runs on the way out. R runs those newest first, and so before
 * this one the ones by which packages free what they made during the audit:
 * the data behind every column they have not converted yet. pl_gone() knows
 * that of a vector with the usual handle. A package can keep one elsewhere,
 * so from then on no vector in a package's deferred form is said to be in
 * memory, and nobody asks it for anything.
 */
SEXP tidyaudit_closing(SEXP on) {
  int was = pl_closing;
  pl_closing = asLogical(on) == TRUE;
  return ScalarLogical(was);
}

/* TRUE when everything in `x` is readable. */
SEXP tidyaudit_in_memory(SEXP x) {
  pl_seen seen = pl_fresh();
  pl_look(x, 0, &seen);
  return ScalarLogical(seen.status == PL_READABLE);
}

/* TRUE when the attributes of `x` are readable: for a table, its names, its
   row names and its class, whatever its columns are. */
SEXP tidyaudit_attributes_in_memory(SEXP x) {
  pl_seen seen = pl_fresh();
  pl_look_attributes(x, 0, &seen);
  return ScalarLogical(seen.status == PL_READABLE);
}

/* TRUE when the class of `x` can be read from memory: the one attribute that
   is asked for before anything else is known of a value, to tell a table
   from what is none. */
SEXP tidyaudit_class_in_memory(SEXP x) {
  pl_seen seen = pl_fresh();
  if (TYPEOF(x) != CHARSXP) pl_look(getAttrib(x, R_ClassSymbol), 0, &seen);
  return ScalarLogical(seen.status == PL_READABLE);
}

/* TRUE when `x` is a list whose elements R hands out without work: an
   ordinary list, or one R itself keeps in a wrapper. Taking an element of
   such a list reads nothing of the element, and nothing of the names. */
SEXP tidyaudit_plain_list(SEXP x) {
  if (TYPEOF(x) != VECSXP) return ScalarLogical(0);
  if (!ALTREP(x)) return ScalarLogical(1);
  return ScalarLogical(pl_own_form(pl_class_package(x), pl_class_name(x)));
}

/* How many elements `x` has, as R keeps it. length() asks the class of `x`,
   which can have a method for it that looks at what they are. */
SEXP tidyaudit_length(SEXP x) {
  R_xlen_t n = xlength(x);
  return n > INT_MAX ? ScalarReal((double) n) : ScalarInteger((int) n);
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

/* The vector that has the values of the column `x`: `x` itself, or the one a
   form of R's own holds, a copy what it is a copy of and the text of numbers
   the numbers. Attributes are no part of it: any number of factors can carry
   the very same levels. */
static SEXP pl_values_of(SEXP x) {
  for (int depth = 0; depth < PL_MAX_DEPTH && ALTREP(x); depth++) {
    if (!pl_own_form(pl_class_package(x), pl_class_name(x))) break;
    SEXP held = R_altrep_data1(x);
    if (TYPEOF(held) == LISTSXP) held = CAR(held);
    if (held == R_NilValue) break;
    x = held;
  }
  return x;
}

/* The handle on its values that a package keeps in the column `x`: an
   external pointer in the first slot of the vector that has them, which
   readr, vroom and arrow make for each vector. NULL when there is none: none
   was made, or it was let go of. arrow lets go of it once a column has been
   read. */
static SEXP pl_handle(SEXP x) {
  x = pl_values_of(x);
  if (!ALTREP(x)) return NULL;
  SEXP slot = R_altrep_data1(x);
  return TYPEOF(slot) == EXTPTRSXP ? slot : NULL;
}

/* A weak reference to the handle in the column `x`, or NULL when it has none.
   A weak reference keeps nothing alive, and is empty once what it refers to
   is gone: no later handle can be taken for the one that was there. */
SEXP tidyaudit_handle_ref(SEXP x) {
  SEXP handle = pl_handle(x);
  if (handle == NULL) return R_NilValue;
  return R_MakeWeakRef(handle, R_NilValue, R_NilValue, FALSE);
}

/* TRUE when the handle in the column `x` is the one `ref` refers to, FALSE
   when it is another one, NA when `x` has none. */
SEXP tidyaudit_handle_is(SEXP x, SEXP ref) {
  SEXP handle = pl_handle(x);
  if (handle == NULL) return ScalarLogical(NA_LOGICAL);
  return ScalarLogical(TYPEOF(ref) == WEAKREFSXP && R_WeakRefKey(ref) == handle);
}

/* The form R itself keeps the column `x` in ("wrap_real", "deferred_string"),
   or "" when that is none of its own. Such a vector holds another one, and
   can let go of it: text made from numbers does, once all of it was read. */
SEXP tidyaudit_own_form(SEXP x) {
  const char *name = "";
  if (ALTREP(x) && pl_own_form(pl_class_package(x), pl_class_name(x))) {
    name = pl_class_name(x);
  }
  return mkString(name);
}

/* TRUE when the values of the column `x` can be read from memory, one by one,
   whatever its attributes are: taking one reads none of them. */
SEXP tidyaudit_values_in_memory(SEXP x) {
  switch (TYPEOF(x)) {
  case LGLSXP:
  case INTSXP:
  case REALSXP:
  case CPLXSXP:
  case STRSXP:
  case RAWSXP:
    break;
  default:
    return ScalarLogical(0);
  }
  x = pl_values_of(x);
  if (!ALTREP(x)) return ScalarLogical(1);
  const char *package = pl_class_package(x);
  if (pl_own_form(package, pl_class_name(x))) return ScalarLogical(1);
  return ScalarLogical(strcmp(package, "base") != 0 && pl_made(x));
}

/* TRUE when the values of the column `x` are text that was made from numbers
   and has let go of them, as it does once all of it was read. */
SEXP tidyaudit_text_alone(SEXP x) {
  x = pl_values_of(x);
  return ScalarLogical(ALTREP(x) && TYPEOF(x) == STRSXP &&
                       pl_own_form(pl_class_package(x), pl_class_name(x)));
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
  if (x == R_NilValue) return R_NilValue;
  int all = asLogical(deep) == TRUE;
  R_xlen_t n = xlength(x);
  /* A table is a list, and R can keep a list in a deferred form of its own:
     it wraps one of 64 elements or more whose names are changed while
     something else holds it. That wrapper hands out the elements of the
     list it wraps as they are, so its elements are looked at like those of
     any list. Of a list in a deferred form that is not R's, and of anything
     that is no list, no element is said to be readable. */
  int foreign = TYPEOF(x) != VECSXP;
  const char *kept = "";
  if (!foreign && ALTREP(x)) {
    const char *package = pl_class_package(x);
    const char *name = pl_class_name(x);
    if (!pl_own_form(package, name)) {
      foreign = 1;
      static char form[512];
      snprintf(form, sizeof(form), "%s::%s", package, name);
      kept = form;
    }
  }
  if (foreign) {
    SEXP status = PROTECT(allocVector(INTSXP, n));
    SEXP form = PROTECT(allocVector(STRSXP, n));
    for (R_xlen_t i = 0; i < n; i++) {
      INTEGER(status)[i] = PL_UNKNOWN;
      SET_STRING_ELT(form, i, mkChar(kept));
    }
    pl_seen own = pl_fresh();
    pl_look_attributes(x, 0, &own);
    SEXP out = PROTECT(allocVector(VECSXP, 5));
    SET_VECTOR_ELT(out, 0, status);
    SET_VECTOR_ELT(out, 1, form);
    SET_VECTOR_ELT(out, 2, ScalarInteger(own.status));
    SET_VECTOR_ELT(out, 3, status);
    SET_VECTOR_ELT(out, 4, form);
    UNPROTECT(3);
    return out;
  }
  pl_seen own = pl_fresh();
  pl_look_attributes(x, 0, &own);
  int plain = own.status == PL_READABLE && own.package == NULL;
  /* Each element is looked at on its own, so that what two of them share
     counts for both. What a look kept in mind goes when it is over. */
  const void *mark = vmaxget();
  if (plain) {
    for (R_xlen_t i = 0; i < n; i++) {
      pl_seen seen = pl_fresh();
      if (all) pl_look(VECTOR_ELT(x, i), 1, &seen); else pl_look_top(VECTOR_ELT(x, i), &seen);
      vmaxset(mark);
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
    pl_seen top = pl_fresh();
    pl_look_top(el, &top);
    INTEGER(top_status)[i] = top.status;
    pl_form(&top, text, sizeof(text));
    SET_STRING_ELT(top_form, i, mkChar(text));
    /* Only an ordinary list holds more than the look at its top saw. */
    if (all && TYPEOF(el) == VECSXP && !ALTREP(el)) {
      pl_seen seen = pl_fresh();
      pl_look(el, 1, &seen);
      INTEGER(status)[i] = seen.status;
      pl_form(&seen, text, sizeof(text));
      SET_STRING_ELT(form, i, mkChar(text));
    } else {
      INTEGER(status)[i] = top.status;
      SET_STRING_ELT(form, i, STRING_ELT(top_form, i));
    }
    vmaxset(mark);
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

static int pl_same(SEXP x, SEXP y, int depth) {
  if (x == y) return 1;
  if (depth > PL_MAX_DEPTH || TYPEOF(x) != TYPEOF(y) || ALTREP(x) || ALTREP(y)) return 0;
  if (TYPEOF(x) != VECSXP && TYPEOF(x) != STRSXP) return 0;
  R_xlen_t n = XLENGTH(x);
  if (XLENGTH(y) != n) return 0;
  if (TYPEOF(x) == STRSXP) {
    for (R_xlen_t i = 0; i < n; i++) {
      if (STRING_ELT(x, i) != STRING_ELT(y, i)) return 0;
    }
    return 1;
  }
  SEXP names_x = PROTECT(getAttrib(x, R_NamesSymbol));
  SEXP names_y = PROTECT(getAttrib(y, R_NamesSymbol));
  int same = pl_same(names_x, names_y, depth + 1);
  UNPROTECT(2);
  if (!same) return 0;
  for (R_xlen_t i = 0; i < n; i++) {
    if (!pl_same(VECTOR_ELT(x, i), VECTOR_ELT(y, i), depth + 1)) return 0;
  }
  return 1;
}

/* TRUE when the lists `x` and `y` hold the very same objects in the same
   places. Lists in them are gone through and text is compared; anything else
   has to be one and the same object, which is told without looking into it.
   FALSE says only that it was not seen to be so. */
SEXP tidyaudit_same_objects(SEXP x, SEXP y) {
  return ScalarLogical(pl_same(x, y, 0));
}

static const R_CallMethodDef pl_routines[] = {
  {"pl_in_memory", (DL_FUNC) &tidyaudit_in_memory, 1},
  {"pl_attributes_in_memory", (DL_FUNC) &tidyaudit_attributes_in_memory, 1},
  {"pl_look", (DL_FUNC) &tidyaudit_look, 2},
  {"pl_handle_ref", (DL_FUNC) &tidyaudit_handle_ref, 1},
  {"pl_handle_is", (DL_FUNC) &tidyaudit_handle_is, 2},
  {"pl_own_form", (DL_FUNC) &tidyaudit_own_form, 1},
  {"pl_values_in_memory", (DL_FUNC) &tidyaudit_values_in_memory, 1},
  {"pl_text_alone", (DL_FUNC) &tidyaudit_text_alone, 1},
  {"pl_plain_list", (DL_FUNC) &tidyaudit_plain_list, 1},
  {"pl_length", (DL_FUNC) &tidyaudit_length, 1},
  {"pl_class_in_memory", (DL_FUNC) &tidyaudit_class_in_memory, 1},
  {"pl_closing", (DL_FUNC) &tidyaudit_closing, 1},
  {"pl_same_objects", (DL_FUNC) &tidyaudit_same_objects, 2},
  {NULL, NULL, 0}
};

void R_init_tidyaudit(DllInfo *dll) {
  R_registerRoutines(dll, NULL, pl_routines, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
