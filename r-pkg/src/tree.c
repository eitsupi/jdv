#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <Rversion.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <string.h>

#if R_VERSION >= R_Version(4, 6, 0)
#define JDV_HAS_R46_API 1
#else
#define JDV_HAS_R46_API 0
#endif

static const char *tree_type_name(SEXPTYPE type)
{
    switch (type) {
    case NILSXP: return "null";
    case SYMSXP: return "symbol";
    case LISTSXP: return "pairlist";
    case CLOSXP: return "closure";
    case ENVSXP: return "environment";
    case PROMSXP: return "promise";
    case LANGSXP: return "language";
    case SPECIALSXP: return "special";
    case BUILTINSXP: return "builtin";
    case CHARSXP: return "char";
    case LGLSXP: return "logical";
    case INTSXP: return "integer";
    case REALSXP: return "double";
    case CPLXSXP: return "complex";
    case STRSXP: return "character";
    case DOTSXP: return "dots";
    case VECSXP: return "list";
    case EXPRSXP: return "expression";
    case BCODESXP: return "bytecode";
    case EXTPTRSXP: return "externalptr";
    case WEAKREFSXP: return "weakref";
    case RAWSXP: return "raw";
    case S4SXP: return "s4";
    default: return "unknown";
    }
}

static int tree_vector_type(SEXPTYPE type)
{
    return type == LGLSXP || type == INTSXP || type == REALSXP ||
        type == CPLXSXP || type == STRSXP || type == RAWSXP ||
        type == VECSXP || type == EXPRSXP;
}

static int pairlist_type(SEXPTYPE type)
{
    return type == LISTSXP || type == DOTSXP;
}

static double pairlist_length(SEXP x)
{
    SEXP slow = x;
    SEXP fast = x;
    R_xlen_t count = 0;
    R_xlen_t walked = 0;

    while (pairlist_type(TYPEOF(fast))) {
        if (walked++ >= 5000) return -1.0;
        fast = CDR(fast);
        if (!pairlist_type(TYPEOF(fast))) break;
        if (walked++ >= 5000) return -1.0;
        fast = CDR(fast);
        slow = CDR(slow);
        if (fast == slow) return -1.0;
    }

    while (pairlist_type(TYPEOF(x))) {
        if (count >= 10000 || count == R_XLEN_T_MAX) return -1.0;
        count++;
        x = CDR(x);
    }
    return (double)count;
}

static SEXP named_list(int size, const char **names)
{
    SEXP out = PROTECT(Rf_allocVector(VECSXP, size));
    SEXP out_names = PROTECT(Rf_allocVector(STRSXP, size));
    for (int i = 0; i < size; i++) {
        SET_VECTOR_ELT(out, i, R_NilValue);
        SET_STRING_ELT(out_names, i, Rf_mkChar(names[i]));
    }
    Rf_setAttrib(out, R_NamesSymbol, out_names);
    UNPROTECT(2);
    return out;
}

static SEXP tree_child_result(const char *status, SEXP value)
{
    const char *names[] = {"status", "value"};
    PROTECT(value);
    SEXP out = PROTECT(named_list(2, names));
    SEXP status_value = PROTECT(Rf_mkString(status));
    SET_VECTOR_ELT(out, 0, status_value);
    SET_VECTOR_ELT(out, 1, value);
    UNPROTECT(3);
    return out;
}

static SEXP tree_pairlist_element(SEXP x, R_xlen_t index)
{
    double count = pairlist_length(x);
    if (count < 0.0 || (double)index >= count)
        return R_UnboundValue;
    while (index-- > 0) x = CDR(x);
    return CAR(x);
}

static SEXP tree_atomic_element(SEXP x, R_xlen_t index)
{
    SEXP out = PROTECT(Rf_allocVector(TYPEOF(x), 1));
    switch (TYPEOF(x)) {
    case LGLSXP:
        LOGICAL(out)[0] = LOGICAL_ELT(x, index);
        break;
    case INTSXP:
        INTEGER(out)[0] = INTEGER_ELT(x, index);
        break;
    case REALSXP:
        REAL(out)[0] = REAL_ELT(x, index);
        break;
    case CPLXSXP:
        COMPLEX(out)[0] = COMPLEX_ELT(x, index);
        break;
    case STRSXP:
        SET_STRING_ELT(out, 0, STRING_ELT(x, index));
        break;
    case RAWSXP:
        RAW(out)[0] = RAW_ELT(x, index);
        break;
    default:
        UNPROTECT(1);
        return R_NilValue;
    }
    /* Preserve semantic metadata used by classed scalar formatters. */
#if JDV_HAS_R46_API
    SEXP attribute_names = PROTECT(R_getAttribNames(x));
    for (R_xlen_t i = 0; i < XLENGTH(attribute_names); i++) {
        SEXP name = STRING_ELT(attribute_names, i);
        if (name == NA_STRING) continue;
        SEXP tag = Rf_installChar(name);
        if (tag == R_NamesSymbol || tag == R_DimSymbol ||
            tag == R_DimNamesSymbol || tag == R_TspSymbol) {
            continue;
        }
        Rf_setAttrib(out, tag, Rf_getAttrib(x, tag));
    }
    UNPROTECT(1);
#else
    for (SEXP node = ATTRIB(x); node != R_NilValue; node = CDR(node)) {
        SEXP tag = TAG(node);
        if (tag == R_NamesSymbol || tag == R_DimSymbol ||
            tag == R_DimNamesSymbol || tag == R_TspSymbol) {
            continue;
        }
        Rf_setAttrib(out, tag, CAR(node));
    }
#endif
    UNPROTECT(1);
    return out;
}

static SEXP tree_binding_result(SEXP env, SEXP name)
{
    if (TYPEOF(env) != ENVSXP || TYPEOF(name) != STRSXP || XLENGTH(name) != 1 ||
        STRING_ELT(name, 0) == NA_STRING) {
        Rf_error("invalid environment binding lookup");
    }
    SEXP symbol = Rf_installChar(STRING_ELT(name, 0));
#if JDV_HAS_R46_API
    R_BindingType_t type = R_GetBindingType(symbol, env);
    switch (type) {
    case R_BindingTypeValue:
    case R_BindingTypeForced: {
        SEXP value = R_getVarEx(symbol, env, FALSE, R_NilValue);
        return tree_child_result(type == R_BindingTypeValue ? "value" : "forced",
                                 value);
    }
    case R_BindingTypeUnbound:
        return tree_child_result("unbound", R_NilValue);
    case R_BindingTypeMissing:
        return tree_child_result("missing", R_NilValue);
    case R_BindingTypeDelayed:
        return tree_child_result("delayed", R_NilValue);
    case R_BindingTypeActive:
        return tree_child_result("active", R_NilValue);
    }
    return tree_child_result("opaque", R_NilValue);
#else
    if (!R_existsVarInFrame(env, symbol))
        return tree_child_result("unbound", R_NilValue);
    if (R_BindingIsActive(symbol, env))
        return tree_child_result("active", R_NilValue);
    return tree_child_result("opaque", R_NilValue);
#endif
}

SEXP C_jdv_tree_info(SEXP x)
{
    const char *names[] = {
        "type", "length", "class", "altrep", "reference", "storage_type",
        "is_matrix", "is_array"
    };
    SEXP out = PROTECT(named_list(8, names));
    SEXP type = PROTECT(Rf_mkString(Rf_isS4(x) ? "s4" : tree_type_name(TYPEOF(x))));
    double length = 0.0;
    if (tree_vector_type(TYPEOF(x))) {
        length = (double)XLENGTH(x);
    } else if (pairlist_type(TYPEOF(x))) {
        length = pairlist_length(x);
    }
    SEXP length_sexp = PROTECT(Rf_ScalarReal(length));
    SEXP klass_source = Rf_getAttrib(x, R_ClassSymbol);
    SEXP klass = R_NilValue;
    if (TYPEOF(klass_source) == STRSXP) {
        R_xlen_t class_length = XLENGTH(klass_source);
        if (class_length > 16) class_length = 16;
        klass = PROTECT(Rf_allocVector(STRSXP, class_length));
        for (R_xlen_t i = 0; i < class_length; i++)
            SET_STRING_ELT(klass, i, STRING_ELT(klass_source, i));
    } else {
        PROTECT(klass);
    }
    SEXP altrep = PROTECT(Rf_ScalarLogical(ALTREP(x)));
    SEXPTYPE sexptype = TYPEOF(x);
    SEXP dim = Rf_getAttrib(x, R_DimSymbol);
    int is_array = TYPEOF(dim) == INTSXP && XLENGTH(dim) > 0;
    int is_matrix = is_array && XLENGTH(dim) == 2;
    SEXP matrix_flag = PROTECT(Rf_ScalarLogical(is_matrix));
    SEXP array_flag = PROTECT(Rf_ScalarLogical(is_array));
    SEXP reference = PROTECT(Rf_ScalarLogical(
        Rf_isS4(x) || sexptype == VECSXP || sexptype == EXPRSXP ||
        pairlist_type(sexptype) || sexptype == ENVSXP || sexptype == EXTPTRSXP ||
        sexptype == CLOSXP || sexptype == LANGSXP));
    SEXP storage_type = PROTECT(Rf_mkString(tree_type_name(sexptype)));
    SET_VECTOR_ELT(out, 0, type);
    SET_VECTOR_ELT(out, 1, length_sexp);
    SET_VECTOR_ELT(out, 2, klass);
    SET_VECTOR_ELT(out, 3, altrep);
    SET_VECTOR_ELT(out, 4, reference);
    SET_VECTOR_ELT(out, 5, storage_type);
    SET_VECTOR_ELT(out, 6, matrix_flag);
    SET_VECTOR_ELT(out, 7, array_flag);
    UNPROTECT(9);
    return out;
}

SEXP C_jdv_tree_child(SEXP x, SEXP kind, SEXP index, SEXP name)
{
    if (TYPEOF(kind) != STRSXP || XLENGTH(kind) != 1 || STRING_ELT(kind, 0) == NA_STRING)
        Rf_error("invalid tree child kind");
    const char *kind_text = CHAR(STRING_ELT(kind, 0));
    if (strcmp(kind_text, "index") == 0) {
        double number = Rf_asReal(index);
        if (!R_FINITE(number) || number < 1.0 || number != floor(number) ||
            number > (double)R_XLEN_T_MAX) {
            Rf_error("invalid tree child index");
        }
        R_xlen_t position = (R_xlen_t)number - 1;
        SEXPTYPE type = TYPEOF(x);
        SEXP value = R_NilValue;
        if (type == VECSXP || type == EXPRSXP) {
            if (position >= XLENGTH(x)) return tree_child_result("unbound", R_NilValue);
            value = VECTOR_ELT(x, position);
        } else if (tree_vector_type(type) && type != VECSXP && type != EXPRSXP) {
            if (position >= XLENGTH(x)) return tree_child_result("unbound", R_NilValue);
            value = tree_atomic_element(x, position);
        } else if (pairlist_type(type)) {
            value = tree_pairlist_element(x, position);
            if (value == R_UnboundValue) return tree_child_result("unbound", R_NilValue);
        } else {
            Rf_error("value does not support index children");
        }
        if (value == R_MissingArg) return tree_child_result("missing", R_NilValue);
        if (TYPEOF(value) == PROMSXP) return tree_child_result("promise", R_NilValue);
        return tree_child_result("value", value);
    }
    if (strcmp(kind_text, "binding") == 0) {
        return tree_binding_result(x, name);
    }
    if (strcmp(kind_text, "attr") == 0 || strcmp(kind_text, "slot") == 0) {
        if (TYPEOF(name) != STRSXP || XLENGTH(name) != 1 || STRING_ELT(name, 0) == NA_STRING)
            Rf_error("invalid tree attribute name");
        const char *attribute_name = CHAR(STRING_ELT(name, 0));
        if (strcmp(attribute_name, ".Data") == 0 && Rf_isS4(x))
            return tree_child_result("s4_data_opaque", R_NilValue);
        SEXP symbol = Rf_installChar(STRING_ELT(name, 0));
#if JDV_HAS_R46_API
        int present = R_hasAttrib(x, symbol);
#else
        int present = 0;
        for (SEXP node = ATTRIB(x); node != R_NilValue; node = CDR(node)) {
            if (TAG(node) == symbol) {
                present = 1;
                break;
            }
        }
#endif
        if (!present) return tree_child_result("unbound", R_NilValue);
        SEXP value = Rf_getAttrib(x, symbol);
        if (value == R_MissingArg || value == R_UnboundValue ||
            (TYPEOF(value) == SYMSXP &&
             value == Rf_install("\001NULL\001")))
            value = R_NilValue;
        if (TYPEOF(value) == PROMSXP) return tree_child_result("promise", R_NilValue);
        return tree_child_result("value", value);
    }
    Rf_error("unsupported tree child kind");
    return R_NilValue;
}

SEXP C_jdv_tree_same(SEXP x, SEXP y)
{
    return Rf_ScalarLogical(x == y);
}

/* Whether `x` is an ALTREP object, whose length or elements may be computed
 * by code of the package that made it. */
SEXP C_jdv_tree_altrep(SEXP x)
{
    return Rf_ScalarLogical(ALTREP(x));
}

/*
 * Check, before deparse() is called, that it can show `x` without running the
 * code of an ALTREP class and with roughly bounded work. deparse() reads every
 * element of the constants it prints, so a constant whose data an ALTREP class
 * computes would run that class's code. Environments, external pointers, and
 * weak references are printed as placeholders and are not followed; no
 * promise is forced. `limits` holds the most nodes to visit, the deepest
 * nesting, and a rough bound on the bytes deparse() writes. Returns "ok",
 * "altrep", or "limit" (too large, too deep, or not safe to inspect).
 */
typedef struct {
    SEXP node;
    int depth;
} object_scan_item;

typedef struct {
    object_scan_item *stack;
    R_xlen_t top;
    R_xlen_t capacity;
    int depth;
    double bytes;
    int full;
} object_scan_state;

static int object_scan_push(object_scan_state *state, SEXP node, int depth)
{
    if (state->top >= state->capacity) {
        state->full = 1;
        return 0;
    }
    state->stack[state->top].node = node;
    state->stack[state->top].depth = depth;
    state->top++;
    return 1;
}

static SEXP object_scan_attribute(SEXP tag, SEXP value, void *data)
{
    object_scan_state *state = (object_scan_state *)data;
    /* deparse() does not print a srcref attribute, which code parsed with
     * kept source carries on every braced block as a list of one source
     * reference per expression. Other attributes, such as srcfile and
     * wholeSrcref, can be printed (on an expression vector) and are
     * inspected. */
    if (tag == Rf_install("srcref")) return NULL;
    if (TYPEOF(tag) == SYMSXP) state->bytes += LENGTH(PRINTNAME(tag)) + 4.0;
    if (!object_scan_push(state, value, state->depth + 1)) return R_NilValue;
    return NULL;
}

static void object_scan_attributes(object_scan_state *state, SEXP node, int depth)
{
    state->depth = depth;
#if JDV_HAS_R46_API
    R_mapAttrib(node, object_scan_attribute, state);
#else
    for (SEXP cell = ATTRIB(node); cell != R_NilValue; cell = CDR(cell)) {
        if (object_scan_attribute(TAG(cell), CAR(cell), state) != NULL) break;
    }
#endif
}

SEXP C_jdv_object_scan(SEXP x, SEXP limits)
{
    if (TYPEOF(limits) != REALSXP || XLENGTH(limits) != 3)
        Rf_error("invalid object scan limits");
    for (int i = 0; i < 3; i++) {
        double limit = REAL(limits)[i];
        if (!R_FINITE(limit) || limit < 1.0 || limit > 1e15)
            Rf_error("invalid object scan limits");
    }
    if (REAL(limits)[0] > 1e8) Rf_error("invalid object scan limits");
    double max_visits = REAL(limits)[0];
    double max_depth = REAL(limits)[1];
    double max_bytes = REAL(limits)[2];
    object_scan_state state;
    state.capacity = (R_xlen_t)max_visits + 1;
    state.stack = (object_scan_item *)R_alloc(state.capacity,
                                              sizeof(object_scan_item));
    state.top = 0;
    state.depth = 0;
    state.bytes = 0.0;
    state.full = 0;
    double visits = 0.0;
    object_scan_push(&state, x, 0);
    while (state.top > 0) {
        object_scan_item item = state.stack[--state.top];
        SEXP node = item.node;
        visits += 1.0;
        if (visits > max_visits || item.depth > max_depth)
            return Rf_mkString("limit");
        if (((R_xlen_t)visits & 4095) == 0) R_CheckUserInterrupt();
        if (ALTREP(node)) return Rf_mkString("altrep");
        state.bytes += 16.0;
        object_scan_attributes(&state, node, item.depth);
        if (state.full) return Rf_mkString("limit");
        switch (TYPEOF(node)) {
        case NILSXP:
        case ENVSXP:
        case EXTPTRSXP:
        case WEAKREFSXP:
        case SPECIALSXP:
        case BUILTINSXP:
        case S4SXP:
            break;
        case SYMSXP:
            state.bytes += LENGTH(PRINTNAME(node)) + 2;
            break;
        case LISTSXP:
        case LANGSXP:
            for (SEXP cell = node; cell != R_NilValue; cell = CDR(cell)) {
                if (TYPEOF(cell) != LISTSXP && TYPEOF(cell) != LANGSXP)
                    return Rf_mkString("limit");
                SEXP tag = TAG(cell);
                if (TYPEOF(tag) == SYMSXP)
                    state.bytes += LENGTH(PRINTNAME(tag)) + 4;
                if (!object_scan_push(&state, CAR(cell), item.depth + 1))
                    return Rf_mkString("limit");
            }
            break;
        case CLOSXP:
#if JDV_HAS_R46_API
            if (!object_scan_push(&state, R_ClosureFormals(node), item.depth + 1) ||
                !object_scan_push(&state, R_ClosureExpr(node), item.depth + 1))
                return Rf_mkString("limit");
            break;
#else
            return Rf_mkString("limit");
#endif
        case VECSXP:
        case EXPRSXP: {
            R_xlen_t length = XLENGTH(node);
            if ((double)length > max_visits) return Rf_mkString("limit");
            for (R_xlen_t i = 0; i < length; i++) {
                if (!object_scan_push(&state, VECTOR_ELT(node, i), item.depth + 1))
                    return Rf_mkString("limit");
            }
            break;
        }
        case STRSXP: {
            R_xlen_t length = XLENGTH(node);
            if ((double)length * 4.0 > max_bytes) return Rf_mkString("limit");
            for (R_xlen_t i = 0; i < length; i++) {
                SEXP element = STRING_ELT(node, i);
                state.bytes +=
                    (element == NA_STRING ? 2.0 : (double)LENGTH(element)) + 4.0;
                if (state.bytes > max_bytes) return Rf_mkString("limit");
            }
            break;
        }
        case LGLSXP:
        case INTSXP:
        case REALSXP:
        case CPLXSXP:
        case RAWSXP:
            state.bytes += (double)XLENGTH(node) * 24.0;
            break;
        default:
            return Rf_mkString("limit");
        }
        if (state.bytes > max_bytes) return Rf_mkString("limit");
    }
    return Rf_mkString("ok");
}

SEXP C_jdv_tree_scalar_text(SEXP x)
{
    if (!tree_vector_type(TYPEOF(x)) || TYPEOF(x) == VECSXP ||
        TYPEOF(x) == EXPRSXP || XLENGTH(x) != 1) {
        Rf_error("expected one atomic tree scalar");
    }
    SEXP value = PROTECT(tree_atomic_element(x, 0));
    SEXP charsxp = PROTECT(Rf_asChar(value));
    SEXP text = PROTECT(Rf_ScalarString(charsxp));
    UNPROTECT(3);
    return text;
}

SEXP C_jdv_tree_names(SEXP x)
{
#if JDV_HAS_R46_API
    return R_getAttribNames(x);
#else
    SEXP attrs = ATTRIB(x);
    R_xlen_t count = 0;
    for (SEXP node = attrs; node != R_NilValue; node = CDR(node)) {
        if (count == R_XLEN_T_MAX) Rf_error("too many attributes");
        count++;
    }
    SEXP out = PROTECT(Rf_allocVector(STRSXP, count));
    R_xlen_t i = 0;
    for (SEXP node = attrs; node != R_NilValue; node = CDR(node)) {
        SEXP tag = TAG(node);
        SET_STRING_ELT(out, i++, tag == R_NilValue ? R_BlankString : PRINTNAME(tag));
    }
    UNPROTECT(1);
    return out;
#endif
}

SEXP C_jdv_tree_vector_names(SEXP x, SEXP start, SEXP count)
{
    SEXP names = Rf_getAttrib(x, R_NamesSymbol);
    if (TYPEOF(names) != STRSXP) return R_NilValue;
    double first = Rf_asReal(start);
    double n = Rf_asReal(count);
    if (!R_FINITE(first) || !R_FINITE(n) || first < 1 || n < 0 ||
        first != floor(first) || n != floor(n) || n > 500 ||
        first + n - 1 > XLENGTH(names))
        Rf_error("invalid vector name page");
    SEXP out = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)n));
    for (R_xlen_t i = 0; i < (R_xlen_t)n; i++)
        SET_STRING_ELT(out, i, STRING_ELT(names, (R_xlen_t)first - 1 + i));
    UNPROTECT(1);
    return out;
}

/* Copy a contiguous range of an atomic vector into a plain vector of the same
 * type with no attributes. Only the requested range is read, through the
 * region accessors, so ALTREP values never materialize a full data pointer. */
SEXP C_jdv_tree_vector_page(SEXP x, SEXP start, SEXP count)
{
    SEXPTYPE type = TYPEOF(x);
    if (!tree_vector_type(type) || type == VECSXP || type == EXPRSXP)
        Rf_error("expected an atomic vector");
    double first = Rf_asReal(start);
    double n = Rf_asReal(count);
    if (!R_FINITE(first) || !R_FINITE(n) || first < 1 || n < 0 ||
        first != floor(first) || n != floor(n) || n > 500 ||
        first + n - 1 > (double)XLENGTH(x))
        Rf_error("invalid vector page");
    R_xlen_t from = (R_xlen_t)first - 1;
    R_xlen_t size = (R_xlen_t)n;
    SEXP out = PROTECT(Rf_allocVector(type, size));
    if (size > 0) {
        switch (type) {
        case LGLSXP:
            LOGICAL_GET_REGION(x, from, size, LOGICAL(out));
            break;
        case INTSXP:
            INTEGER_GET_REGION(x, from, size, INTEGER(out));
            break;
        case REALSXP:
            REAL_GET_REGION(x, from, size, REAL(out));
            break;
        case CPLXSXP:
            COMPLEX_GET_REGION(x, from, size, COMPLEX(out));
            break;
        case RAWSXP:
            RAW_GET_REGION(x, from, size, RAW(out));
            break;
        case STRSXP:
            for (R_xlen_t i = 0; i < size; i++)
                SET_STRING_ELT(out, i, STRING_ELT(x, from + i));
            break;
        default:
            break;
        }
    }
    UNPROTECT(1);
    return out;
}

/* Binding tracking helpers. The environment is held through a public weak
 * reference so tracking never keeps a local frame alive by itself. */
SEXP C_jdv_weakref_make(SEXP env)
{
    if (TYPEOF(env) != ENVSXP) Rf_error("expected an environment");
    return R_MakeWeakRef(env, R_NilValue, R_NilValue, FALSE);
}

SEXP C_jdv_weakref_key(SEXP ref)
{
    if (TYPEOF(ref) != WEAKREFSXP) Rf_error("expected a weak reference");
    return R_WeakRefKey(ref);
}

/* Read one binding without evaluating it. The result has the status of the
 * binding ("gone" once the environment was collected) and, for Value and
 * Forced bindings, the stored object itself. */
SEXP C_jdv_binding_read(SEXP ref, SEXP name)
{
    if (TYPEOF(ref) != WEAKREFSXP) Rf_error("expected a weak reference");
    SEXP env = PROTECT(R_WeakRefKey(ref));
    if (TYPEOF(env) != ENVSXP) {
        UNPROTECT(1);
        return tree_child_result("gone", R_NilValue);
    }
    SEXP out = tree_binding_result(env, name);
    UNPROTECT(1);
    return out;
}

/*
 * Fingerprints of global environment bindings for the resource tree
 * subscription. A binding whose root entry is decided by a few stored facts
 * gets a nonzero code and bounded metadata; a binding whose entry may
 * depend on anything else gets code 0 and must be described again. A
 * fingerprint holds numbers and encoded text, never a reference to the
 * original value. Nothing is evaluated: promises and active bindings are only
 * classified, as in tree_binding_result().
 *
 * Codes: 1 unbound, 2 missing, 3 delayed, 4 active, 5 opaque (R before
 * 4.6.0); 0x100 + SEXPTYPE for a value without a class attribute, a dim
 * attribute or the S4 bit (`a` is the stored length, or scipen for closures
 * with double defaults, and `key` encodes simple formals); 0x200 for a list whose
 * class is exactly "data.frame" (`a` is the column count, `b` the row count).
 * 0x1000 is added for a forced promise. The value codes exist only on R 4.6.0 and later, where a binding
 * can be read without evaluating it.
 */
#define FINGERPRINT_REBUILD 0
#define FINGERPRINT_UNBOUND 1
#define FINGERPRINT_MISSING 2
#define FINGERPRINT_DELAYED 3
#define FINGERPRINT_ACTIVE 4
#define FINGERPRINT_OPAQUE 5
#define FINGERPRINT_PLAIN 0x100
#define FINGERPRINT_DATA_FRAME 0x200
#define FINGERPRINT_FORCED 0x1000

static int fingerprint_ascii_name(SEXP name)
{
    if (name == NA_STRING || CHAR(name)[0] == '\0') return 0;
    const unsigned char *bytes = (const unsigned char *)CHAR(name);
    for (; *bytes; bytes++) {
        if (*bytes >= 0x80) return 0;
    }
    return 1;
}

typedef struct {
    SEXP keys;
    R_xlen_t index;
    int scipen;
} fingerprint_context;

#if JDV_HAS_R46_API
/* Functions of the same type can have different displayed signatures. */
static int fingerprint_plain_type(SEXPTYPE type)
{
    switch (type) {
    case NILSXP: case LGLSXP: case INTSXP: case REALSXP: case CPLXSXP:
    case STRSXP: case RAWSXP: case VECSXP: case EXPRSXP:
        return 1;
    default:
        return 0;
    }
}

/* An R_mapAttrib() callback that stores the row count held by the row.names
 * attribute, or -1 when its form is unexpected, and stops there. */
static SEXP fingerprint_row_names(SEXP tag, SEXP rows, void *data)
{
    if (tag != R_RowNamesSymbol) return NULL;
    double *count = data;
    *count = -1.0;
    if (TYPEOF(rows) != INTSXP && TYPEOF(rows) != STRSXP) return R_NilValue;
    R_xlen_t n = XLENGTH(rows);
    /* R stores the compact form as an ordinary vector. Row names that are
     * ALTREP, such as 1:2, count by length, so no element method is called. */
    if (TYPEOF(rows) == INTSXP && !ALTREP(rows) && n == 2 &&
        INTEGER_ELT(rows, 0) == NA_INTEGER) {
        /* c(NA, n) or c(NA, -n). NA_INTEGER is INT_MIN, which has no int
         * negation, so it is checked first. */
        int compact = INTEGER_ELT(rows, 1);
        if (compact != NA_INTEGER) *count = compact < 0 ? -compact : compact;
    } else if (n <= INT_MAX) {
        *count = (double)n;
    }
    return R_NilValue;
}

/*
 * The row count of a data frame as `.row_names_info(x, 2L)` gives it, or -1
 * when the row names are of an unexpected form. The stored attribute is read
 * as it is: Rf_getAttrib() expands the compact form and R_nrow() counts it,
 * and both take abs() of the count, which is undefined for the malformed
 * c(NA, NA).
 */
static double fingerprint_row_count(SEXP x)
{
    double count = 0.0;
    R_mapAttrib(x, fingerprint_row_names, &count);
    return count;
}

/*
 * Encode simple formals exactly, without retaining the closure or walking
 * its body. Each name ends at '=', followed by a type byte and fixed-width
 * hex payload. The key is empty for zero formals and non-closures; the code
 * distinguishes them. Keep eligibility in sync with .jdv_resource_signature().
 * Native scalar bytes are sufficient within one R session. Bound both the
 * walk and the key, falling back to signature generation on any doubt.
 */
static int fingerprint_closure(SEXP x, double *a,
                               fingerprint_context *ctx)
{
    static const char hex[] = "0123456789abcdef";
    char key[1024];
    size_t used = 0;
    int count = 0;
    for (SEXP p = R_ClosureFormals(x); p != R_NilValue; p = CDR(p)) {
        if (++count > 32 || TYPEOF(p) != LISTSXP || ANY_ATTRIB(p) ||
            TYPEOF(TAG(p)) != SYMSXP) return FINGERPRINT_REBUILD;
        SEXP name = PRINTNAME(TAG(p));
        size_t n = LENGTH(name);
        if (used + n + 2 + 2 * sizeof(double) > sizeof(key) ||
            !fingerprint_ascii_name(name) || strchr(CHAR(name), '='))
            return FINGERPRINT_REBUILD;
        memcpy(key + used, CHAR(name), n);
        used += n;
        key[used++] = '=';
        SEXP v = CAR(p);
        if (v == R_MissingArg || v == R_NilValue) {
            key[used++] = v == R_MissingArg ? 'm' : 'n';
            continue;
        }
        SEXPTYPE type = TYPEOF(v);
        if ((type != LGLSXP && type != INTSXP && type != REALSXP) ||
            ALTREP(v) || ANY_ATTRIB(v) || Rf_isS4(v) || XLENGTH(v) != 1)
            return FINGERPRINT_REBUILD;
        const unsigned char *bytes;
        size_t size;
        if (type == REALSXP) {
            /* deparse() can switch between decimal and scientific notation. */
            if (ctx->scipen == NA_INTEGER) {
                SEXP option = Rf_GetOption1(Rf_install("scipen"));
                if (TYPEOF(option) != INTSXP || ALTREP(option) || XLENGTH(option) != 1)
                    return FINGERPRINT_REBUILD;
                ctx->scipen = INTEGER_ELT(option, 0);
            }
            *a = ctx->scipen;
            key[used++] = 'd';
            bytes = (const unsigned char *)REAL_RO(v);
            size = sizeof(double);
        } else {
            key[used++] = type == INTSXP ? 'i' : 'l';
            bytes = (const unsigned char *)(type == INTSXP ? INTEGER_RO(v) : LOGICAL_RO(v));
            size = sizeof(int);
        }
        for (size_t j = 0; j < size; j++) {
            key[used++] = hex[bytes[j] >> 4];
            key[used++] = hex[bytes[j] & 15];
        }
    }
    SET_STRING_ELT(ctx->keys, ctx->index, Rf_mkCharLen(key, (int)used));
    return FINGERPRINT_PLAIN + CLOSXP;
}

static int fingerprint_value(SEXP x, double *a, double *b,
                               fingerprint_context *ctx)
{
    if (Rf_isS4(x) || Rf_getAttrib(x, R_DimSymbol) != R_NilValue)
        return FINGERPRINT_REBUILD;
    SEXPTYPE type = TYPEOF(x);
    SEXP klass = Rf_getAttrib(x, R_ClassSymbol);
    if (klass == R_NilValue) {
        if (type == CLOSXP) return fingerprint_closure(x, a, ctx);
        if (!fingerprint_plain_type(type)) return FINGERPRINT_REBUILD;
        *a = tree_vector_type(type) ? (double)XLENGTH(x) : 0.0;
        return FINGERPRINT_PLAIN + (int)type;
    }
    if (type != VECSXP || TYPEOF(klass) != STRSXP || XLENGTH(klass) != 1 ||
        STRING_ELT(klass, 0) == NA_STRING ||
        strcmp(CHAR(STRING_ELT(klass, 0)), "data.frame") != 0) {
        return FINGERPRINT_REBUILD;
    }
    double rows = fingerprint_row_count(x);
    if (rows < 0) return FINGERPRINT_REBUILD;
    *a = (double)XLENGTH(x);
    *b = rows;
    return FINGERPRINT_DATA_FRAME;
}

/* The code of a value read from a binding, `forced` when it was a promise. */
static int fingerprint_read_value(SEXP value, int forced, double *a, double *b,
                               fingerprint_context *ctx)
{
    PROTECT(value);
    int code = fingerprint_value(value, a, b, ctx);
    UNPROTECT(1);
    if (code != FINGERPRINT_REBUILD && forced) code += FINGERPRINT_FORCED;
    return code;
}
#endif

static int fingerprint_binding(SEXP env, SEXP name, double *a, double *b,
                               fingerprint_context *ctx)
{
    *a = 0.0;
    *b = 0.0;
    if (!fingerprint_ascii_name(name)) return FINGERPRINT_REBUILD;
    SEXP symbol = Rf_installChar(name);
#if JDV_HAS_R46_API
    R_BindingType_t type = R_GetBindingType(symbol, env);
    switch (type) {
    case R_BindingTypeValue:
    case R_BindingTypeForced:
        return fingerprint_read_value(
            R_getVarEx(symbol, env, FALSE, R_NilValue),
            type == R_BindingTypeForced, a, b, ctx);
    case R_BindingTypeUnbound: return FINGERPRINT_UNBOUND;
    case R_BindingTypeMissing: return FINGERPRINT_MISSING;
    case R_BindingTypeDelayed: return FINGERPRINT_DELAYED;
    case R_BindingTypeActive: return FINGERPRINT_ACTIVE;
    }
    return FINGERPRINT_REBUILD;
#else
    if (!R_existsVarInFrame(env, symbol)) return FINGERPRINT_UNBOUND;
    if (R_BindingIsActive(symbol, env)) return FINGERPRINT_ACTIVE;
    return FINGERPRINT_OPAQUE;
#endif
}

static SEXP fingerprint_result(R_xlen_t n, SEXP *code, double **a, double **b)
{
    const char *fields[] = {"code", "a", "b", "key"};
    SEXP out = PROTECT(named_list(4, fields));
    *code = Rf_allocVector(INTSXP, n);
    SET_VECTOR_ELT(out, 0, *code);
    SEXP columns[2];
    for (int k = 0; k < 2; k++) {
        columns[k] = Rf_allocVector(REALSXP, n);
        SET_VECTOR_ELT(out, k + 1, columns[k]);
    }
    SET_VECTOR_ELT(out, 3, Rf_allocVector(STRSXP, n));
    *a = REAL(columns[0]);
    *b = REAL(columns[1]);
    UNPROTECT(1);
    return out;
}

/* Fingerprints of the bindings of `env` named in `names`, taken in one pass. */
SEXP C_jdv_resources_fingerprint(SEXP env, SEXP names)
{
    if (TYPEOF(env) != ENVSXP || TYPEOF(names) != STRSXP)
        Rf_error("invalid resource fingerprint request");
    R_xlen_t n = XLENGTH(names);
    SEXP code;
    double *a, *b;
    SEXP out = PROTECT(fingerprint_result(n, &code, &a, &b));
    fingerprint_context ctx = {VECTOR_ELT(out, 3), 0, NA_INTEGER};
    int *code_p = INTEGER(code);
    for (R_xlen_t i = 0; i < n; i++) {
        if ((i & 1023) == 1023) R_CheckUserInterrupt();
        ctx.index = i;
        code_p[i] = fingerprint_binding(env, STRING_ELT(names, i), &a[i], &b[i], &ctx);
    }
    UNPROTECT(1);
    return out;
}

/*
 * The fingerprint of one binding read that an entry was built from: `name`,
 * the read `status` (as tree_binding_result() reports it) and its `value`.
 * Taking it from the same read keeps the fingerprint and the entry in step
 * even when the binding changes while the global environment is scanned.
 */
SEXP C_jdv_resources_fingerprint_read(SEXP name, SEXP status, SEXP value)
{
    if (TYPEOF(name) != STRSXP || XLENGTH(name) != 1 ||
        TYPEOF(status) != STRSXP || XLENGTH(status) != 1 ||
        STRING_ELT(status, 0) == NA_STRING)
        Rf_error("invalid resource fingerprint read");
    SEXP code;
    double *a, *b;
    SEXP out = PROTECT(fingerprint_result(1, &code, &a, &b));
    a[0] = 0.0;
    b[0] = 0.0;
    const char *text = CHAR(STRING_ELT(status, 0));
    int result = FINGERPRINT_REBUILD;
    if (!fingerprint_ascii_name(STRING_ELT(name, 0))) {
        result = FINGERPRINT_REBUILD;
    } else if (strcmp(text, "unbound") == 0) {
        result = FINGERPRINT_UNBOUND;
    } else if (strcmp(text, "missing") == 0) {
        result = FINGERPRINT_MISSING;
    } else if (strcmp(text, "delayed") == 0) {
        result = FINGERPRINT_DELAYED;
    } else if (strcmp(text, "active") == 0) {
        result = FINGERPRINT_ACTIVE;
    } else if (strcmp(text, "opaque") == 0) {
        result = FINGERPRINT_OPAQUE;
#if JDV_HAS_R46_API
    } else if (strcmp(text, "value") == 0 || strcmp(text, "forced") == 0) {
        fingerprint_context ctx = {VECTOR_ELT(out, 3), 0, NA_INTEGER};
        result = fingerprint_read_value(value, text[0] == 'f', a, b, &ctx);
#endif
    }
    INTEGER(code)[0] = result;
    UNPROTECT(1);
    return out;
}
