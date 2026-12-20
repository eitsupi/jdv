/* A write-only connection that keeps the first bytes written to it.
 *
 * Printed output is diverted here with sink() so that only a bounded prefix
 * is held in memory, however much the printing method writes. Text is kept
 * as the bytes R writes, in the native encoding; the R code converts it.
 *
 * The capture state is owned by an external pointer, not by the connection,
 * so that closing or destroying the connection never frees memory the R code
 * still reads, and releasing the state detaches it from a connection that is
 * still alive. Both may happen in either order.
 */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Connections.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(R_CONNECTIONS_VERSION) && R_CONNECTIONS_VERSION == 1
#define JDV_CAPTURE 1
#else
#define JDV_CAPTURE 0
#endif

SEXP C_jdv_capture_available(void)
{
    return Rf_ScalarLogical(JDV_CAPTURE);
}

#if JDV_CAPTURE

typedef struct {
    char *buffer;     /* capacity + 1 bytes, for the terminator vsnprintf writes */
    size_t capacity;
    size_t length;
    int overflow;     /* more was written than was kept */
    int failed;       /* a write could not be measured */
    int flushed;      /* this connection was flushed since the last arm */
    Rconnection con;  /* NULL once the connection is destroyed */
} capture_state;

static capture_state *capture_get(SEXP handle)
{
    if (TYPEOF(handle) != EXTPTRSXP) Rf_error("Invalid capture handle.");
    return (capture_state *)R_ExternalPtrAddr(handle);
}

static void capture_free(SEXP handle)
{
    capture_state *state;
    if (TYPEOF(handle) != EXTPTRSXP) return;
    state = (capture_state *)R_ExternalPtrAddr(handle);
    if (!state) return;
    R_ClearExternalPtr(handle);
    if (state->con) state->con->private = NULL;
    free(state->buffer);
    free(state);
}

static void capture_keep(capture_state *state, const char *data, size_t n)
{
    size_t room = state->capacity - state->length;
    if (n > room) {
        if (room) memcpy(state->buffer + state->length, data, room);
        state->length = state->capacity;
        state->overflow = 1;
    } else if (n) {
        memcpy(state->buffer + state->length, data, n);
        state->length += n;
    }
}

static Rboolean capture_open(Rconnection con)
{
    con->isopen = TRUE;
    con->canwrite = TRUE;
    con->canread = FALSE;
    return TRUE;
}

static void capture_close(Rconnection con)
{
    con->isopen = FALSE;
}

static void capture_destroy(Rconnection con)
{
    capture_state *state = (capture_state *)con->private;
    if (state) state->con = NULL;
    con->private = NULL;
}

static int capture_fflush(Rconnection con)
{
    capture_state *state = (capture_state *)con->private;
    if (state) state->flushed = 1;
    return 0;
}

/* What is left out is accepted as written, so R does not report an error. */
static size_t capture_write(const void *ptr, size_t size, size_t n,
                            Rconnection con)
{
    capture_state *state = (capture_state *)con->private;
    if (!state) return n;
    if (size && n > SIZE_MAX / size) {
        state->failed = 1;
        return n;
    }
    capture_keep(state, (const char *)ptr, size * n);
    return n;
}

/* Format directly into the space left, so that no write allocates a buffer
   of its own size, as the default formatting does. */
static int capture_vfprintf(Rconnection con, const char *format, va_list ap)
{
    capture_state *state = (capture_state *)con->private;
    size_t room;
    int needed;
    va_list aq;
    if (!state) return 0;
    room = state->capacity - state->length;
    va_copy(aq, ap);
    if (room) needed = vsnprintf(state->buffer + state->length, room + 1,
                                 format, aq);
    else needed = vsnprintf(NULL, 0, format, aq);
    va_end(aq);
    if (needed < 0) {
        state->failed = 1;
        return needed;
    }
    if ((size_t)needed > room) {
        state->length = state->capacity;
        state->overflow = 1;
    } else {
        state->length += (size_t)needed;
    }
    return needed;
}

/* list(connection, handle) for a new capture that keeps up to `capacity`
   bytes. The connection is not yet open. */
SEXP C_jdv_capture_new(SEXP capacity)
{
    double bytes = Rf_asReal(capacity);
    capture_state *state;
    Rconnection con;
    SEXP handle, connection, result;
    if (!(bytes >= 0 && bytes <= 64.0 * 1024 * 1024))
        Rf_error("Invalid capture capacity.");
    /* The handle and its finalizer exist before anything is allocated, so an
       allocation error below leaks nothing. */
    handle = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
    R_RegisterCFinalizerEx(handle, capture_free, TRUE);
    state = (capture_state *)calloc(1, sizeof(*state));
    if (!state) Rf_error("Cannot allocate the capture state.");
    R_SetExternalPtrAddr(handle, state);
    state->buffer = (char *)malloc((size_t)bytes + 1);
    if (!state->buffer) Rf_error("Cannot allocate the capture buffer.");
    state->capacity = (size_t)bytes;
    connection = PROTECT(R_new_custom_connection("jdv capture", "w",
                                                 "jdv_capture", &con));
    con->private = state;
    con->open = capture_open;
    con->close = capture_close;
    con->destroy = capture_destroy;
    con->write = capture_write;
    con->vfprintf = capture_vfprintf;
    con->fflush = capture_fflush;
    con->text = TRUE;
    con->blocking = TRUE;
    state->con = con;
    result = PROTECT(Rf_allocVector(VECSXP, 2));
    SET_VECTOR_ELT(result, 0, connection);
    SET_VECTOR_ELT(result, 1, handle);
    UNPROTECT(3);
    return result;
}

/* Forget earlier flushes; see C_jdv_capture_check(). */
SEXP C_jdv_capture_arm(SEXP handle)
{
    capture_state *state = capture_get(handle);
    if (state) state->flushed = 0;
    return R_NilValue;
}

/* Whether the connection is alive, open, and was flushed since it was armed:
   flush(stdout()) flushes only the active output diversion. */
SEXP C_jdv_capture_check(SEXP handle)
{
    capture_state *state = capture_get(handle);
    return Rf_ScalarLogical(state && state->con && state->con->isopen &&
                            state->flushed);
}

/* Whether the connection still exists: once it is destroyed, its number may
   belong to another connection. */
SEXP C_jdv_capture_alive(SEXP handle)
{
    capture_state *state = capture_get(handle);
    return Rf_ScalarLogical(state && state->con);
}

/* list(bytes, overflow, failed): a copy of what was kept. */
SEXP C_jdv_capture_take(SEXP handle)
{
    capture_state *state = capture_get(handle);
    SEXP result, bytes;
    if (!state) Rf_error("The capture was released.");
    result = PROTECT(Rf_allocVector(VECSXP, 3));
    bytes = Rf_allocVector(RAWSXP, (R_xlen_t)state->length);
    SET_VECTOR_ELT(result, 0, bytes);
    if (state->length) memcpy(RAW(bytes), state->buffer, state->length);
    SET_VECTOR_ELT(result, 1, Rf_ScalarLogical(state->overflow));
    SET_VECTOR_ELT(result, 2, Rf_ScalarLogical(state->failed));
    UNPROTECT(1);
    return result;
}

/* Free the buffer now instead of when the handle is collected. Safe to call
   more than once. */
SEXP C_jdv_capture_release(SEXP handle)
{
    capture_free(handle);
    return R_NilValue;
}

#else

static SEXP capture_unavailable(void)
{
    Rf_error("Output capture is not available in this build.");
    return R_NilValue;
}

SEXP C_jdv_capture_new(SEXP capacity)
{
    (void)capacity;
    return capture_unavailable();
}

SEXP C_jdv_capture_arm(SEXP handle)
{
    (void)handle;
    return capture_unavailable();
}

SEXP C_jdv_capture_check(SEXP handle)
{
    (void)handle;
    return capture_unavailable();
}

SEXP C_jdv_capture_alive(SEXP handle)
{
    (void)handle;
    return Rf_ScalarLogical(0);
}

SEXP C_jdv_capture_take(SEXP handle)
{
    (void)handle;
    return capture_unavailable();
}

SEXP C_jdv_capture_release(SEXP handle)
{
    (void)handle;
    return R_NilValue;
}

#endif
