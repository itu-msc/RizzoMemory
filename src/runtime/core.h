#pragma once

#include "allocation.h"
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <stdio.h>
#include <stdbool.h>
#include <string.h>
#include <inttypes.h>

#ifndef RZ_HEAP_DESTINATION
#define RZ_HEAP_DESTINATION 0
#endif

#ifdef _WIN32
#include <malloc.h>
#define alloca _alloca
#else
#include <alloca.h>
#endif
typedef int32_t rz_refcount_t;

typedef enum rz_object_type {
    RZ_OBJECT = 0,
    RZ_STRING = 1,
    RZ_SIGNAL = 2,
    RZ_PARTIAL_APP = 3,
} rz_object_type_t;

/*TODO: how big should these fields be? */
typedef struct rz_header {
    uint16_t num_fields;         /* number of fields in constructor, recursively free - needs 6 bits */
    uint8_t tag;                 /* tag of constructor for case matching - needs 6 bits */
    uint8_t obj_type;            /* is this a signal? A regular memory block? A string? for deallocation logic! - needs 4 */
    rz_refcount_t refcount;      /* ref count - 16? 24 maybe */
} rz_header_t;

typedef struct rz_object {
    rz_header_t header;
    /* fields follow */
} rz_object_t;

static inline uint16_t rz_object_tag(rz_object_t* obj) {
    return obj->header.tag;
}

static inline rz_object_type_t rz_object_get_type(rz_object_t* obj) {
    return (rz_object_type_t)obj->header.obj_type;
}

typedef struct rz_box rz_box_t;
typedef struct rz_function rz_function_t;

/* TODO: consider a fast C-version for no stack allocations
         and a closure one:
         typedef rz_box_t(rz_fun)(rz_function_t *fun, rz_box_t arg); */
typedef rz_box_t(rz_fun)(size_t num_args, rz_box_t* args);

typedef enum {
    RZ_BOX_INT,
    RZ_BOX_STRING_LITERAL,
    RZ_BOX_PTR,
} rz_box_kind_t;

typedef struct rz_box {
    rz_box_kind_t kind;
    union {
        int64_t i64;
        rz_fun* c_fun_ptr;
        rz_object_t* obj;
        char* str; /*pointer so its keeps the size of the struct */
    } as; 
} rz_box_t;

#if RZ_HEAP_DESTINATION
/* A destination owns its payload only after a terminal signal constructor fills it. */
typedef struct rz_destination {
    bool filled;
    rz_box_t head, tail;
} rz_destination_t;

/* The runtime calls generated functions synchronously on the heap's thread.
   Only the exact callee may claim this slot, once, at function entry. */
static rz_destination_t *rz_pending_destination;
static rz_fun *rz_pending_destination_fn;

static inline rz_destination_t *rz_destination_claim(rz_fun *exact_fn) {
    if (rz_pending_destination_fn != exact_fn)
        return NULL;
    rz_destination_t *dest = rz_pending_destination;
    rz_pending_destination = NULL;
    rz_pending_destination_fn = NULL;
    return dest;
}

static inline rz_box_t rz_call_destination(rz_fun *fn, size_t argc, rz_box_t *args, rz_destination_t *dest) {
    if (dest == NULL)
        return fn(argc, args);
    rz_destination_t *previous = rz_pending_destination;
    rz_fun *previous_fn = rz_pending_destination_fn;
    rz_pending_destination = dest;
    rz_pending_destination_fn = fn;
    rz_box_t result = fn(argc, args);
    rz_pending_destination = previous;
    rz_pending_destination_fn = previous_fn;
    return result;
}
#endif

bool rz_is_boxed(rz_box_t box) {
    return box.kind == RZ_BOX_INT || box.kind == RZ_BOX_STRING_LITERAL;
}

static inline rz_box_kind_t rz_box_kind(rz_box_t box) {
    return box.kind;
}

#define rz_make_int(v) ((rz_box_t){ .kind = RZ_BOX_INT, .as.i64 = (v) })
#define RZ_UNIT (rz_make_int(0))

static inline int64_t rz_unbox_int(rz_box_t box) {
    return (int64_t)box.as.i64;
}

#define rz_make_ptr(target) ((rz_box_t){ .kind = RZ_BOX_PTR, .as.obj = (target) })

static inline rz_object_t* rz_unbox_ptr(rz_box_t box) {
    return box.as.obj;
}

#define rz_make_str_lit(target) ((rz_box_t){ .kind = RZ_BOX_STRING_LITERAL, .as.str = (target) })

static inline char* rz_unbox_str_lit(rz_box_t box) {
    return box.as.str;
}

/* TODO: double check that booleans are never reference counted */
#define RZ_TAG_BOOL_TRUE 0
#define RZ_TAG_BOOL_FALSE 1
static rz_object_t RZ_BOOL_TRUE = { .header = { .num_fields = 0, .tag = RZ_TAG_BOOL_TRUE, .refcount = -1 } };
static rz_object_t RZ_BOOL_FALSE = { .header = { .num_fields = 0, .tag = RZ_TAG_BOOL_FALSE, .refcount = -1 } };
static inline rz_object_t* rz_bool_ctor(bool b) {
    return b ? &RZ_BOOL_TRUE : &RZ_BOOL_FALSE;
}

typedef struct rz_object_fields {
    rz_object_t _base;
    rz_box_t fields[1];
} rz_object_fields_t;

typedef struct rz_string {
    rz_object_t _base;
    size_t byte_length;
    char bytes[];
} rz_string_t;

/* helper function to get field. Instead of casting to [rz_object_fields_t*] */
static inline rz_box_t rz_object_get_field(rz_object_t* obj, int16_t idx) {
    if (idx >= obj->header.num_fields) {
        printf("Tried to access field '%d' out of '%d'", idx, obj->header.num_fields);
        exit(1);
    }
    rz_object_fields_t* objf = (rz_object_fields_t*) obj;
    return objf->fields[idx];
}

rz_object_t *rz_ctor(int16_t tag, int16_t num_fields, rz_box_t* args) {
    rz_object_fields_t* obj = (rz_object_fields_t*) rz_malloc(sizeof(rz_object_t) + num_fields * sizeof(rz_box_t));
    obj->_base.header.tag = tag;
    obj->_base.header.num_fields = num_fields;
    obj->_base.header.refcount = 1;
    obj->_base.header.obj_type = RZ_OBJECT;
    for (int i = 0; i < num_fields; i++) {
        rz_box_t field = args[i];
        obj->fields[i] = field;
    }
    return (rz_object_t*)obj;
}

#define rz_ctor_var(tag, num_fields, ...) rz_ctor(tag, num_fields, (rz_box_t[]){__VA_ARGS__})

static inline bool rz_box_is_string(rz_box_t box) {
    return box.kind == RZ_BOX_STRING_LITERAL
        || (box.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(box)) == RZ_STRING);
}

static inline const char* rz_string_data(rz_box_t box) {
    if (box.kind == RZ_BOX_STRING_LITERAL) {
        return rz_unbox_str_lit(box);
    }
    if (box.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(box)) == RZ_STRING) {
        return ((rz_string_t*)rz_unbox_ptr(box))->bytes;
    }
    fprintf(stderr, "Runtime error: expected string box, got kind %d\n", box.kind);
    exit(1);
}

static inline size_t rz_string_byte_length(rz_box_t box) {
    if (box.kind == RZ_BOX_STRING_LITERAL) {
        return strlen(rz_unbox_str_lit(box));
    }
    if (box.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(box)) == RZ_STRING) {
        return ((rz_string_t*)rz_unbox_ptr(box))->byte_length;
    }
    fprintf(stderr, "Runtime error: expected string box, got kind %d\n", box.kind);
    exit(1);
}

static inline rz_string_t* rz_alloc_string(size_t len) {
    rz_string_t* str = (rz_string_t*) rz_malloc(sizeof(rz_string_t) + len + 1);
    str->_base.header.tag = 0;
    str->_base.header.num_fields = 0;
    str->_base.header.obj_type = RZ_STRING;
    str->_base.header.refcount = 1;
    str->byte_length = len;
    str->bytes[len] = '\0';
    return str;
}

static inline rz_box_t rz_make_string_len(const char* bytes, size_t len) {
    rz_string_t* str = rz_alloc_string(len);
    memcpy(str->bytes, bytes, len);
    return rz_make_ptr((rz_object_t*)str);
}

static inline size_t rz_utf8_codepoint_width(unsigned char lead) {
    if ((lead & 0x80) == 0x00) return 1;
    if ((lead & 0xE0) == 0xC0) return 2;
    if ((lead & 0xF0) == 0xE0) return 3;
    if ((lead & 0xF8) == 0xF0) return 4;
    fprintf(stderr, "Runtime error: invalid UTF-8 leading byte 0x%02X\n", lead);
    exit(1);
}

static inline bool rz_string_eq_content(rz_box_t a, rz_box_t b) {
    size_t a_len = rz_string_byte_length(a);
    size_t b_len = rz_string_byte_length(b);
    return a_len == b_len && memcmp(rz_string_data(a), rz_string_data(b), a_len) == 0;
}

static inline void rz_refcount_inc(rz_object_t* obj) {
    if (obj) obj->header.refcount++;
}

/* forward declare from heap.h */
static void rz_signal_free(rz_object_t* obj);
static rz_object_t* rz_reset_signal(rz_object_t* obj);
static void rz_refcount_dec_box(rz_box_t box);
static void rz_free_pap(rz_object_t* obj);
static inline void rz_refcount_dec(rz_object_t* obj) {
    if (!obj) return;
    rz_refcount_t new_count = --obj->header.refcount;
    
    if (0 == new_count) {
        switch (obj->header.obj_type) {
            case RZ_SIGNAL: {
                rz_signal_free(obj);
            } break;
            case RZ_PARTIAL_APP: {
                rz_free_pap(obj);
            } break;
            case RZ_OBJECT: {
                rz_object_fields_t *objf = (rz_object_fields_t*)obj;
                uint16_t end = obj->header.num_fields;
                for (uint16_t i = 0; i < end; i++) {
                    rz_box_t field = objf->fields[i];
                    rz_refcount_dec_box(field);
                }
                rz_free(obj);
            } break;
            case RZ_STRING: {
#ifdef __RZ_DEBUG_MALLOC
                printf("Freeing string: %.*s\n", (int)((rz_string_t*)obj)->byte_length, ((rz_string_t*)obj)->bytes);
#endif
                rz_free(obj);
            }
        }
    }

}

static rz_object_t* rz_reset_object(rz_object_t* obj) {
    if (obj && obj->header.obj_type == RZ_SIGNAL) {
        return rz_reset_signal(obj);
    }

    /* reset-shared */
    if(obj->header.refcount != 1) {
        rz_refcount_dec(obj);
        return NULL;
    }
    /* reset-unique - assuming refcount == 1*/
    rz_object_fields_t* objf = (rz_object_fields_t*)obj;
    size_t end = obj->header.num_fields;
    for (uint16_t i = 0; i < end; i++) {
        rz_refcount_dec_box(objf->fields[i]);
    }
    return obj;
}

/* Transfer the selected fields of a unique ordinary constructor. On failure
   the caller must perform the original increments and drop or reset. */
static inline bool rz_perceus_try_drop(rz_box_t owner, uint64_t mask, bool keep_storage) {
    if (owner.kind != RZ_BOX_PTR || owner.as.obj == NULL || mask == 0)
        return false;
    rz_object_t *obj = owner.as.obj;
    if (obj->header.obj_type != RZ_OBJECT || obj->header.refcount != 1)
        return false;
    uint16_t count = obj->header.num_fields;
    if (count > 64)
        return false;
    uint64_t all = count == 64 ? UINT64_MAX : (UINT64_C(1) << count) - 1;
    if ((mask & ~all) != 0)
        return false;

    if (!keep_storage)
        obj->header.refcount = 0;
    if (mask != all) {
        rz_object_fields_t *objf = (rz_object_fields_t*)obj;
        for (uint16_t i = 0; i < count; i++) {
            if ((mask & (UINT64_C(1) << i)) == 0)
                rz_refcount_dec_box(objf->fields[i]);
        }
    }
    if (!keep_storage)
        rz_free(obj);
    return true;
}

/* assuming obj.num_fields = len(args) - that should've been guaranteed by the refcount module */
static rz_object_t* rz_reuse_object(rz_object_t* obj, int16_t tag, int16_t num_fields, rz_box_t* args) {
    /* reuse-shared */
    if(obj == NULL) return rz_ctor(tag, num_fields, args);
    /* reuse-unique */
    obj->header.obj_type = RZ_OBJECT;
    obj->header.tag = tag;
    obj->header.num_fields = num_fields;
    rz_object_fields_t* objf = (rz_object_fields_t*)obj;
    size_t end = obj->header.num_fields;
    for (size_t i = 0; i < end; i++) {
        objf->fields[i] = args[i];
    }
#ifdef __RZ_DEBUG_MALLOC
    printf("reuse: %p with tag %d and %d fields\n", (void*)obj, obj->header.tag, obj->header.num_fields);
#endif
    return obj;
}

/* The compiler guarantees that the masked arguments are unchanged projections
   of the reset object's fields. Only an exact ordinary layout can retain them. */
static inline rz_object_t* rz_reuse_object_preserving(rz_object_t* obj, int16_t tag, int16_t num_fields, uint64_t mask, rz_box_t* args) {
    if (obj == NULL || obj->header.obj_type != RZ_OBJECT || obj->header.refcount != 1
        || num_fields <= 0 || num_fields > 64 || obj->header.num_fields != num_fields
        || obj->header.tag != tag || mask == 0)
        return rz_reuse_object(obj, tag, num_fields, args);
    uint64_t all = num_fields == 64 ? UINT64_MAX : (UINT64_C(1) << num_fields) - 1;
    if ((mask & ~all) != 0)
        return rz_reuse_object(obj, tag, num_fields, args);

    obj->header.obj_type = RZ_OBJECT;
    obj->header.tag = tag;
    obj->header.num_fields = num_fields;
    rz_object_fields_t* objf = (rz_object_fields_t*)obj;
    for (int i = 0; i < num_fields; i++) {
        if ((mask & (UINT64_C(1) << i)) == 0)
            objf->fields[i] = args[i];
    }
#ifdef __RZ_DEBUG_MALLOC
    printf("reuse: %p with tag %d and %d fields\n", (void*)obj, obj->header.tag, obj->header.num_fields);
#endif
    return obj;
}

static inline void rz_refcount_dec_box(rz_box_t box) {
    if (!rz_is_boxed(box) && box.as.obj) {
        rz_refcount_dec(box.as.obj);
    }
}

static inline void rz_refcount_inc_box(rz_box_t box) {
    if (!rz_is_boxed(box) && box.as.obj) {
        rz_refcount_inc(box.as.obj);
    }
}

typedef struct rz_function {
    rz_object_t _base;
    rz_fun* fun;       /* pointer to the C-function to call */
    /* free variables, closure */
} rz_function_t;

typedef struct rz_function_args {
    rz_function_t _base;
    rz_box_t args[];
} rz_function_args_t;

#define ARGS_OF(f) ((rz_function_args_t*)f)
#define ARGS_OF_BOXED(f) (((rz_box_t*)(f + 1)))

static inline size_t rz_function_get_arity(rz_function_t* fun) {
    return fun->_base.header.tag;
}

/* const-app-full */
rz_box_t rz_call(rz_fun* f, size_t num_args, rz_box_t* args) {
    return f(num_args, args);
}

static inline rz_function_t *rz_malloc_func(rz_fun *f, int64_t arity, size_t num_free_vars) {
    size_t size = offsetof(rz_function_args_t, args) + num_free_vars * sizeof(rz_box_t);
    rz_function_t* fun = (rz_function_t*) rz_malloc(size);
    fun->_base.header.num_fields = num_free_vars;
    fun->_base.header.refcount = 1;
    fun->_base.header.obj_type = RZ_PARTIAL_APP;
    fun->fun = f;
    fun->_base.header.tag = arity; // fun->arity = arity;
    return fun;
}

static void rz_free_pap(rz_object_t* obj) {
    rz_function_t* fun = (rz_function_t*) obj;
    rz_function_args_t* fun_args = ARGS_OF(fun);
    int16_t n = fun->_base.header.num_fields;
    for (size_t i = 0; i < n; i++) {
        rz_refcount_dec_box(fun_args->args[i]);
    }
    rz_free(fun);
}

static inline rz_box_t rz_make_ptr_fun(rz_function_t* fun) {
    return (rz_box_t){ .kind = RZ_BOX_PTR, .as.obj = (rz_object_t*) fun };
}

static inline rz_function_t* rz_unbox_fun(rz_box_t box) {
    return (rz_function_t*) box.as.obj;
}

/* const-app-part - partial app of C function */
rz_box_t rz_lift_c_fun(rz_fun* f, int64_t arity, rz_box_t* free_vars, size_t num_free_vars) {
    rz_function_t* fun = rz_malloc_func(f, arity, num_free_vars);
    rz_function_args_t* fun_args = ARGS_OF(fun);
    for (int i = 0; i < num_free_vars; i++) {
        fun_args->args[i] = free_vars[i];
    }
    return rz_make_ptr_fun(fun);
}

#if RZ_HEAP_DESTINATION
static inline rz_box_t rz_apply1_destination(rz_object_t* fun_obj, rz_box_t arg, rz_destination_t *dest) {
#else
static inline rz_box_t rz_apply1(rz_object_t* fun_obj, rz_box_t arg) {
#endif
    rz_function_t* fun = (rz_function_t*)fun_obj;
    size_t fun_arity = rz_function_get_arity(fun);
    rz_fun* function_ptr = fun->fun;
    if(fun_arity == fun->_base.header.num_fields + 1) {
        /* var-app-full */
        size_t n = fun->_base.header.num_fields;
        /* Alternatively 'rz_box_t args[n + 1]' but that doesn work for all C-compilers */
        rz_box_t* args = (rz_box_t*) alloca((n + 1) * sizeof(rz_box_t));
        rz_function_args_t* fun_free_args = ARGS_OF(fun);
        for(int i = 0; i < n; i++) {
            rz_refcount_inc_box(args[i] = fun_free_args->args[i]);
        }
        args[n] = arg;
        rz_refcount_dec(fun_obj);
#if RZ_HEAP_DESTINATION
        return rz_call_destination(function_ptr, n + 1, args, dest);
#else
        return function_ptr(n + 1, args);
#endif
    } else { 
        /* var-app-part */
        /* TODO: reuse fun if unique - or can we entirely skip copying step? */
        rz_function_t* copy = rz_malloc_func(function_ptr, fun_arity, fun->_base.header.num_fields + 1);
        rz_function_args_t* fun_free_args = ARGS_OF(fun);
        rz_function_args_t* copy_free_args = ARGS_OF(copy);
        size_t n = fun->_base.header.num_fields;
        copy_free_args->args[n] = arg;
        for(int i = 0; i < n; i++) {
            rz_box_t arg = copy_free_args->args[i] = fun_free_args->args[i];
            rz_refcount_inc_box(arg);
        }
        rz_refcount_dec(fun_obj);
        return rz_make_ptr_fun(copy);
    }
}

#if RZ_HEAP_DESTINATION
static inline rz_box_t rz_apply1(rz_object_t* fun_obj, rz_box_t arg) {
    return rz_apply1_destination(fun_obj, arg, NULL);
}
#endif

static inline rz_fun *rz_retained_exact(rz_box_t f, unsigned arity) {
    if (f.kind != RZ_BOX_PTR || !f.as.obj ||
        f.as.obj->header.obj_type != RZ_PARTIAL_APP ||
        f.as.obj->header.refcount <= 0 ||
        f.as.obj->header.num_fields != 0 || f.as.obj->header.tag != arity)
        return NULL;
    return rz_unbox_fun(f)->fun;
}

/* The caller retains f and transfers ownership of a. */
static inline rz_box_t rz_apply1_retained(rz_box_t f, rz_box_t a) {
    rz_fun *fn = rz_retained_exact(f, 1);
    if (fn)
        return fn(1, (rz_box_t[]){a});
    rz_refcount_inc_box(f);
    return rz_apply1(rz_unbox_ptr(f), a);
}

/* Only for consecutive applications where the intermediate has one use.
   The caller retains f and transfers ownership of both arguments. */
static inline rz_box_t rz_apply2_retained(rz_box_t f, rz_box_t a, rz_box_t b) {
    rz_fun *fn = rz_retained_exact(f, 2);
    if (fn)
        return fn(2, (rz_box_t[]){a,b});
    rz_refcount_inc_box(f);
    rz_box_t p = rz_apply1(rz_unbox_ptr(f), a);
    return rz_apply1(rz_unbox_ptr(p), b);
}

static inline rz_box_t rz_signal_eq(rz_object_t *a, rz_object_t *b);
static inline rz_box_t rz_eq(rz_box_t a, rz_box_t b) {
    if (rz_box_is_string(a) || rz_box_is_string(b)) {
        bool both_strings = rz_box_is_string(a) && rz_box_is_string(b);
        return rz_make_ptr(rz_bool_ctor(both_strings && rz_string_eq_content(a, b)));
    }
    if (rz_box_kind(a) != rz_box_kind(b)) return rz_make_ptr( rz_bool_ctor(false) );
    if (rz_box_kind(a) == RZ_BOX_INT) {
        return rz_make_ptr( rz_bool_ctor(rz_unbox_int(a) == rz_unbox_int(b)) );
    } else {
        switch (rz_object_get_type(rz_unbox_ptr(a))) {
            case RZ_SIGNAL:      return rz_signal_eq(rz_unbox_ptr(a), rz_unbox_ptr(b));
            case RZ_STRING:      return rz_make_ptr(rz_bool_ctor(rz_string_eq_content(a, b)));
            case RZ_PARTIAL_APP: return rz_make_ptr(rz_bool_ctor(false));
            case RZ_OBJECT: {
                rz_object_t* a_obj = rz_unbox_ptr(a);
                rz_object_t* b_obj = rz_unbox_ptr(b);
                if (rz_object_tag(a_obj) != rz_object_tag(b_obj)
                    || a_obj->header.num_fields != b_obj->header.num_fields) {
                    return rz_make_ptr( rz_bool_ctor(false) );
                }
                rz_object_fields_t* a_fields = (rz_object_fields_t*)a_obj;
                rz_object_fields_t* b_fields = (rz_object_fields_t*)b_obj;
                for (size_t i = 0; i < a_obj->header.num_fields; i++) {
                    rz_box_t field_equality = rz_eq(a_fields->fields[i], b_fields->fields[i]);
                    switch (rz_object_tag(rz_unbox_ptr(field_equality))) {
                        case RZ_TAG_BOOL_FALSE: return field_equality;
                        default: continue;
                    }
                }
                return rz_make_ptr( rz_bool_ctor(true) );
            }
            default: {
                fprintf(stderr, "Runtime error: equality not defined for objects of type '%d'\n", rz_object_get_type(rz_unbox_ptr(a)));
                exit(1);
            }
        }
    }
}

