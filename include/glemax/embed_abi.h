#ifndef GLEMAX_EMBED_ABI_H
#define GLEMAX_EMBED_ABI_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Append-only opaque control surface for the persistent Monad image.
 *
 * ABI v1 established the table prefix through function_name().  ABI v2 keeps
 * that prefix byte-for-byte stable and adds capability discovery plus
 * structured eval/load results.  Consumers must check struct_size before
 * reading fields added after the v1 prefix. */
#define GLEMAX_EMBED_ABI_VERSION 2u
#define GLEMAX_EMBED_ABI_MIN_VERSION 1u

typedef struct GlemaxMonadImage GlemaxMonadImage;

typedef enum GlemaxEmbedStatus {
    GLEMAX_EMBED_OK = 0,
    GLEMAX_EMBED_ERROR = 1,
    GLEMAX_EMBED_INVALID_ARGUMENT = 2,
} GlemaxEmbedStatus;

typedef struct GlemaxEmbedResult {
    GlemaxEmbedStatus status;
    const char *diagnostic; /* image-owned until the next image operation */
} GlemaxEmbedResult;

enum {
    GLEMAX_EMBED_CAP_STRUCTURED_RESULT = UINT64_C(1) << 0,
    GLEMAX_EMBED_CAP_BINDING_INTROSPECTION = UINT64_C(1) << 1,
    GLEMAX_EMBED_CAP_FUNCTION_INTROSPECTION = UINT64_C(1) << 2,
};

typedef struct GlemaxEmbedABI {
    /* ABI v1 prefix — never reorder or change these fields. */
    uint32_t abi_version;
    uint32_t struct_size;
    GlemaxMonadImage *(*open)(void);
    void (*close)(GlemaxMonadImage *image);
    bool (*eval)(GlemaxMonadImage *image, const char *source);
    bool (*eval_quiet)(GlemaxMonadImage *image, const char *source);
    bool (*load_file)(GlemaxMonadImage *image, const char *path);
    const char *(*last_diagnostic)(const GlemaxMonadImage *image);
    bool (*binding_exists)(GlemaxMonadImage *image, const char *name);
    size_t (*function_count)(const GlemaxMonadImage *image);
    const char *(*function_name)(const GlemaxMonadImage *image, size_t index);

    /* ABI v2 suffix. */
    uint64_t capabilities;
    GlemaxEmbedResult (*eval_result)(GlemaxMonadImage *image, const char *source);
    GlemaxEmbedResult (*eval_quiet_result)(GlemaxMonadImage *image, const char *source);
    GlemaxEmbedResult (*load_file_result)(GlemaxMonadImage *image, const char *path);
} GlemaxEmbedABI;

#define GLEMAX_EMBED_ABI_V1_SIZE offsetof(GlemaxEmbedABI, capabilities)
#define GLEMAX_EMBED_ABI_HAS(abi_ptr, field) \
    ((abi_ptr)->struct_size >= \
        offsetof(GlemaxEmbedABI, field) + sizeof((abi_ptr)->field))

const GlemaxEmbedABI *glemax_embed_abi(void);

#ifdef __cplusplus
}
#endif

#endif
