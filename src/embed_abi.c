#include <glemax/embed_abi.h>
#include "monad_image.h"

static GlemaxMonadImage *embed_open(void) {
  return glemax_monad_image_open(GLEMAX_MONAD_IMAGE_COMPILE, NULL);
}

static GlemaxEmbedResult embed_result(bool ok, const GlemaxMonadImage *image) {
    return (GlemaxEmbedResult) {
        .status = ok ? GLEMAX_EMBED_OK : GLEMAX_EMBED_ERROR,
        .diagnostic = ok ? NULL : glemax_monad_image_last_diagnostic(image),
    };
}

static GlemaxEmbedResult embed_eval_result(GlemaxMonadImage *image,
                                           const char *source) {
    if (!image || !source)
        return (GlemaxEmbedResult) { GLEMAX_EMBED_INVALID_ARGUMENT,
                                     "image and source are required" };
    return embed_result(glemax_monad_image_eval(image, source), image);
}

static GlemaxEmbedResult embed_eval_quiet_result(GlemaxMonadImage *image,
                                                 const char *source) {
    if (!image || !source)
        return (GlemaxEmbedResult) { GLEMAX_EMBED_INVALID_ARGUMENT,
                                     "image and source are required" };
    return embed_result(glemax_monad_image_eval_quiet(image, source), image);
}

static GlemaxEmbedResult embed_load_file_result(GlemaxMonadImage *image,
                                                const char *path) {
    if (!image || !path)
        return (GlemaxEmbedResult) { GLEMAX_EMBED_INVALID_ARGUMENT,
                                     "image and path are required" };
    return embed_result(glemax_monad_image_load_file(image, path), image);
}

const GlemaxEmbedABI *glemax_embed_abi(void) {
    static const GlemaxEmbedABI abi = {
        .abi_version = GLEMAX_EMBED_ABI_VERSION,
        .struct_size = sizeof(GlemaxEmbedABI),
        .open = embed_open,
        .close = glemax_monad_image_close,
        .eval = glemax_monad_image_eval,
        .eval_quiet = glemax_monad_image_eval_quiet,
        .load_file = glemax_monad_image_load_file,
        .last_diagnostic = glemax_monad_image_last_diagnostic,
        .binding_exists = glemax_monad_image_binding_exists,
        .function_count = glemax_monad_image_function_count,
        .function_name = glemax_monad_image_function_name,
        .capabilities = GLEMAX_EMBED_CAP_STRUCTURED_RESULT |
                        GLEMAX_EMBED_CAP_BINDING_INTROSPECTION |
                        GLEMAX_EMBED_CAP_FUNCTION_INTROSPECTION,
        .eval_result = embed_eval_result,
        .eval_quiet_result = embed_eval_quiet_result,
        .load_file_result = embed_load_file_result,
    };
    return &abi;
}
