#include <glemax/embed_abi.h>
#include <stddef.h>
#include <stdint.h>

_Static_assert(GLEMAX_EMBED_ABI_VERSION == 2u, "unexpected embed ABI version");
_Static_assert(GLEMAX_EMBED_ABI_MIN_VERSION == 1u, "v1 prefix must remain supported");
_Static_assert(offsetof(GlemaxEmbedABI, abi_version) == 0, "version must lead ABI table");
_Static_assert(offsetof(GlemaxEmbedABI, struct_size) == sizeof(uint32_t),
               "size must be the second ABI field");
_Static_assert(GLEMAX_EMBED_ABI_V1_SIZE == offsetof(GlemaxEmbedABI, capabilities),
               "v2 fields must append to the v1 prefix");

int main(void) {
    GlemaxEmbedABI abi = { .struct_size = GLEMAX_EMBED_ABI_V1_SIZE };
    if (GLEMAX_EMBED_ABI_HAS(&abi, capabilities)) return 1;
    abi.struct_size = sizeof abi;
    if (!GLEMAX_EMBED_ABI_HAS(&abi, load_file_result)) return 2;
    return 0;
}
