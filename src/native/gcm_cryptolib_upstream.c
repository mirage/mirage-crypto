/* Compiles AArch64cryptolib's AES-GCM. It may only be called once the CPU is
   known to have the AES and PMULL instructions. */

#include "mirage_crypto.h"

#ifdef __mc_ACCELERATE_ARM64__
#include "gcm_cryptolib.h"
/* The header is already included, so this stays: the IPsec variants, which
   are not used, are left out, and their files with them. */
#undef IPSEC_ENABLED
#include "aarch64cryptolib/AArch64cryptolib_aes_gcm.c"
#endif
