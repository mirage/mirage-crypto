/* AArch64cryptolib's names, prefixed so that they do not clash with a copy of
   the library linked in the same program. */
#define rcon                          mc_cryptolib_rcon
#define rijndael_sbox                 mc_cryptolib_sbox
#define armv8_aes_gcm_set_constants   mc_cryptolib_set_constants
#define armv8_aes_gcm_set_counter     mc_cryptolib_set_counter
#define armv8_enc_aes_gcm_full        mc_cryptolib_enc_full
#define armv8_enc_aes_gcm_from_state  mc_cryptolib_enc_from_state
#define armv8_dec_aes_gcm_full        mc_cryptolib_dec_full
#define armv8_dec_aes_gcm_from_state  mc_cryptolib_dec_from_state

/* Which cores the code is scheduled for. The layout of the structures depends on
   it, so all that include the header must agree. */
#define PERF_GCM_BIG

#include "aarch64cryptolib/AArch64cryptolib.h"
