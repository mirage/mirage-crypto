/* OCaml stubs for AES-GCM with AArch64cryptolib.
 *
 * The library reads up to 15 bytes past the end of its inputs, and writes up to
 * 15 bytes past the end of its outputs. So it works on a copy that has room for
 * this, never on the OCaml values.
 */

#include "mirage_crypto.h"

#include <caml/alloc.h>
#include <caml/fail.h>

#ifdef __mc_ACCELERATE_ARM64__

#include <stdlib.h>
#include <string.h>
#include "gcm_cryptolib.h"

#define TAG 16
#define SLACK 16 /* room needed after each buffer */
#define NONCE 12

/* Zeroes secrets. The barrier keeps the compiler from dropping the memset of
   memory that is not read again. */
static void wipe (void *p, size_t len) {
  memset (p, 0, len);
  __asm__ __volatile__ ("" : : "r" (p) : "memory");
}

/* One allocation for both inputs, each followed by SLACK zeroed bytes: the
   associated data at the start, then the text, which is processed in place. */
static uint8_t *copy_inputs (value adata, const uint8_t *src, size_t len, uint8_t **text) {
  size_t a = caml_string_length (adata);
  uint8_t *p = malloc (a + SLACK + len + SLACK);

  if (!p) caml_raise_out_of_memory ();
  *text = p + a + SLACK;
  memcpy (p, String_val (adata), a);
  memset (p + a, 0, SLACK);
  memcpy (*text, src, len);
  memset (*text + len, 0, SLACK);
  return p;
}

/* The state for one message. The OCaml side only calls with a NONCE bytes
   nonce, for which setting the counter cannot fail: nothing raises while the
   key is in cc. The caller wipes cc. */
static void set_state (value key, value nonce, armv8_cipher_constants_t *cc, armv8_cipher_state_t *cs) {
  uint8_t n[NONCE + SLACK] = { 0 };

  memcpy (cc, String_val (key), sizeof (*cc));
  memset (cs, 0, sizeof (*cs));
  cs->constants = cc;
  memcpy (n, String_val (nonce), NONCE);
  (void) armv8_aes_gcm_set_counter (n, NONCE * 8, cs);
}

CAMLprim value mc_gcm_arm64_mode (__unit ()) {
  return Val_bool (mc_detected_cpu_features.aesni && mc_detected_cpu_features.pclmul);
}

/* The expanded AES and hash keys of a 16, 24 or 32 bytes key. */
CAMLprim value mc_gcm_arm64_key (value secret) {
  armv8_cipher_constants_t cc;
  armv8_cipher_mode_t mode;
  uint8_t key[32];
  armv8_operation_result_t r;
  value result;
  size_t len = caml_string_length (secret);

  switch (len) {
    case 16: mode = AES_GCM_128; break;
    case 24: mode = AES_GCM_192; break;
    case 32: mode = AES_GCM_256; break;
    default: caml_invalid_argument ("GCM: invalid key length");
  }
  memcpy (key, String_val (secret), len);
  memset (&cc, 0, sizeof (cc));
  r = armv8_aes_gcm_set_constants (mode, TAG, key, &cc);
  wipe (key, sizeof (key));
  if (r != SUCCESSFUL_OPERATION) {
    wipe (&cc, sizeof (cc));
    caml_failwith ("GCM: key setup");
  }
  result = caml_alloc_initialized_string (sizeof (cc), (const char *) &cc);
  wipe (&cc, sizeof (cc));
  return result;
}

/* Writes len bytes at dst + off, and the tag at dst + tag_off. */
CAMLprim value
mc_gcm_arm64_encrypt (value key, value nonce, value adata, value src, value off, value dst, value dst_off, value tag_off, value len) {
  armv8_cipher_constants_t cc;
  armv8_cipher_state_t cs;
  size_t n = Long_val (len), a = caml_string_length (adata);
  uint8_t tag[TAG + SLACK], *ad, *text;
  armv8_operation_result_t r;

  ad = copy_inputs (adata, _st_uint8_off (src, off), n, &text);
  set_state (key, nonce, &cc, &cs);
  /* lengths are in bits */
  r = armv8_enc_aes_gcm_from_state (&cs, ad, (uint64_t) a * 8, text, (uint64_t) n * 8, text, tag);
  if (r == SUCCESSFUL_OPERATION) {
    memcpy (_bp_uint8_off (dst, dst_off), text, n);
    memcpy (_bp_uint8_off (dst, tag_off), tag, TAG);
  }
  wipe (&cc, sizeof (cc));
  wipe (ad, a + SLACK + n + SLACK);
  free (ad);
  if (r != SUCCESSFUL_OPERATION) caml_failwith ("GCM: encryption");
  return Val_unit;
}

CAMLprim value
mc_gcm_arm64_encrypt_bc (value *v, int __unused (c)) {
  return mc_gcm_arm64_encrypt (v[0], v[1], v[2], v[3], v[4], v[5], v[6], v[7], v[8]);
}

/* Writes dst only if the tag is valid. */
CAMLprim value
mc_gcm_arm64_decrypt (value key, value nonce, value adata, value src, value off, value expected, value dst, value dst_off, value len) {
  armv8_cipher_constants_t cc;
  armv8_cipher_state_t cs;
  size_t n = Long_val (len), a = caml_string_length (adata);
  uint8_t tag[TAG + SLACK] = { 0 }, *ad, *text;
  armv8_operation_result_t r;

  memcpy (tag, String_val (expected), TAG);
  ad = copy_inputs (adata, _st_uint8_off (src, off), n, &text);
  set_state (key, nonce, &cc, &cs);
  r = armv8_dec_aes_gcm_from_state (&cs, ad, (uint64_t) a * 8, text, (uint64_t) n * 8, tag, text);
  if (r == SUCCESSFUL_OPERATION)
    memcpy (_bp_uint8_off (dst, dst_off), text, n);
  wipe (&cc, sizeof (cc));
  wipe (ad, a + SLACK + n + SLACK); /* the plaintext, authentic or not */
  free (ad);
  if (r != SUCCESSFUL_OPERATION && r != AUTHENTICATION_FAILURE) caml_failwith ("GCM: decryption");
  return Val_bool (r == SUCCESSFUL_OPERATION);
}

CAMLprim value
mc_gcm_arm64_decrypt_bc (value *v, int __unused (c)) {
  return mc_gcm_arm64_decrypt (v[0], v[1], v[2], v[3], v[4], v[5], v[6], v[7], v[8]);
}

#else

CAMLprim value mc_gcm_arm64_mode (__unit ()) {
  return Val_false;
}

CAMLprim value mc_gcm_arm64_key (value __unused (secret)) {
  caml_failwith ("GCM: not available");
}

CAMLprim value
mc_gcm_arm64_encrypt (value __unused (key), value __unused (nonce), value __unused (adata), value __unused (src), value __unused (off), value __unused (dst), value __unused (dst_off), value __unused (tag_off), value __unused (len)) {
  caml_failwith ("GCM: not available");
}

CAMLprim value mc_gcm_arm64_encrypt_bc (value *__unused (v), int __unused (c)) {
  caml_failwith ("GCM: not available");
}

CAMLprim value
mc_gcm_arm64_decrypt (value __unused (key), value __unused (nonce), value __unused (adata), value __unused (src), value __unused (off), value __unused (tag_off), value __unused (dst), value __unused (dst_off), value __unused (len)) {
  caml_failwith ("GCM: not available");
}

CAMLprim value mc_gcm_arm64_decrypt_bc (value *__unused (v), int __unused (c)) {
  caml_failwith ("GCM: not available");
}

#endif
