// -*- Mode: C -*-

#include <inttypes.h>

void p384_ecdsa_sign (uint8_t out_r[48], uint8_t out_s[48], const uint8_t sk[48], const uint8_t k[48], const uint8_t h[48]);
void p384_public_key (uint8_t out_x[48], uint8_t out_y[48], const uint8_t sk[48]);
int p384_ecdh (uint8_t out_x[48], const uint8_t sk[48], const uint8_t px[48], const uint8_t py[48]);
