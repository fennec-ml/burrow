#include <pthread.h>
#include <stdint.h>
#include <caml/mlvalues.h>

/* CRC-32C, eight bytes at once: tables[n] has what each byte does to the sum if n others come after it. */
static uint32_t tables[8][256];

static void make_tables(void)
{
  for (int byte = 0; byte < 256; byte++) {
    uint32_t sum = byte;
    for (int bit = 0; bit < 8; bit++) sum = sum >> 1 ^ (sum & 1 ? 0x82f63b78 : 0);
    tables[0][byte] = sum;
  }
  for (int n = 1; n < 8; n++)
    for (int byte = 0; byte < 256; byte++) tables[n][byte] = tables[n - 1][byte] >> 8 ^ tables[0][tables[n - 1][byte] & 255];
}

/* Of the first bytes, so many. */
value burrow_checksum(value text, value length)
{
  static pthread_once_t once = PTHREAD_ONCE_INIT;
  const unsigned char *at = (const unsigned char *)String_val(text), *end = at + Long_val(length);
  uint32_t sum = ~0u;
  pthread_once(&once, make_tables);
  for (; end - at >= 8; at += 8)
    sum = tables[7][at[0] ^ (sum & 255)] ^ tables[6][at[1] ^ (sum >> 8 & 255)] ^ tables[5][at[2] ^ (sum >> 16 & 255)] ^ tables[4][at[3] ^ sum >> 24]
          ^ tables[3][at[4]] ^ tables[2][at[5]] ^ tables[1][at[6]] ^ tables[0][at[7]];
  for (; at < end; at++) sum = sum >> 8 ^ tables[0][(sum ^ *at) & 255];
  return Val_long((int32_t)~sum);
}
