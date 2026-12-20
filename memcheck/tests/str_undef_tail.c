/* Bug 529975.  The string function replacements must not look at the bytes
   after the one that decides the result: here those are undefined.  A
   compiler that vectorises the replacements makes them do that. */

#define _GNU_SOURCE /* for strnlen */
#include <stdlib.h>
#include <string.h>

#define SIZE 256

/* Returns a copy of str, at the given offset in an otherwise undefined block */
static char *undef_tail(const char *str, int offset)
{
   char *p = malloc(SIZE);
   p += offset;
   int i = 0;
   do {
      p[i] = str[i];
   } while (str[i++]);
   return p;
}

int main(void)
{
   volatile size_t res = 0;
   char dst[SIZE];
   int offset;

   /* All alignments with respect to a 16 byte vector */
   for (offset = 0; offset < 16; offset++) {
      char *a = undef_tail("hello", offset);
      char *b = undef_tail("hello", offset);
      char *c = undef_tail("help", offset);

      res += strnlen(a, 200);
      res += strncmp(a, b, 200);
      res += memcmp(a, c, 4) != 0;
      res += memchr(a, 'l', 200) != NULL;
      res += strncpy(dst, a, 200)[0];

      free(a - offset);
      free(b - offset);
      free(c - offset);
   }
   return 0;
}
