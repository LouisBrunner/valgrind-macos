/* 32-bit adds and unsigned compares of partially defined words (bug 523434).
   LLVM uses them to insert into and test bitfields that share a word with
   bits that were never written.  Memcheck must not complain if the undefined
   bits cannot change the result, and still must if they can. */

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

/* Loads an undefined value and clears all but the bits in mask, which leaves
   the cleared ones defined.  Then runs insns. */
#define TEST(title, mask, insns)                                               \
   do {                                                                        \
      printf("%s\n", title);                                                   \
      __asm__ __volatile__("ldr  x8, [%0]\n\t"                                 \
                           "and  x8, x8, #" mask "\n\t"                        \
                           insns                                               \
                           "1:\n\t"                                            \
                           : : "r"(junk) : "x8", "x9", "cc");                  \
   } while (0)

int main(void)
{
   long* junk = malloc(sizeof(long));
   assert(junk);

   /* Nothing carries out of the undefined low half. */
   TEST("No complain add", "0xffff",
        "add  w8, w8, #0x10, lsl #12\n\t"
        "tbnz w8, #16, 1f\n");
   /* The undefined bits can carry into bit 16. */
   TEST("Complain add", "0xffff",
        "add  w8, w8, #1\n\t"
        "tbnz w8, #16, 1f\n");

   TEST("No complain 64-bit b.hs", "0xffffffffffff",
        "mov  x9, #0x1000000000000\n\t"
        "cmp  x8, x9\n\t"
        "b.hs 1f\n");
   TEST("No complain 64-bit b.hi", "0xffffffffffff",
        "mov  x9, #0x1000000000000\n\t"
        "cmp  x8, x9\n\t"
        "b.hi 1f\n");
   TEST("Complain 64-bit b.hs", "0xffffffffffff",
        "cmp  x8, #0x100\n\t"
        "b.hs 1f\n");

   TEST("No complain 32-bit b.hs", "0xffff",
        "mov  w9, #0x30000\n\t"
        "cmp  w8, w9\n\t"
        "b.hs 1f\n");
   TEST("No complain 32-bit b.hi", "0xffff",
        "mov  w9, #0x30000\n\t"
        "cmp  w8, w9\n\t"
        "b.hi 1f\n");
   TEST("Complain 32-bit b.hs", "0xffff",
        "cmp  w8, #0x100\n\t"
        "b.hs 1f\n");

   free(junk);
   return 0;
}
