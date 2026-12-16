#include <stdlib.h>
#include <assert.h>
#include "../../../config.h"

int main(void)
{
#if (DARWIN_VERS >= DARWIN_10_15)
   // non multiple of alignment fails on Darwin
   char* p = aligned_alloc(8, 25);
   assert(p == NULL);
#endif
}

