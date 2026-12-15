#include <stdlib.h>
#include <assert.h>

int main(void)
{
   char* p = aligned_alloc(8, 25);
   // non multiple of alignment passes on FreeBSD
   assert(p && ((size_t)p % 8U == 0U));
   free(p);
}

