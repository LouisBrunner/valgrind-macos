/*
 * This tests whether an ignored allocation also has realloc ignored.
 * Tests in both directions (realloc bigger and smaller).
 */

#include <stdlib.h>
#include <assert.h>

int* m1[1000];
int* m2[1000];

void ignore_malloc1()
{
   for (int i = 0; i < 1000; ++i)
   {
      m1[i] = malloc(sizeof(**m1));
   }
}

void also_implicitly_ignore_realloc_bigger()
{
   int* tmp;
   for (int i = 0; i < 1000; ++i)
   {
      tmp = realloc(m1[i], 1024*sizeof(**m1));
      assert(tmp);
      assert(tmp != m1[i]);
      m1[i] = tmp;
   }
}

void ignore_malloc2()
{
   for (int i = 0; i < 1000; ++i)
   {
      m2[i] = malloc(1024*sizeof(**m2));
   }
}

void also_implicitly_ignore_realloc_smaller()
{
   int* tmp;
   for (int i = 0; i < 1000; ++i)
   {
      tmp = realloc(m2[i], sizeof(**m1));
      assert(tmp);
      m2[i] = tmp;
   }
}


int main()
{
   ignore_malloc1();
   also_implicitly_ignore_realloc_bigger();
   ignore_malloc2();
   also_implicitly_ignore_realloc_smaller();
   for (int i = 0; i < 1000; ++i)
   {
      free(m1[i]);
      free(m2[i]);
   }
}
