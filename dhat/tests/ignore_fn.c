#include <stdlib.h>

int* m[1000];
float* f[1000];

void dont_ignore_me()
{
   for (int i = 0; i < 1000; ++i)
   {
      m[i] = malloc(sizeof(**m));
   }
}

void ignore_me()
{
   for (int i = 0; i < 1000; ++i)
   {
      f[i] = calloc(1, sizeof(**f));
   }
}

int main()
{
   dont_ignore_me();
   ignore_me();
   for (int i = 0; i < 1000; ++i)
   {
      free(m[i]);
      free(f[i]);
   }
}
