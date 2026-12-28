/* A failed rwlock attempt must not make Helgrind ignore later lock events. */
#include <assert.h>
#include <errno.h>
#include <pthread.h>

static pthread_rwlock_t a = PTHREAD_RWLOCK_INITIALIZER;
static pthread_rwlock_t b = PTHREAD_RWLOCK_INITIALIZER;
static int x;

static void increment(void)
{
   pthread_rwlock_wrlock(&b);
   x++;
   pthread_rwlock_unlock(&b);
}

static void *child(void *arg)
{
   int r = pthread_rwlock_trywrlock(&a);
   assert(r == EBUSY);
   r = pthread_rwlock_tryrdlock(&a);
   assert(r == EBUSY);
   increment();
   return NULL;
}

int main(void)
{
   pthread_t t;
   pthread_rwlock_wrlock(&a);
   pthread_create(&t, NULL, child, NULL);
   increment();
   pthread_join(t, NULL);
   pthread_rwlock_unlock(&a);
   return 0;
}
