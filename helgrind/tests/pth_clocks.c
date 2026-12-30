#define _GNU_SOURCE 1
#include <pthread.h>
#include <semaphore.h>
#include <time.h>
#include <stdbool.h>
#include <assert.h>

pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
pthread_rwlock_t rw = PTHREAD_RWLOCK_INITIALIZER;
pthread_cond_t cv = PTHREAD_COND_INITIALIZER;
sem_t waiting;

int x = 0;
int y = 0;
int data = 0;
_Bool ready = false;
clockid_t clockid = CLOCK_MONOTONIC;

struct timespec future()
{
   struct timespec ts;
   clock_gettime(clockid, &ts);
   ts.tv_sec += 10;
   return ts;
}

void* locker(void* arg)
{
   struct timespec when = future();
   int status = pthread_mutex_clocklock(&m, clockid, &when);
   assert(status == 0);
   ++x;
   pthread_mutex_unlock(&m);
   return NULL;
}

void* writer(void* arg)
{
    struct timespec when = future();
    int status = pthread_rwlock_clockwrlock(&rw, clockid, &when);
    assert(status == 0);
    y++;
    pthread_rwlock_unlock(&rw);
    return NULL;
}

void* reader(void* arg)
{
    struct timespec when = future();
    long y_copy;
    int status = pthread_rwlock_clockrdlock(&rw, clockid, &when);
    assert(status == 0);
    y_copy = y;
    pthread_rwlock_unlock(&rw);
    return (void*)y_copy;
}

void* waiter(void* arg)
{
   int status;
   long data_copy;
   status = pthread_mutex_lock(&m);
   assert(status == 0);
   status = sem_post(&waiting);
   assert(status == 0);
   struct timespec deadline = future();
   while (ready != true) {
      status = pthread_cond_clockwait(&cv, &m, clockid, &deadline);
      assert(status == 0);
   }
   data_copy = data;
   pthread_mutex_unlock(&m);
   return (void*)data_copy;
}

void* signaller(void* arg)
{
   int status;
   status = sem_wait(&waiting);
   assert(status == 0);
   status = pthread_mutex_lock(&m);
   assert(status == 0);
   data = 1;
   ready = true;
   status = pthread_cond_signal(&cv);
   assert(status == 0);
   pthread_mutex_unlock(&m);
   return NULL;
}

int main(int argc, char** argv)
{
   int status;
   pthread_t lockers[2];
   pthread_t writers;
   pthread_t readers[2];
   pthread_t waiters;
   pthread_t signallers;
   if (argc > 1)
      clockid = CLOCK_REALTIME;

   sem_init(&waiting, 0, 0);

   // clocked mutex
   status = pthread_create(&lockers[0], NULL, locker, NULL);
   assert(status == 0);
   status = pthread_create(&lockers[1], NULL, locker, NULL);
   assert(status == 0);
   
   status = pthread_join(lockers[0], NULL);
   assert(status == 0);
   status = pthread_join(lockers[1], NULL);
   assert(status == 0);

   // clocked rwlock
   status = pthread_create(&writers, NULL, writer, NULL);
   assert(status == 0);
   status = pthread_create(&readers[0], NULL, reader, NULL);
   assert(status == 0);
   status = pthread_create(&readers[1], NULL, reader, NULL);
   assert(status == 0);

   status = pthread_join(writers, NULL);
   assert(status == 0);
   status = pthread_join(readers[0], NULL);
   assert(status == 0);
   status = pthread_join(readers[1], NULL);
   assert(status == 0);

   // clocked cond
   status = pthread_create(&signallers, NULL, signaller, NULL);
   assert(status == 0);
   status = pthread_create(&waiters, NULL, waiter, NULL);
   assert(status == 0);

   status = pthread_join(signallers, NULL);
   assert(status == 0);
   status = pthread_join(waiters, NULL);
   assert(status == 0);
}

