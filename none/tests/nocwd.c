#include <limits.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <unistd.h>
#include <sys/stat.h>
#include <sys/types.h>

int
main (int argc, char **argv)
{
  char self[PATH_MAX];
  int i;

  /* The exec'ed copy of ourselves, see below. */
  if (argc > 1)
    {
      for (i = 1; i < argc; i++)
        printf ("%s%s", argv[i], i + 1 < argc ? " " : "\n");
      return 0;
    }

  if (realpath (argv[0], self) == NULL)
    {
      perror ("Couldn't resolve argv[0]");
      exit (-1);
    }

  char template[] = "/tmp/wd_test_XXXXXX";
  char *tmpdir = mkdtemp(template);
  if (tmpdir == NULL)
    {
      perror ("Couldn't mkdtemp");
      exit (-1);
    }

  if (chdir (tmpdir) != 0)
    {
      perror ("Couldn't chdir into tmpdir");
      exit (-1);
    }

  /* Go deep. */
  int dirslen = PATH_MAX;
  while (dirslen > 0)
    {
      /* We don't do any error checking in case some OS fails. */
      mkdir ("subdir", S_IRWXU);
      chdir ("subdir");
      dirslen -= strlen ("subdir");
    }

  /* Make one component inaccessible. */
  chmod(tmpdir, 0);

  /* Remove the current dir (don't check error, might fail). */
  rmdir ("../subdir");

  /* Exec ourselves rather than eg. echo, whose platform may be one that
     Valgrind was not built for, as with --enable-only32bit on a 64-bit
     system. */
  execl (self, self, "Hello", "World", (char *) NULL);
  perror ("Couldn't execl");
  return -1;
}
