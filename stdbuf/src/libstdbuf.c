/* libstdbuf -- shared constructor library for stdbuf LD_PRELOAD.
   Copyright (C) 2026  Arthur Miller

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program.  If not, see <https://www.gnu.org/licenses/>.  */

#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static void
apply_mode (FILE *stream, char const *stream_name, char const *envvar)
{
  char *buf = NULL;
  int setvbuf_mode;
  unsigned long int size = 0;

  char const *mode = getenv (envvar);
  if (!mode)
    return;

  if (*mode == '0')
    setvbuf_mode = _IONBF;
  else if (*mode == 'L')
    setvbuf_mode = _IOLBF;
  else
    {
      setvbuf_mode = _IOFBF;
      char *mode_end;
      errno = 0;
      size = strtoul (mode, &mode_end, 10);
      if (errno != 0 || size == 0 || *mode_end)
        {
          fprintf (stderr, "invalid buffering mode %s for %s\n",
                   mode, stream_name);
          return;
        }

      buf = (size <= SIZE_MAX / 2 ? malloc (size) : NULL);
      if (!buf)
        {
          fprintf (stderr, "failed to allocate a %lu byte stdio buffer\n",
                   size);
          return;
        }
    }

  if (setvbuf (stream, buf, setvbuf_mode, size) != 0)
    {
      fprintf (stderr, "could not set buffering of %s to mode %s\n",
               stream_name, mode);
      free (buf);
    }
}

static void __attribute__ ((constructor))
stdbuf_init (void)
{
  apply_mode (stderr, "stderr", "_STDBUF_E");
  apply_mode (stdin,  "stdin",  "_STDBUF_I");
  apply_mode (stdout, "stdout", "_STDBUF_O");
}
