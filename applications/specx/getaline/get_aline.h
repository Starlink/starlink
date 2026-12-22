#ifndef GET_ALINE_H
#define GET_ALINE_H

/* Read a line from standard input, with line editing and history when
   readline is available.  The Fortran-callable form takes the lengths
   of the line and prompt as trailing arguments.  Returns the length of
   the line read, or -1 if it was truncated. */
int get_aline_( char line[], const char prompt[], int *terminate,
                int llen, int plen );

#endif
