#ifndef GET_ALINE_H
#define GET_ALINE_H

/* Read a line from standard input, with line editing and history when
   readline is available.  The Fortran-callable form takes the lengths
   of the line and prompt as trailing arguments.  Returns the length of
   the line read, -1 at the end of the input, or -2 if the line was
   truncated. */
int get_aline_( char line[], const char prompt[], int *terminate,
                int llen, int plen );

/* Return 1 if get_aline has found the end of the standard input and no more
   can come, and 0 otherwise.  An end-of-file character on a terminal is not
   the end.  Also called from Fortran. */
int get_aline_ended_( void );

#endif
