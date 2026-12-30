/*
 *+
 *  Name:
 *     cone_test.c

 *  Purpose:
 *     Test ONE C interface

 *  Language:
 *     Starlink ANSI C

 *  Type of Module:
 *     C program

 *  History:
 *     2008-05-29 (TIMJ):
 *        Initial version.
 *     2013-03-26 (TIMJ):
 *        Add one_snprintf

 *  Copyright:
 *     Copyright (C) 2008, 2013 Science and Technology Facilities Council.
 *     All Rights Reserved.

 *  Licence:
 *     This program is free software; you can redistribute it and/or
 *     modify it under the terms of the GNU General Public License as
 *     published by the Free Software Foundation; either version 3 of
 *     the License, or (at your option) any later version.
 *
 *     This program is distributed in the hope that it will be
 *     useful, but WITHOUT ANY WARRANTY; without even the implied
 *     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
 *     PURPOSE. See the GNU General Public License for more details.
 *
 *     You should have received a copy of the GNU General Public
 *     License along with this program; if not, write to the Free
 *     Software Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston,
 *     MA 02110-1301, USA

 *  Bugs:
 *     {note_any_bugs_here}

 *-
 */

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <sys/time.h>
#include <sys/resource.h>

#include "ems.h"
#include "f77.h"
#include "sae_par.h"
#include "one.h"
#include "one_err.h"

#define ONEBUFSIZ 15
#define FILE_A "one_test_a.tmp"
#define FILE_B "one_test_b.tmp"

F77_SUBROUTINE(one_wordexp_file)( CHARACTER(WORDS), INTEGER(CONTEXT),
                                  CHARACTER(EXPAN), INTEGER(STATUS)
                                  TRAIL(WORDS) TRAIL(EXPAN) );

/* Expand words with ONE_WORDEXP_FILE until there are no more results. The
   results are compared with a string that has a "," after each. */
static int
expands_to ( const char * words, const char * expected ) {

  DECLARE_CHARACTER(fwords, 80);
  DECLARE_CHARACTER(fexpan, 80);
  DECLARE_INTEGER(context);
  DECLARE_INTEGER(fstatus);
  char expan[81];
  char all[256] = "";
  int status = SAI__OK;

  context = 0;
  F77_EXPORT_CHARACTER( words, fwords, fwords_length );
  F77_EXPORT_INTEGER( status, fstatus );
  do {
    F77_CALL(one_wordexp_file)( CHARACTER_ARG(fwords), INTEGER_ARG(&context),
                                CHARACTER_ARG(fexpan), INTEGER_ARG(&fstatus)
                                TRAIL_ARG(fwords) TRAIL_ARG(fexpan) );
    F77_IMPORT_CHARACTER( fexpan, fexpan_length, expan );
    F77_IMPORT_INTEGER( fstatus, status );
    one_strlcat( all, expan, sizeof(all), &status );
    one_strlcat( all, ",", sizeof(all), &status );
  } while ( context != 0 && status == SAI__OK );

  if ( status != SAI__OK ) {
    printf( "Status bad on expansion of '%s'\n", words );
    emsAnnul( &status );
    return 0;
  }
  printf( "Expanded '%s' to '%s'\n", words, all );
  if ( strcmp( all, expected ) != 0 ) {
    printf( "It should be '%s'\n", expected );
    return 0;
  }
  return 1;
}

/* Test ONE_WORDEXP_FILE. Returns the number of failures. */
static int
test_wordexp_file ( void ) {

  const char * files[] = { FILE_A, FILE_B };
  struct rusage before;
  struct rusage after;
  int nbad = 0;
  size_t i;

  for (i = 0; i < 2; i++) {
    FILE * file = fopen( files[i], "w" );
    if ( !file || fclose( file ) != 0 ) {
      printf( "Can not make the file %s\n", files[i] );
      nbad++;
    }
  }

  /* No process may be started for names that a shell leaves as they are. The
     resources of the processes that this one has started and waited for say
     if there was one. */
  memset( &before, 0, sizeof(before) );
  memset( &after, 0, sizeof(after) );
  getrusage( RUSAGE_CHILDREN, &before );
  nbad += !expands_to( FILE_A, FILE_A "," );
  nbad += !expands_to( "./" FILE_B, "./" FILE_B "," );
  nbad += !expands_to( "one_test_no-such+file,1:2@3.tmp", "," );
  getrusage( RUSAGE_CHILDREN, &after );
  if ( memcmp( &before, &after, sizeof(before) ) != 0 ) {
    printf( "A process was started to expand a plain file name\n" );
    nbad++;
  }

  /* Names that need a shell */
  setenv( "ONE_TEST_NAME", "one_test_a", 1 );
  nbad += !expands_to( "$ONE_TEST_NAME.tmp", FILE_A "," );
  nbad += !expands_to( "one_test_[ab].tmp", FILE_A "," FILE_B "," );
  nbad += !expands_to( "one_test_no_*.tmp", "," );
  nbad += !expands_to( FILE_B " one_test_no.tmp '" FILE_A "'",
                       FILE_B "," FILE_A "," );

  for (i = 0; i < 2; i++) remove( files[i] );
  return nbad;
}

int
main ( void ) {

  size_t len;
  char src1[] = "0123456789";
  char src2[] = "01234567890123456789";
  char src3[] = "$STARLINK_DIR";
  char dest2[1024];
  char dest1[ONEBUFSIZ];
  int status = SAI__OK;
  int exstat = EXIT_SUCCESS;
  double dval = 0.0;

  dest1[0] = '\0';

  /* Test strlcpy */

  len = one_strlcpy( dest1, src1, ONEBUFSIZ, &status );
  printf("Copied %d characters to destination\n", (int)len);
  if (len != strlen(src1)) {
    printf("Wrong number of characters copied\n");
    exstat = EXIT_FAILURE;
  }
  if (status != SAI__OK) {
    printf("Status bad on first strlcpy\n");
    exstat = EXIT_FAILURE;
  }

  /* truncation */
  len = one_strlcpy( dest1, src2, ONEBUFSIZ, &status );
  if (status == ONE__TRUNC) {
    printf("Correctly truncated string to %d characters\n",(int)len);
    printf("--->%s<---\n", dest1);
    emsAnnul( &status );
  } else {
    printf("Did not set status to ONE__TRUNC. Copied %d characters\n",
           (int)len);
    exstat = EXIT_FAILURE;
  }

  /* Appending */
  len = one_strlcpy( dest1, src1, ONEBUFSIZ, &status );
  len = one_strlcat( dest1, "XX", ONEBUFSIZ, &status );
  if (len != strlen(dest1)) {
    printf("Did not append string correctly\n");
    exstat = EXIT_FAILURE;
  }
  if (status != SAI__OK) {
    printf("Status bad on first strncat\n");
    exstat = EXIT_FAILURE;
  }

  len = one_strlcat( dest1, src2, ONEBUFSIZ, &status );
  if (status == ONE__TRUNC) {
    printf("Correctly truncated string to %d characters\n", (int)len);
    printf("--->%s<---\n", dest1);
    emsAnnul( &status );
  } else {
    printf("Did not get truncation status. Copied %d characters\n",
           (int)len);
    exstat = EXIT_FAILURE;
  }

  /* Number parsing */
  dval = one_strtod( "0.0", &status );
  if (dval == 0.0) {
    printf("Correctly parsed the double value as %g\n", dval);
  } else {
    printf("Did not read the double value properly (got %g)\n", dval);
    emsAnnul( &status );
    exstat = EXIT_FAILURE;
  }

  dval = one_strtod( "-5.2D5", &status );
  if (dval == -520000) {
    printf("Correctly parsed the double value as %g\n", dval);
  } else {
    printf("Did not read the double value properly (got %g)\n", dval);
    emsAnnul( &status );
    exstat = EXIT_FAILURE;
  }

  dval = one_strtod( "hello", &status );
  if (status == SAI__OK) {
    printf("Extracted number %g by mistake\n", dval);
    exstat = EXIT_FAILURE;
  } else {
    printf("Correctly failed to parse text\n");
    emsAnnul( &status );
  }

  /* Test snprintf */
  len = one_snprintf( dest1, ONEBUFSIZ, "->%d", &status, 42 );
  if (status != SAI__OK) {
    printf("Status bad on one_snprintf when it should be good. Got %s\n", dest1 );
    exstat = EXIT_FAILURE;
  }
  if (len != 4) {
    printf("Got wrong return value from one_snprintf: %d\n", (int)len );
    exstat = EXIT_FAILURE;
  }

  /* truncation */
  len = one_snprintf( dest1, ONEBUFSIZ, "->%s", &status, src2 );
  if (status == ONE__TRUNC) {
    printf("Correctly truncated string and needed %d characters\n", (int)len );
    printf("--->%s<---\n", dest1);
    emsAnnul( &status );
  } else {
    printf("Did not set status to ONE__TRUNC in one_snprintf. Needed %d characters\n",
           (int)len);
    exstat = EXIT_FAILURE;
  }

  /* Test word expansion */
  one_wordexp_noglob( src3, dest2, sizeof(dest2), &status );
  if (status == SAI__OK) {
    printf("Expand '%s' to '%s'\n", src3, dest2);
    if (strcmp(src3, dest2) != 0 && dest2[0] != '$') {
      printf("Looks plausible\n");
    } else {
      printf("Expansion does not look ok\n");
      exstat = EXIT_FAILURE;
    }
  } else {
    exstat = EXIT_FAILURE;
  }

  if (test_wordexp_file() != 0) {
    printf("ONE_WORDEXP_FILE does not work as expected\n");
    exstat = EXIT_FAILURE;
  }

  return exstat;

}
