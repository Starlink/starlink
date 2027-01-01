#include <errno.h>
#include <fcntl.h>
#include <time.h>
#include <string.h>
#include <stdio.h>
#include <math.h>
#include <unistd.h>
#include <sys/stat.h>
#include "f77.h"
#include "ast.h"
#include "mers.h"
#include "ems.h"
#include "sae_par.h"

#define FNMLEN 255
#define PATHLEN 4096
#define MAXLINK 40
#define ATEND "%%BoundingBox: (atend)"
#define BBOX "%%BoundingBox: "
#define ORIENT "%%Orientation: "
#define DOCSTART "BEGINAGIFILE"
#define DOCEND "ENDAGIFILE"
#define CREATOR "%%Creator: "
#define PAGE "%%Page: "
#define TRAILER "%%Trailer"
#define ENDFILE "%%EOF"

/* What agp1ReadEPS can find in a file */
#define EPS_PICTURE 1    /* A picture */
#define EPS_BLANK 2      /* A picture in which nothing is drawn */
#define EPS_LIST 3       /* The header of a merged file */
#define EPS_DAMAGED 4    /* Not an EPS picture, or not all of one */

/* Structure holding a single EPS picture */
typedef struct EPS {
   char **data;       /* Array of pointers to strings holding the lines of text */
   int nline;         /* Number of lines */
   double bbox[4];    /* The four values in the bounding box */
   int orient;        /* Index of forst %%Orientation line */
} EPS;

/* Structure holding a list of EPS pictures */
typedef struct EPSList {
   const char *path;  /* Path to the EPS file */
   EPS **data;        /* Array of pointers to EPS structures holding the data */
   int ndata;         /* Number of EPS structures in list */
   double bbox[4];    /* The four values in the total bounding box */
} EPSList;

/* Prototypes for local functions */
static EPS *agp1FreeEPS( EPS *eps );
static EPSList *agp1FreeEPSList( EPSList *eps );
static char *agp1ReadLine( FILE *fd );
static int agp1IsHeader( const char *line );
static EPS *agp1ReadEPS( FILE *fd, int part, int *found, int *status );
static EPSList *agp1ReadFile( const char *file, int *status );
static void agp1WriteEPS( EPS *eps, FILE *fd, int enc, int *status );
static void agp1WriteEPSList( EPSList *eps, const char *file, int *status );
static int agp1FindFile( const char *file, char *path, struct stat *info );
static FILE *agp1NewFile( const char *path, char *newfile );
static void agp1KeepFile( char *file, size_t size );


F77_SUBROUTINE(agp1_merge)( CHARACTER(OLDEPS), CHARACTER(NEWEPS),
                            LOGICAL(CLEAR), INTEGER(STATUS) TRAIL(OLDEPS) TRAIL(NEWEPS) ){
/*
*+
*  Name:
*     AGP1_MERGE

*  Purpose:
*     Merge two EPS files.

*  Description:
*     This routine handles the merging of Postscript output produced by
*     AGI's "accumulating" Postscript devices. The contents of the Postscript
*     file with name "NEWEPS" are appended to the end of the Postscript
*     file with name "OLDEPS", and the "NEWEPS" file is then deleted. If
*     the "OLDEPS" file does not exist, is empty, or has no visible
*     pictures in it, the "NEWEPS" file takes its place. If the "NEWEPS"
*     file does not exist, or has no visible pictures in it, the "OLDEPS"
*     file is not changed. A device that is opened and closed with nothing
*     drawn does not leave a "NEWEPS" file.
*
*     An error is reported if the "NEWEPS" file is empty. The file is not
*     made before there is a plot to put in it, so the plot could not be
*     written.
*
*     If the merged file cannot be written, for instance because the disk
*     is full, an error is reported, the "OLDEPS" file is left as it was
*     and the "NEWEPS" file is kept. If either file has something in it but
*     is not a complete EPS file, an error is reported and the contents of
*     both files are left as they are.
*
*     A "NEWEPS" file that is kept is given a name that is not in use,
*     since the next plot for the same "OLDEPS" file is written to a
*     "NEWEPS" file with the same name. The error message includes the
*     name.
*
*     Some care is taken to ensure that old pictures that have zero size,
*     or are obscured by new opaque pictures, are not included in the
*     output EPS file.

*  Parameters:
*     OLDEPS = CHARACTER * ( * ) (Given)
*       The name of the old EPS file into which the new file is to be copied.
*     NEWEPS = CHARACTER * ( * ) (Given)
*       The name of the new EPS file containing the data to be copied.
*     CLEAR = LOGICAL (Given)
*       Was the picture described by the new EPS file cleared before the
*       plot was produced? In other words, does it have an opaque
*       background?
*     STATUS = INTEGER (Given & Returned)
*       Inherited status

*  Copyright:
*     Copyright (C) 2013 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful,but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*  Authors:
*     DSB: David Berry (STARLINK)
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     20-MAR-2013 (DSB):
*        Original version.
*     27-DEC-2026 (TIMJ):
*        Report an error, and keep both files, if the merged file cannot
*        be written.
*     27-DEC-2026 (TIMJ):
*        Allow the old file to be empty, and report an error if the new one
*        is, or if either is not a complete EPS file.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-
*/

   GENPTR_CHARACTER(OLDEPS)
   GENPTR_CHARACTER(NEWEPS)
   GENPTR_LOGICAL(CLEAR)
   GENPTR_INTEGER(STATUS)

/* Local Variables: */
   char oldeps[ FNMLEN + 1 ];
   char neweps[ FNMLEN + 16 ];
   EPSList *epsold, *epsnew;
   EPS *thiseps;
   int i, irej, j;
   int *old_ast_status;
   struct stat info;

/* Check the global status. */
   if( *STATUS != SAI__OK ) return;

/* Make AST use the global status, so that a failure to allocate memory
   sets it, and an earlier error in AST has no effect here. */
   old_ast_status = astWatch( STATUS );

/* Import the FORTRAN file names to C strings  */
   cnfImpn( OLDEPS, OLDEPS_length, FNMLEN,  oldeps );
   cnfImpn( NEWEPS, NEWEPS_length, FNMLEN,  neweps );

/* Attempt to read the new EPS file into memory. */
   epsnew = agp1ReadFile( neweps, STATUS );
   if( *STATUS != SAI__OK ) {
      msgSetc( "OLD", oldeps );
      errRep( "AGP1_MERGE_ERR3", "It has not been added to '^OLD'.", STATUS );
      agp1KeepFile( neweps, sizeof( neweps ) );
      msgSetc( "NEW", neweps );
      errRep( "AGP1_MERGE_ERR6", "It is now in '^NEW'.", STATUS );

/* There is nothing to add if it has no pictures. The plot has been lost if
   there is a file with nothing in it. */
   } else if( !epsnew || epsnew->ndata == 0 ) {
      if( !epsnew && stat( neweps, &info ) == 0 ) {
         *STATUS = SAI__ERROR;
         msgSetc( "NEW", neweps );
         errRep( "AGP1_MERGE_ERR8", "The new plot could not be written to "
                 "'^NEW'.", STATUS );
         msgSetc( "OLD", oldeps );
         errRep( "AGP1_MERGE_ERR3", "It has not been added to '^OLD'.",
                 STATUS );
      }
      remove( neweps );

/* Attempt to read the old EPS file into memory. */
   } else {
      epsold = agp1ReadFile( oldeps, STATUS );

/* If the old file has pictures, we append the contents of the new file to
   the end of the old file, then delete the new file. */
      if( epsold && epsold->ndata > 0 ) {

/* If the total bounding box of the new file is larger than or roughly equal
   to the total bounding box of the old file, and the new picture was cleared
   (i.e. has an opaque background), the new one replaces the old one. */
         if( F77_ISTRUE( *CLEAR ) ) {
            if( epsold->bbox[0] - epsnew->bbox[0] > -20.0 &&
                epsold->bbox[1] - epsnew->bbox[1] > -20 &&
                epsnew->bbox[2] - epsold->bbox[2] > -20.0 &&
                epsnew->bbox[3] - epsold->bbox[3] > -20.0 ) {
               epsold = agp1FreeEPSList( epsold );
               epsold = epsnew;
               epsnew = NULL;

/* If the bounding box of any of the individual EPS pictures in the old
   file are less than or roughly equal in size to the total bounding box
   of the new file, and the new picture was cleared (i.e. has an opaque
   background), then we can remove the obscured old EPS pictures from the
   list of pictures to be included in the merged file. */
            } else {

/* Check the bounding box of each EPS picture in the old file. */
               irej = -1;
               for( i = 0; i < epsold->ndata; i++ ) {
                  thiseps = (epsold->data)[ i ];

/* If it is obscured by the new EPS picture, free its resources, and
   replace it with a NULL pointer in the list. Note the index of the first
   EPS picture to be removed. */
                  if( thiseps->bbox[0] - epsnew->bbox[0] > -20.0 &&
                      thiseps->bbox[1] - epsnew->bbox[1] > -20 &&
                      epsnew->bbox[2] - thiseps->bbox[2] > -20.0 &&
                      epsnew->bbox[3] - thiseps->bbox[3] > -20.0 ) {
                     (epsold->data)[ i ] = agp1FreeEPS( thiseps );
                     if( irej < 0 ) irej = i;
                  }
               }

/* If any were removed, shuffle down the higher remaining EPS pictures
   to fill the gaps. We do not need to check the docs prior to the first
   one removed above. */
               if( irej >= 0 ) {
                  j = irej;
                  irej = 0;
                  for( i = j; i < epsold->ndata; i++ ) {
                     if( (epsold->data)[ i ] != NULL ) {
                        (epsold->data)[ j++ ] = (epsold->data)[ i ];
                     } else {
                        irej++;
                     }
                  }

/* Fill any unused space at the end of the list with NULLs. */
                  for( i = j; i < epsold->ndata; i++ ) {
                     (epsold->data)[ j ] = NULL;
                  }

/* Adjust the number of EPS pictures in the list. */
                  epsold->ndata -= irej;
               }
            }
         }

/* Otherwise, append all the EPS pictures in the new file to the end
   of the old file, and update its bounding box to encompass both files. */
         if( epsnew && epsnew->ndata > 0 ) {
            j = epsold->ndata;
            epsold->data = astGrow( epsold->data, j + epsnew->ndata,
                                    sizeof( *epsold->data ) );
            if( astOK ) {
               epsold->ndata += epsnew->ndata;
               for( i = 0; i < epsnew->ndata; i++ ) {
                  (epsold->data)[ j++ ] = (epsnew->data)[ i ];
                  (epsnew->data)[ i ] = NULL;
               }
               epsnew->ndata = 0;
            }

            if( epsnew->bbox[0] < epsold->bbox[0] ) epsold->bbox[0] = epsnew->bbox[0];
            if( epsnew->bbox[1] < epsold->bbox[1] ) epsold->bbox[1] = epsnew->bbox[1];
            if( epsnew->bbox[2] > epsold->bbox[2] ) epsold->bbox[2] = epsnew->bbox[2];
            if( epsnew->bbox[3] > epsold->bbox[3] ) epsold->bbox[3] = epsnew->bbox[3];
         }

/* Otherwise, just use the new file in its place. */
      } else {
         epsold = agp1FreeEPSList( epsold );
         epsold = epsnew;
         epsnew = NULL;
      }

/* Write out the total picture using the old file name. This does nothing
   if the old file could not be read or the pictures could not be added. */
      agp1WriteEPSList( epsold, oldeps, STATUS );

/* Delete the new file, unless it is the only copy of the new pictures. */
      if( *STATUS == SAI__OK ) {
         remove( neweps );
      } else {
         agp1KeepFile( neweps, sizeof( neweps ) );
         msgSetc( "NEW", neweps );
         errRep( "AGP1_MERGE_ERR2", "The new plot is in '^NEW'.", STATUS );
      }

/* Free the in-memory structures. */
      epsold = agp1FreeEPSList( epsold );
   }
   epsnew = agp1FreeEPSList( epsnew );

/* Make AST use the original status variable. */
   astWatch( old_ast_status );
}

static void agp1KeepFile( char *file, size_t size ){
/*
*  Name:
*     agp1KeepFile

*  Purpose:
*     Give a temporary file a name that no other plot will be written to.

*  Description:
*     This function puts a number after the first part of the file name, so
*     that "dir/AGIPS_e.ps" becomes "dir/AGIPS1_e.ps". The number is the
*     lowest one that gives a name that is not in use. It comes before the
*     underscore because "AGIPS_1_e.ps" would be the temporary file for
*     "1_e.ps". The name does not change if the file cannot be renamed.

*  Parameters:
*     file
*       The path to the file. Returned holding the new path.
*     size
*       The size of the "file" array.
*/

/* Local Variables; */
   char newfile[ FNMLEN + 16 ];
   const char *name;
   int done;
   int i;
   int nc;
   struct stat info;

/* Find the length of the directory and the first part of the name. */
   name = strrchr( file, '/' );
   name = name ? name + 1 : file;
   nc = ( name - file ) + strcspn( name, "_" );

/* Add the new name to the file, which fails if the name is in use, and
   take away the old one. */
   for( i = 1; i < 1000000; i++ ) {
      if( snprintf( newfile, sizeof( newfile ), "%.*s%d%s", nc, file, i,
                    file + nc ) >= (int) sizeof( newfile ) ) break;
      if( strlen( newfile ) >= size ) break;
      done = ( link( file, newfile ) == 0 );
      if( done ) {
         if( remove( file ) ) {
            remove( newfile );
            done = 0;
         }

/* A file cannot have two names in every file system, nor if the disk is
   full. Then rename it if the new name is free. Stop if there is any other
   problem with the name. */
      } else if( errno != EEXIST ) {
         if( lstat( newfile, &info ) == 0 ) continue;
         done = ( errno == ENOENT && rename( file, newfile ) == 0 );
      } else {
         continue;
      }

      if( done ) strcpy( file, newfile );
      break;
   }
}

static int agp1FindFile( const char *file, char *path, struct stat *info ){
/*
*  Name:
*     agp1FindFile

*  Purpose:
*     Find the file that a path leads to.

*  Description:
*     This function follows symbolic links from the supplied path to the
*     path of a file that is not a link. That file need not exist.

*  Parameters:
*     file
*       The path.
*     path
*       An array of PATHLEN characters. Returned holding the path of the
*       file at the end of the links.
*     info
*       Returned holding the properties of the file, if it exists.

*  Returned Value:
*     One if the file exists, zero if it does not, and -1 if that cannot be
*     found out, in which case "errno" says why.
*/

/* Local Variables; */
   char target[ PATHLEN ];
   char *name;
   int i;
   ssize_t nc;

   if( strlen( file ) >= PATHLEN ) {
      errno = ENAMETOOLONG;
      return -1;
   }
   strcpy( path, file );

   for( i = 0; i < MAXLINK; i++ ) {
      if( lstat( path, info ) ) return ( errno == ENOENT ) ? 0 : -1;
      if( !S_ISLNK( info->st_mode ) ) return 1;

/* Replace the whole path with the target of the link if that starts at the
   root directory. Otherwise, the target replaces the name of the link. */
      nc = readlink( path, target, sizeof( target ) );
      if( nc < 0 ) return -1;
      name = strrchr( path, '/' );
      name = ( name && target[ 0 ] != '/' ) ? name + 1 : path;
      if( ( name - path ) + nc >= PATHLEN ) {
         errno = ENAMETOOLONG;
         return -1;
      }
      memcpy( name, target, nc );
      name[ nc ] = 0;
   }

   errno = ELOOP;
   return -1;
}

static FILE *agp1NewFile( const char *path, char *newfile ){
/*
*  Name:
*     agp1NewFile

*  Purpose:
*     Create a file in the same directory as another one.

*  Description:
*     This function creates a file called "AGIPS<n>.tmp", where "<n>" is the
*     lowest number that gives a name that is not in use, and opens it for
*     writing. It is in the directory of the other file so that it can take
*     the place of that file when it is renamed.

*  Parameters:
*     path
*       The path to the other file.
*     newfile
*       An array of PATHLEN characters. Returned holding the path to the
*       new file.

*  Returned Value:
*     A pointer to the open file. NULL is returned if it cannot be created,
*     in which case "errno" says why.
*/

/* Local Variables; */
   FILE *result = NULL;
   const char *name;
   int fd = -1;
   int i;
   int nc;

/* Find the length of the directory. */
   name = strrchr( path, '/' );
   nc = name ? name + 1 - path : 0;

   for( i = 1; fd < 0 && i < 1000000; i++ ) {
      if( snprintf( newfile, PATHLEN, "%.*sAGIPS%d.tmp", nc, path,
                    i ) >= PATHLEN ) {
         errno = ENAMETOOLONG;
         break;
      }
      fd = open( newfile, O_WRONLY | O_CREAT | O_EXCL, 0666 );
      if( fd < 0 && errno != EEXIST ) break;
   }

   if( fd >= 0 ) {
      result = fdopen( fd, "w" );
      if( !result ) {
         close( fd );
         remove( newfile );
      }
   }
   return result;
}

static EPS *agp1FreeEPS( EPS *eps ){
/*
*  Name:
*     agp1FreeEPS

*  Purpose:
*     Free the resource sused by an EPS structure.

*  Parameters:
*     eps
*       Pointer to the structure to be freed.

*  Returned Value:
*     A NULL pointer is always returned.
*/
   int i;

   if( eps ) {
      if( eps->data ) {
         for( i = 0; i < eps->nline; i++ ) {
            (eps->data)[ i ] = astFree( (eps->data)[ i ] );
         }
      }
      eps->nline = 0;
   }

   return astFree( eps );
}

static EPSList *agp1FreeEPSList( EPSList *list ){
/*
*  Name:
*     agp1FreeEPSList

*  Purpose:
*     Free the resource used by an EPSList structure.

*  Parameters:
*     eps
*       Pointer to the structure to be freed.

*  Returned Value:
*     A NULL pointer is always returned.
*/
   int i;

   if( list ) {
      list->path = NULL;
      if( list->data ) {
         for( i = 0; i < list->ndata; i++ ) {
            (list->data)[ i ] = agp1FreeEPS( (list->data)[ i ] );
         }
      }
      list->ndata = 0;
   }

   return astFree( list );
}

static char *agp1ReadLine( FILE *fd ){
/*
*  Name:
*     agp1ReadLine

*  Purpose:
*     Read a line of any length from a file.

*  Description:
*     This function reads up to the next carriage return or line feed that
*     follows another character, or to the end of the file. So a line that
*     follows an empty line begins with a carriage return or line feed.

*  Parameters:
*     fd
*       FILE to read from.

*  Returned Value:
*     A pointer to a newly allocated string holding the line. It should be
*     freed using astFree when no longer needed. NULL is returned if there
*     are no more lines, or if an error occurs. Use astOK to tell which.
*/

/* Local Variables; */
   char *result = NULL;
   int c;
   int nc = 0;

   while( ( c = fgetc( fd ) ) != EOF ) {
      if( ( c == '\r' || c == '\n' ) && nc > 0 ) break;
      result = astGrow( result, nc + 2, 1 );
      if( !astOK ) return astFree( result );
      result[ nc++ ] = c;
      result[ nc ] = 0;
   }

/* An empty line at the end of the file is not returned. */
   if( c == EOF && nc == 1 && strspn( result, "\r\n" ) == 1 ) {
      result = astFree( result );
   }

   return result;
}

static int agp1IsHeader( const char *line ){
/*
*  Name:
*     agp1IsHeader

*  Purpose:
*     See if a string starts with the first line of an EPS file.

*  Parameters:
*     line
*       The string.

*  Returned Value:
*     Non-zero if the string starts with "%!PS-Adobe-n.n EPSF-n.n", where
*     each "n" is any character. Zero otherwise.
*/
   return strlen( line ) > 21 && !strncmp( line, "%!PS-Adobe-", 11 ) &&
          line[ 12 ] == '.' && !strncmp( line + 14, " EPSF-", 6 ) &&
          line[ 21 ] == '.';
}

static EPSList *agp1ReadFile( const char *name, int *status ){

/*
*  Name:
*     agp1ReadFile

*  Purpose:
*     Read the contents of an EPS file into memory.

*  Description:
*     This function attempts to read the supplied file into an EPSList
*     structure. If the file does not exist, or is empty, NULL is returned
*     without error. An error is reported if the file cannot be read, or
*     has something in it but is not a complete EPS file.

*  Parameters:
*     name
*       The name of the EPS file.
*     status
*       A pointer to the inherited status value.

*  Returned Value:
*     A pointer to a newly allocated EPSList structure containing the
*     contents of the EPS file. It should be freed using agp1FreeEPSList
*     when no longer needed. Pictures in which nothing is drawn are left
*     out, so the list may be empty. NULL is returned if an error occurs.

*/

/* Local Variables; */
   EPSList *result = NULL;
   EPS *eps = NULL;
   FILE *fd;
   char head[ 32 ];
   char *line;
   const char *text;
   int errnum;
   int found;
   size_t nhead;

/* Check inherited status */
   if( *status != SAI__OK ) return result;

/* Open the file. It is only an error if it exists but cannot be opened. */
   fd = fopen( name, "r" );
   errnum = ( fd || errno == ENOENT ) ? 0 : errno;
   if( fd ) {

/* Look at the start of the file first, since a file that is not an EPS
   file may be large and need not have lines. */
      nhead = fread( head, 1, sizeof( head ) - 1, fd );
      head[ nhead ] = 0;
      found = EPS_DAMAGED;

/* If it is right, allocate the returned structure, filling it with zeros. */
      if( agp1IsHeader( head ) ) result = astCalloc( 1, sizeof( *result ) );
      if( result ) {
         result->path = name;

/* Attempt to read the file as a single EPS picture. */
         rewind( fd );
         eps = agp1ReadEPS( fd, 0, &found, status );

/* If successfull, store the EPS in the returned list, copying the
   bounding box. */
         if( found == EPS_PICTURE ) {
            result->data = astMalloc( sizeof( *result->data ) );
            if( astOK ) {
               result->data[ 0 ] = eps;
               result->ndata = 1;
               memcpy( result->bbox, eps->bbox, 4*sizeof( double ) );
            } else {
               eps = agp1FreeEPS( eps );
            }

/* If the file does not contain a single EPS picture, expect a header to
   come first, and then we read a list of EPS pictures, which ends with a
   trailer. The file is not complete until that has been found. */
         } else if( found == EPS_LIST ) {
            rewind( fd );
            found = EPS_DAMAGED;
            while( ( line = agp1ReadLine( fd ) ) != NULL ) {
               text = line + strspn( line, "\r\n" );

/* If this is a "%%BoundingBox: ..." line parse it and store in the
   returned bbox. */
               if( !strncmp( text, BBOX, strlen(BBOX) ) ) {
                  sscanf( text + strlen(BBOX), "%lf %lf %lf %lf",
                          result->bbox, result->bbox + 1,
                          result->bbox + 2, result->bbox + 3 );

/* If this is a "BEGINAGIFILE" line, skip the subsequent comment and read
   an EPS picture. Stop if it could not be read. */
               } else if( !strncmp( text, DOCSTART, strlen(DOCSTART) ) ) {
                  (void) astFree( agp1ReadLine( fd ) );
                  eps = agp1ReadEPS( fd, 1, &found, status );
                  if( found == EPS_PICTURE ) {
                     result->data = astGrow( result->data, result->ndata + 1,
                                             sizeof( *result->data ) );
                     if( astOK ) {
                        result->data[ result->ndata++ ] = eps;
                     } else {
                        eps = agp1FreeEPS( eps );
                     }
                  } else if( found != EPS_BLANK ) {
                     (void) astFree( line );
                     break;
                  }
                  found = EPS_DAMAGED;

/* If this is the trailer, there are no more pictures. */
               } else if( !strncmp( text, TRAILER, strlen(TRAILER) ) ) {
                  found = EPS_LIST;
                  (void) astFree( line );
                  break;
               }
               (void) astFree( line );
            }
         }
      }

/* Close the file. */
      if( ferror( fd ) ) errnum = errno ? errno : EIO;
      fclose( fd );

/* Add to the message from AST if there was not enough memory. */
      if( !astOK ) {
         msgSetc( "FILE", name );
         errRep( "AGP1_MERGE_ERR7", "Cannot read '^FILE'.", status );

/* Report an error if the file is not an EPS file, or is not complete. */
      } else if( errnum == 0 && nhead > 0 && found == EPS_DAMAGED ) {
         *status = SAI__ERROR;
         msgSetc( "FILE", name );
         errRep( "AGP1_MERGE_ERR4", "'^FILE' is not a complete EPS file, "
                 "and has not been changed.", status );
      }
   }

/* Report an error if the file could not be read. */
   if( errnum != 0 && astOK ) {
      *status = SAI__ERROR;
      msgSetc( "FILE", name );
      errSyser( "REASON", errnum );
      errRep( "AGP1_MERGE_ERR5", "Cannot read '^FILE': ^REASON.", status );
   }

/* Return the result. */
   if( *status != SAI__OK ) result = agp1FreeEPSList( result );
   return result;
}

static void agp1WriteEPS( EPS *eps, FILE *fd, int enc, int *status ){
/*
*  Name:
*     agp1WriteEPS

*  Purpose:
*     Write an EPS structure out to a file handle.

*  Description:
*     This function writes the supplied EPS structure out to a file handle.

*  Parameters:
*     eps
*       The EPS structure to write out.
*     fd
*       File handle for output file.
*     inc
*       If non-zero, include headers and footers to enclose the EPS in a
*       higher level file.
*     status
*       A pointer to the inherited status value.

*/

/* Local Variables; */
   int iline;

/* Check inherited status */
   if( *status != SAI__OK ) return;

/* Header */
   if( enc ) {
      fprintf( fd, "%s\n", DOCSTART );
      fprintf( fd, "%%%%BeginFile: \n" );
   }

/* Data */
   for( iline = 0; iline < eps->nline; iline++ ) {
      fprintf( fd, "%s\n", (eps->data)[ iline ] );
   }

/* Footer */
   if( enc ) {
      fprintf( fd, "%%%%EndFile\n" );
      fprintf( fd, "%s\n", DOCEND );
   }
}



static EPS *agp1ReadEPS( FILE *fd, int part, int *found, int *status ){

/*
*  Name:
*     agp1ReadEPS

*  Purpose:
*     Read a single EPS picture into memory.

*  Description:
*     This function attempts to read an EPS picture starting at
*     the current position in the supplied file. If successfull
*     it returns a newly allocated EPS structure holding the
*     picture. Otherwise, it returns NULL.
*
*     A picture in a merged file is complete if the "ENDAGIFILE" line
*     that follows it is found. A file with a single picture need not
*     have any mark at its end, so one from an unknown program is taken
*     to be complete, unless it says that a bounding box comes at the end
*     and there is none. PGPLOT's own driver, and Cairo, which draws for
*     Giza, do end their files with an "%%EOF" line, so a file from one of
*     them is not complete without it. The exception is a file from
*     PGPLOT's own driver that ends before its first page. That driver
*     leaves this if it is opened and closed with nothing drawn.

*  Parameters:
*     fd
*       FILE to read from.
*     part
*       Non-zero if the picture is in a merged file. Zero if it should be
*       the only thing in the file.
*     found
*       Returned holding EPS_PICTURE if a picture is returned. Otherwise,
*       it is EPS_BLANK if there is a picture but nothing is drawn in it,
*       EPS_LIST if "part" is zero and the file is a merged file, and
*       EPS_DAMAGED if there is no EPS picture or it is not complete.
*     status
*       A pointer to the inherited status value.

*  Returned Value:
*     A pointer to a newly allocated EPS structure containing the
*     contents of the EPS file. It should be freed using agp1FreeEPS
*     when no longer needed. NULL is returned if there is no picture, or
*     if an error occurs.

*/

/* Local Variables; */
   EPS *result = NULL;
   char *line;
   const char *text;
   int atend = 0;
   int bbox = 0;
   int cairo = 0;
   int creator = 0;
   int ended = 0;
   int iline;
   int iat;
   int merged = 0;
   int page = 0;
   int pgplot = 0;

/* Initialise the returned values. */
   *found = EPS_DAMAGED;

/* Check inherited status */
   if( *status != SAI__OK ) return result;

/* Allocate the returned structure, filling it with zeros. */
   result = astCalloc( 1, sizeof( *result ) );
   if( result ) {

/* Read all lines from the PS file. */
      while( ( line = agp1ReadLine( fd ) ) != NULL ) {

/* Append the line to the "data" array in the returned structure. */
         result->data = astGrow( result->data, result->nline + 1,
                                 sizeof( *(result->data) ) );
         if( !astOK ) {
            line = astFree( line );
            break;
         }
         iat = (result->nline)++;
         (result->data)[ iat ] = line;

/* Skip the end of an empty line. */
         text = line + strspn( line, "\r\n" );

/* If this is the first line, check it looks right. If not, return NULL.
   Remove the end of an empty line, since this must be the first line of
   the file if it is written out. */
         if( iat == 0 ) {
            if( !agp1IsHeader( text ) ) return agp1FreeEPS( result );
            memmove( line, text, strlen( text ) + 1 );

/* If this line contains the DOCSTART string then we are not reading
   a single EPS picture. */
         } else if( strstr( line, DOCSTART ) ) {
            if( !part ) *found = EPS_LIST;
            return agp1FreeEPS( result );

/* If this line contains the DOCEND string then we have reached the
   end of the picture. Remove the line, plus the previous comment line. */
         } else if( strstr( line, DOCEND ) ) {
            (result->nline)--;
            result->data[ result->nline ] = astFree( result->data[ result->nline ] );
            if( strstr( result->data[ result->nline - 1 ], "%%EndFile" ) ) {
               (result->nline)--;
               result->data[ result->nline ] = astFree( result->data[ result->nline ] );
            }
            ended = 1;
            break;

/* If this is the first "%%BoundingBox: (atend)" line to be found, record
   its index. */
         } else if( !strncmp( text, ATEND, strlen(ATEND) ) ) {
            if( atend == 0 ) atend = iat;

/* If this is the first "%%Orientation:" line to be found, record its index. */
         } else if( !strncmp( text, ORIENT, strlen(ORIENT) ) ) {
            if( result->orient == 0 ) result->orient = iat;

/* If this is a real "%%BoundingBox: ..." line record its index. This
   will leave us at the end with the index of the last such line. */
         } else if( !strncmp( text, BBOX, strlen(BBOX) ) ) {
            bbox = iat;

/* If this is the first "%%Creator:" line to be found, see if it names one
   of the drivers used by AGI, or is in the header of a merged file. */
         } else if( !strncmp( text, CREATOR, strlen(CREATOR) ) ) {
            if( creator == 0 ) {
               creator = iat;
               pgplot = ( strstr( text, "PGPLOT" ) != NULL );
               cairo = ( strstr( text, "cairo" ) != NULL );
               merged = !strcmp( text, CREATOR "AGI" );
            }

/* Note if there is a page. */
         } else if( !strncmp( text, PAGE, strlen(PAGE) ) ) {
            page = 1;

/* Note if we have reached the end of a single picture. */
         } else if( !part && !strncmp( text, ENDFILE, strlen(ENDFILE) ) ) {
            ended = 1;
         }
      }

/* See if the picture is complete, or if nothing has been drawn in it. It
   is not complete if there was not enough memory for all of it. */
      if( !astOK ) {
         *found = EPS_DAMAGED;
      } else if( ended ) {
         *found = EPS_PICTURE;
      } else if( !part && pgplot && !page ) {
         *found = EPS_BLANK;
      } else if( !part && !pgplot && !cairo && !merged && ( !atend || bbox ) ) {
         *found = EPS_PICTURE;
      }

/* Parse the last bounding box line. */
      if( *found == EPS_PICTURE && bbox ) {
         text = (result->data)[ bbox ];
         text += strspn( text, "\r\n" ) + strlen(BBOX);
         if( sscanf( text, "%lf %lf %lf %lf",
                     result->bbox, result->bbox + 1,
                     result->bbox + 2, result->bbox + 3 ) == 4 ) {

/* We ignore any EPS file with a zero sized bounding box. */
            if( result->bbox[0] == result->bbox[2] ||
                result->bbox[1] == result->bbox[3] ) {
               *found = EPS_BLANK;

/* If we found both bounding box lines, replace the first one with the
   last one. */
            } else if( atend ){
               (void) astFree( (result->data)[ atend ] );
               (result->data)[ atend ] = (result->data)[ bbox ];

               for( iline = bbox + 1; iline < result->nline; iline++ ) {
                  (result->data)[ iline - 1 ] = (result->data)[ iline ];
               }
               (result->data)[ iline - 1 ] = NULL;
               result->nline--;
               if( result->orient > bbox ) result->orient--;
            }
         }
      }

/* Only return a picture that can be used. */
      if( *found != EPS_PICTURE ) result = agp1FreeEPS( result );
   }

/* Return the result. */
   return result;
}

static void agp1WriteEPSList( EPSList *list, const char *file, int *status ){
/*
*  Name:
*     agp1WriteEPSList

*  Purpose:
*     Write an EPSList structure out to a file

*  Description:
*     This function writes the supplied EPSList structure out to a file.
*     An error is reported if any of it cannot be written.
*
*     The contents are written to a new file, which then takes the place of
*     the one that is there. So the old contents stay until all of the new
*     ones have been written. The new file has the mode of the old one, and
*     if the path is a symbolic link the file that it leads to is replaced.

*  Parameters:
*     list
*       The EPSList structure to write out.
*     file
*       The path of the file.
*     status
*       A pointer to the inherited status value.

*/

/* Local Variables; */
   int i;
   time_t ticks;
   struct tm *timeptr;
   char *date;
   char newfile[ PATHLEN ];
   char path[ PATHLEN ];
   FILE *fd = NULL;
   int errnum;
   int exists;
   int ok;
   int replace = 1;
   struct stat info;

/* Check inherited status */
   if( *status != SAI__OK ) return;

/* A file that exists must be one that can be written, since its mode has no
   effect on whether it can be replaced. */
   exists = agp1FindFile( file, path, &info );
   ok = ( exists == 0 || ( exists == 1 && access( path, W_OK ) == 0 ) );

/* Open a new file for writing, and give it the mode of the old one.
   Something that is not a file, such as a device, has no contents to keep,
   and is not replaced. */
   if( ok ) {
      if( exists ) replace = S_ISREG( info.st_mode );
      fd = replace ? agp1NewFile( path, newfile ) : fopen( path, "w" );
      ok = ( fd != NULL );
   }
   errnum = errno;
   if( fd ) {
      if( exists && replace ) fchmod( fileno( fd ), info.st_mode & 07777 );

/* If it has only one picture, write it out as is. */
      if( list->ndata == 1 ) {
         agp1WriteEPS( list->data[ 0 ], fd, 0, status );

/* If it has more than one picture, write them out with appropriate
   headers and footers. */
      } else {

/* Write the header for the combined EPS file, including the bounding
   box. */
         EPS *first = (list->data)[0];
         const char *orient = (first->data)[ first->orient ];
         fprintf( fd, "%s\n", (first->data)[ 0 ] );
         fprintf( fd, "%s\n", orient + strspn( orient, "\r\n" ) );
         fprintf( fd, "%%%%Creator: AGI\n" );
         ticks = time( 0 );
         timeptr = localtime( &ticks );
         date = asctime( timeptr );
         fprintf( fd, "%%%%Creation date: %s", date );
         fprintf( fd, "%%%%Pages: 1\n" );
         fprintf( fd, "%%%%pictureFonts: (atend)\n" );
         fprintf( fd, "%%%%BoundingBox: %d %d %d %d\n", (int) list->bbox[0],
                  (int) list->bbox[1], (int) list->bbox[2], (int) list->bbox[3] );
         fprintf( fd, "%%%%EndComments\n" );

/* Write definitions of BEGINAGIFILE and ENDAGIFILE. These are taken from
   the ENCAPSULATED Postscript FILES picture V2.0 with the addition of
   the re-definition of defaultmatrix which the GKS postscript driver uses.
   (this may be a bug in GKS). */
         fprintf( fd, "/%s{\n", DOCSTART );
         fprintf( fd, "    /EPSFsave save def\n");
         fprintf( fd, "    0 setgray 0 setlinecap 1 setlinewidth 0 setlinejoin\n");
         fprintf( fd, "        10 setmiterlimit [] 0 setdash\n" );
         fprintf( fd, "    newpath\n" );
         fprintf( fd, "    /showpage {} def\n" );
         fprintf( fd, "    /defaultmatrix {currentmatrix} def\n" );
         fprintf( fd, "} bind def\n" );
         fprintf( fd, "/%s{\n", DOCEND );
         fprintf( fd, "    EPSFsave restore\n" );
         fprintf( fd, "} bind def\n" );

/* Append each of the EPS pictures in the list. */
         for( i = 0; i < list->ndata; i++ ) {
            agp1WriteEPS( list->data[ i ], fd, 1, status );
         }

/* Write the footer for the combined EPS file. */
         fprintf( fd, "showpage\n" );
         fprintf( fd, "%%%%Trailer\n");
      }

/* Check that everything has been written, including what is still in the
   buffer, and close the output file. Then put it in the place of the old
   one. */
      if( fflush( fd ) || ferror( fd ) ) {
         ok = 0;
         errnum = errno;
      }
      if( fclose( fd ) && ok ) {
         ok = 0;
         errnum = errno;
      }
      if( replace ) {
         if( ok && rename( newfile, path ) ) {
            ok = 0;
            errnum = errno;
         }
         if( !ok ) remove( newfile );
      }
   }

/* Report an error if the new contents are not in the file. */
   if( !ok ) {
      *status = SAI__ERROR;
      msgSetc( "FILE", file );
      errSyser( "REASON", errnum );
      errRep( "AGP1_MERGE_ERR1", "Cannot write the plot to '^FILE': ^REASON.",
              status );
   }
}

