/*+
 * Name:
 *    NEW_DUMP, KEEP_DUMP

 * Purpose:
 *    Write a new dump file beside the old one, and let it take its place.

 * Language:
 *    ANSI C, called from Fortran

 * Invocation:
 *    CALL NEW_DUMP( FILE, NEWFIL, STATUS )
 *    CALL KEEP_DUMP( STATUS )

 * Description:
 *    NEW_DUMP makes an empty file in the directory of the dump file, and
 *    returns its name. It has the number of the process in its name, as
 *    other processes can write the same dump file at the same time.
 *    KEEP_DUMP renames it to the name of the dump file.
 *
 *    NEW_DUMP returns the name of the dump file itself, and KEEP_DUMP does
 *    nothing, if the new file cannot take its place: the dump file is not a
 *    regular file (e.g. /dev/null), has other names, may not be written, or
 *    has an owner or a group that a new file does not get, or the directory
 *    does not allow a new file. If there is no new file for another reason,
 *    e.g. a full disk, the dump file must stay as it is, and NEW_DUMP returns
 *    an error.

 * Arguments:
 *    FILE = CHARACTER * ( * ) (Given)
 *       The name of the dump file. It can be a symbolic link.
 *    NEWFIL = CHARACTER * ( * ) (Returned)
 *       The name of the file to write.
 *    STATUS = INTEGER (Returned by NEW_DUMP, Given and Returned by KEEP_DUMP)
 *       NEW_DUMP returns zero, or an error number if there is no file to write.
 *       Give KEEP_DUMP zero if the new file is complete. It is deleted
 *       otherwise. An error number is returned if it cannot be renamed.

*-
*/

#if HAVE_CONFIG_H
#  include <config.h>
#endif

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include "f77.h"

F77_SUBROUTINE(new_dump)( CHARACTER(file), CHARACTER(newfil),
                          INTEGER(status)
                          TRAIL(file) TRAIL(newfil) );
F77_SUBROUTINE(keep_dump)( INTEGER(status) );

/* The dump file, without symbolic links, and the new file. The latter is an
   empty string if the dump file itself is written. */
static char target[ PATH_MAX ];
static char new_name[ PATH_MAX + 32 ];

/* Make the new file. If there can be none return 0, and an error number
   unless the dump file itself is to be written. */
static int make_new( const char *name, size_t space, int *error )
{
   struct stat old;
   struct stat new;
   mode_t mode = 0666;
   int is_there;
   int fd;

   is_there = lstat( name, &old ) == 0;
   if( is_there )
     {
        if( !realpath( name, target ) || stat( target, &old ) != 0 ) return 0;
        if( !S_ISREG( old.st_mode ) || old.st_nlink != 1 ||
            access( target, W_OK ) != 0 ) return 0;
        mode = old.st_mode & 0777;
     }
   else
     {
        if( strlen( name ) >= sizeof( target ) ) return 0;
        strcpy( target, name );
     }

   sprintf( new_name, "%s.%ld", target, (long) getpid() );
   if( strlen( new_name ) > space )
     {
        *error = ENAMETOOLONG;
        return 0;
     }

   fd = open( new_name, O_WRONLY | O_CREAT | O_TRUNC, mode );
   if( fd < 0 )
     {
        if( errno != EACCES && errno != EPERM && errno != EROFS ) *error = errno;
        return 0;
     }
   if( is_there )
     {
        if( fstat( fd, &new ) != 0 ||
            new.st_uid != old.st_uid || new.st_gid != old.st_gid )
          {
             close( fd );
             (void) unlink( new_name );
             return 0;
          }
        (void) fchmod( fd, mode );
     }
   close( fd );
   return 1;
}

F77_SUBROUTINE(new_dump)( CHARACTER(file), CHARACTER(newfil),
                          INTEGER(status)
                          TRAIL(file) TRAIL(newfil) )
{
   GENPTR_CHARACTER(file)
   GENPTR_CHARACTER(newfil)
   GENPTR_INTEGER(status)
   char *name;
   int error = 0;

   name = cnfCreim( file, file_length );
   if( name && make_new( name, (size_t) newfil_length, &error ) )
     {
        cnfExprt( new_name, newfil, newfil_length );
     }
   else
     {
        new_name[ 0 ] = 0;
        cnfExprt( name ? name : "", newfil, newfil_length );
     }
   cnfFree( name );
   *status = error;
}

F77_SUBROUTINE(keep_dump)( INTEGER(status) )
{
   GENPTR_INTEGER(status)

   if( !new_name[ 0 ] ) return;
   if( *status == 0 && rename( new_name, target ) != 0 ) *status = errno;
   if( *status != 0 ) (void) unlink( new_name );
   new_name[ 0 ] = 0;
}
