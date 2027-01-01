#include <signal.h>
#include <sys/types.h>
#include <sys/time.h>
#include <sys/resource.h>
#include "f77.h"

F77_SUBROUTINE(limfil)( INTEGER(NBYTE) ){
/*
*+
*  Name:
*     LIMFIL

*  Purpose:
*     Limit the size of the files that agpdevices_test can write.

*  Description:
*     A write that would make a file larger than the limit fails, as one to
*     a full disk does. The signal that comes with it is ignored. The limit
*     also applies to commands that are run later.

*  Parameters:
*     NBYTE = INTEGER (Given)
*       The largest size in bytes. Zero removes the limit.

*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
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
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     27-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}

*-
*/

   GENPTR_INTEGER(NBYTE)

/* Local Variables: */
   struct rlimit limit;

/* Only the soft limit changes, so that it can be raised again. */
   signal( SIGXFSZ, SIG_IGN );
   getrlimit( RLIMIT_FSIZE, &limit );
   limit.rlim_cur = ( *NBYTE > 0 ) ? (rlim_t) *NBYTE : limit.rlim_max;
   setrlimit( RLIMIT_FSIZE, &limit );
}
