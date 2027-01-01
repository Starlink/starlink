#include <unistd.h>
#include "f77.h"

#define FNMLEN 255

F77_SUBROUTINE(agp1_epsrm)( CHARACTER(NEWEPS) TRAIL(NEWEPS) ){
/*
*+
*  Name:
*     AGP1_EPSRM

*  Purpose:
*     Remove the temporary file of an accumulating PostScript device.

*  Invocation:
*     CALL AGP1_EPSRM( NEWEPS )

*  Description:
*     This routine removes a temporary file whose plot could not be
*     written, or is not added to the old file because of another error.
*     It holds only a part of the plot, and would otherwise be taken for
*     the plot of the next command that uses the same device. Nothing
*     happens if there is no such file.

*  Parameters:
*     NEWEPS = CHARACTER * ( * ) (Given)
*       The name of the temporary file.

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
*     {enter_changes_here}
*-
*/
   GENPTR_CHARACTER(NEWEPS)

/* Local Variables; */
   char neweps[ FNMLEN + 1 ];

   cnfImpn( NEWEPS, NEWEPS_length, FNMLEN, neweps );
   unlink( neweps );
}
