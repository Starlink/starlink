      SUBROUTINE PAM_REP( NKEPT, STATUS )
*+
*  Name:
*     PAM_REP

*  Purpose:
*     Returns the error that PAM_KEEP has kept.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_REP( NKEPT, STATUS )

*  Description:
*     This routine ends the error contexts that PAM_KEEP has begun, and
*     returns the first error that it has kept. It does nothing if there
*     is none.

*  Arguments:
*     NKEPT = INTEGER (Given and Returned)
*        The number of errors that are kept. It is 0 on return.
*     STATUS = INTEGER (Given and Returned)
*        The global status. This routine runs if it is bad.

*  Notes:
*     -  Later errors are annulled, also those since the last call of
*     PAM_KEEP. The first one has ended the plots of the task.

*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either Version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful, but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE.  See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51, Franklin Street, Fifth Floor, Boston, MA
*     02110-1301, USA.

*  Authors:
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     31-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Arguments Given and Returned:
      INTEGER NKEPT

*  Status:
      INTEGER STATUS             ! Global status

*.

      DO WHILE( NKEPT .GT. 0 )
         CALL ERR_END( STATUS )
         NKEPT = NKEPT - 1
      END DO

      END
