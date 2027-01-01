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
*     This routine ends the error context that PAM_KEEP has begun, and
*     returns the error that it has kept. It does nothing if there is
*     none.
*
*     If there was another error since, for example because the results
*     could not be written, the user sees both, that of the plot first.

*  Arguments:
*     NKEPT = INTEGER (Given and Returned)
*        The number of errors that are kept, 0 or 1. It is 0 on return.
*     STATUS = INTEGER (Given and Returned)
*        The global status. This routine runs if it is bad, and then
*        does not change it. Otherwise it is that of the kept error on
*        return.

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

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given and Returned:
      INTEGER NKEPT

*  Status:
      INTEGER STATUS             ! Global status

*.

      IF( NKEPT .GT. 0 ) THEN

*  ERR_END annuls the errors of the context that it ends, as the one
*  before it has an error. ERR_RLSE adds them to those of that one.
         IF( STATUS .EQ. SAI__OK ) THEN
            CALL ERR_END( STATUS )
         ELSE
            CALL ERR_RLSE
         END IF
         NKEPT = 0
      END IF

      END
