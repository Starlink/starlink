      SUBROUTINE PAM_KEEP( NKEPT, STATUS )
*+
*  Name:
*     PAM_KEEP

*  Purpose:
*     Keeps the error of a plot until the results have been written.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_KEEP( NKEPT, STATUS )

*  Description:
*     If a plot fails that is not needed for the results of a task, the
*     task can write them before it ends with the error. This routine
*     keeps the error, and the status is good on return. The task has to
*     call PAM_REP after it has written its results.
*
*     The first error ends the plots of the task. So an error that comes
*     after it is one of the same plot, for example when its file is
*     closed, and is annulled.
*
*     An abort is no error of the plot. The status does not change then,
*     and the task has to end at once.

*  Arguments:
*     NKEPT = INTEGER (Given and Returned)
*        The number of errors that are kept, 0 or 1. The task has to set
*        it to 0 before the first call.
*     STATUS = INTEGER (Given and Returned)
*        The global status. This routine runs if it is bad.

*  Notes:
*     -  The error is in an error context of its own. So the routines
*     that write the results can handle their errors as usual.
*     -  Only errors of plots may be given to this routine.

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
      INCLUDE 'PAR_ERR'          ! PAR error constants

*  Arguments Given and Returned:
      INTEGER NKEPT

*  Status:
      INTEGER STATUS             ! Global status

*.

      IF( STATUS .NE. SAI__OK .AND. STATUS .NE. PAR__ABORT ) THEN
         IF( NKEPT .EQ. 0 ) THEN
            CALL ERR_BEGIN( STATUS )
            NKEPT = 1
         ELSE
            CALL ERR_ANNUL( STATUS )
         END IF
      END IF

      END
