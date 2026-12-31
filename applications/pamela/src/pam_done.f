      SUBROUTINE PAM_DONE( STATUS )
*+
*  Name:
*     PAM_DONE

*  Purpose:
*     Ends the plots of a task.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_DONE( STATUS )

*  Description:
*     This routine closes the graphics device and the graphics database
*     if PAM_PLOT has opened them. The picture that was current before
*     the task is the current picture again. An error is reported if the
*     plot could not be written to its file.
*
*     It does nothing if there was no plot, so that a task can always
*     call it before it ends.

*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status. The routine is executed if it is not SAI__OK
*        on entry, and reports no error then.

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
      INCLUDE 'AST_PAR'          ! AST constants and function declarations

*  Global Variables:
      INCLUDE 'PAM_PLT'          ! The plot of the task
*        PLIPL = INTEGER (Read and Write)
*           AST pointer to the Plot
*        PLOPEN = LOGICAL (Read and Write)
*           The task has called PAM_PLOT

*  Status:
      INTEGER STATUS             ! Global status

*  External References:
      EXTERNAL PAM_BLOCK         ! Initialises the common block

*.

*  Do nothing if there was no plot.
      IF( PLOPEN ) THEN

*  Free the Plot, and close the device. KPG1_PGCLS does nothing if it
*  could not be opened.
         IF( PLIPL .NE. AST__NULL ) CALL AST_ANNUL( PLIPL, STATUS )
         CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )
         PLOPEN = .FALSE.
      END IF

      END
