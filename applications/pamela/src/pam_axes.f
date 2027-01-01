      SUBROUTINE PAM_AXES( STATUS )
*+
*  Name:
*     PAM_AXES

*  Purpose:
*     Draws the axes of the plot that PAM_PLOT has started.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_AXES( STATUS )

*  Description:
*     This routine draws the axes with their labels and the title around
*     the current plot, in the style that parameter STYLE gave to
*     PAM_PLOT. It is usually called after the data have been drawn, so
*     that these do not hide the axes. A task that asks the user what
*     else to draw calls it before that.
*
*     The PGPLOT window and the attributes with which the caller draws
*     do not change.

*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Prior Requirements:
*     -  PAM_PLOT has been called.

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

*  Global Variables:
      INCLUDE 'PAM_PLT'          ! The plot of the task
*        PLIPL = INTEGER (Read)
*           AST pointer to the Plot
*        PLPICF = INTEGER (Read)
*           AGI identifier of the FRAME picture
*        PLSIZE = REAL (Read)
*           Character size for the axes

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      REAL MM( 4 )               ! Viewport in millimetres
      REAL WINDOW( 4 )           ! Window of the caller

*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Save the window and the attributes of the caller.
      CALL PGQWIN( WINDOW( 1 ), WINDOW( 2 ), WINDOW( 3 ), WINDOW( 4 ) )
      CALL PGSAVE

*  The Plot needs a window in millimetres from the bottom left corner of
*  the view surface.
      CALL PGQVP( 2, MM( 1 ), MM( 2 ), MM( 3 ), MM( 4 ) )
      CALL PGSWIN( MM( 1 ), MM( 2 ), MM( 3 ), MM( 4 ) )

*  Draw the axes, which may use all of the FRAME picture.
      CALL PGSCI( 1 )
      CALL PGSCH( PLSIZE )
      CALL KPG1_ASGRD( PLIPL, PLPICF, .TRUE., STATUS )

*  Restore the window and the attributes.
      CALL PGUNSA
      CALL PGSWIN( WINDOW( 1 ), WINDOW( 2 ), WINDOW( 3 ), WINDOW( 4 ) )

      END
