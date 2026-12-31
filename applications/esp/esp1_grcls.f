      SUBROUTINE ESP1_GRCLS( SAME, IPLOT, STATUS )
*+
*  Name:
*     ESP1_GRCLS

*  Purpose:
*     Closes the device of a graph.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GRCLS( SAME, IPLOT, STATUS )

*  Description:
*     This routine closes the device that was opened with ESP1_GROPN, and
*     annuls the Plot. The current picture is the same as before.
*
*     It attempts to execute even if STATUS is set to an error on entry.

*  Arguments:
*     SAME = LOGICAL (Given)
*        Is the graph on the image display?
*     IPLOT = INTEGER (Given and Returned)
*        An AST pointer to the Plot of the graph.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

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
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
*     02110-1301, USA.

*  Authors:
*     TIMJ: Tim Jenness (Starlink)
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
      INCLUDE 'AST_PAR'          ! AST constants and functions

*  Arguments Given:
      LOGICAL SAME

*  Arguments Given and Returned:
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status
*.

      IF ( IPLOT .NE. AST__NULL ) CALL AST_ANNUL( IPLOT, STATUS )
      IPLOT = AST__NULL
      IF ( SAME ) THEN
         CALL KPG1_PGCLS( 'IMGDEV', .FALSE., STATUS )
      ELSE
         CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )
      END IF

      END
