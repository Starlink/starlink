      SUBROUTINE ESP1_GROPN( APP, SAME, GRAPH, STATUS )
*+
*  Name:
*     ESP1_GROPN

*  Purpose:
*     Opens the device for a graph.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GROPN( APP, SAME, GRAPH, STATUS )

*  Description:
*     This routine opens the device given by the DEVICE parameter, and
*     clears the current picture if the CLEAR parameter is true. The graph
*     can also be put in a quadrant of the image display.
*
*     The results do not depend on the graph. So the program goes on
*     without one if the user gives a null value for the device, or if it
*     cannot be opened.
*
*     The device stays open until ESP1_GRCLS is called, so all of the graph
*     is on one page.

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
*     SAME = LOGICAL (Given)
*        Is the graph to be put on the image display?
*     GRAPH = LOGICAL (Returned)
*        Is the device open?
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
      INCLUDE 'PAR_ERR'          ! Parameter-system errors

*  Arguments Given:
      CHARACTER * ( * ) APP
      LOGICAL SAME

*  Arguments Returned:
      LOGICAL GRAPH

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      INTEGER IPIC0              ! Identifier of the current picture
      INTEGER IPICD              ! Existing DATA picture, not used
      INTEGER IPLOT              ! Existing Plot, not used
*.

      GRAPH = .FALSE.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      IF ( SAME ) THEN
         CALL ESP1_QUAD( APP, STATUS )
         GRAPH = STATUS .EQ. SAI__OK
      ELSE
         CALL KPG1_PLOTA( AST__NULL, 'NEW', ' ', IPIC0, IPICD, IPLOT,
     :                    STATUS )
         IF ( STATUS .EQ. SAI__OK ) THEN
            GRAPH = .TRUE.

*  There is no graph if the device is null or not suitable. The error is
*  annulled first, so that KPG1_PGCLS does not cancel the parameter.
         ELSE IF ( STATUS .EQ. PAR__NULL ) THEN
            CALL ERR_ANNUL( STATUS )
            CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )
         ELSE IF ( STATUS .NE. PAR__ABORT ) THEN
            CALL ERR_FLUSH( STATUS )
            CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )
         END IF
      END IF

      END
