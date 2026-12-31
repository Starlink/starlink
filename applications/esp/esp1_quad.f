      SUBROUTINE ESP1_QUAD( APP, STATUS )
*+
*  Name:
*     ESP1_QUAD

*  Purpose:
*     Makes room for a graph on the image display.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_QUAD( APP, STATUS )

*  Description:
*     This routine opens the device given by the IMGDEV parameter without
*     clearing it. The user selects one of the quadrants of the last image
*     with the cursor. The quadrant is cleared, and becomes the current
*     picture in the database, with a box around it.
*
*     The device stays open, for the graph. It is closed if an error occurs
*     or if the user prefers to leave the program.

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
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
      INCLUDE 'PRM_PAR'          ! VAL constants

*  Arguments Given:
      CHARACTER * ( * ) APP

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( 80 ) LINES( 3 ) ! Instructions
      CHARACTER * ( 255 ) REFNAM ! Reference to the displayed NDF
      INTEGER IPIC0              ! Identifier of the current picture
      INTEGER IPIC               ! Identifier of the image's picture
      INTEGER IPICQ              ! Identifier of the new picture
      LOGICAL DONE               ! Has the user given up?
      LOGICAL THERE              ! Is there a reference to an NDF?
      REAL X, Y                  ! Position in the quadrant
      REAL X1, X2, Y1, Y2        ! Bounds of the image, then the quadrant
      REAL XM, YM                ! The middle of the image
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL KPG1_PGOPN( 'IMGDEV', 'UPDATE', IPIC0, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Use the world co-ordinates that the database has for the image.
      CALL ESP1_IMFND( IPIC, THERE, REFNAM, STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      CALL PGQWIN( X1, X2, Y1, Y2 )
      LINES( 1 ) = 'Select a point defining the quadrant of the '//
     :             'window in which to plot.'
      LINES( 2 ) = 'Keyboard "2" key:   Quit the program.'
      LINES( 3 ) = 'Keyboard "." key:   Select the quadrant.'
      X = VAL__BADR
      Y = VAL__BADR
      CALL ESP1_GTCUR( AST__NULL, AST__NULL, 3, LINES, '.', CHAR( 0 ),
     :                 '2', X, Y, DONE, STATUS )
      IF ( DONE ) CALL ESP1_QUIT( STATUS )

*  Create a picture for the quadrant.
      XM = 0.5 * ( X1 + X2 )
      IF ( X .LT. XM ) THEN
         X2 = XM
      ELSE
         X1 = XM
      END IF
      YM = 0.5 * ( Y1 + Y2 )
      IF ( Y .LT. YM ) THEN
         Y2 = YM
      ELSE
         Y1 = YM
      END IF
      CALL AGI_NUPIC( X1, X2, Y1, Y2, 'FRAME', APP, 0.0, 1.0, 0.0, 1.0,
     :                IPICQ, STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )

*  Clear it, and draw a box around it.
      CALL KPG1_PGCLR( STATUS )
      IF ( STATUS .EQ. SAI__OK ) THEN
         CALL PGBOX( 'BC', 0.0, 0, 'BC', 0.0, 0 )
      ELSE
         CALL KPG1_PGCLS( 'IMGDEV', .FALSE., STATUS )
      END IF

      END
