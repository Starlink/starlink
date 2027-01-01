      SUBROUTINE SEC1_CURLM( IPLOT, RADISP, LOR, HIR, STATUS )
*+
*  Name:
*     SEC1_CURLM

*  Purpose:
*     Gets the range of radii for the fits of SECTOR with the cursor.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL SEC1_CURLM( IPLOT, RADISP, LOR, HIR, STATUS )

*  Description:
*     The user selects two positions on the graph. This routine returns
*     their radii in ascending order. An error is reported if the user
*     prefers to leave the program.

*  Arguments:
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot of the graph.
*     RADISP = CHARACTER * ( * ) (Given)
*        How the radius is shown: "R", "Q", "L" or "S".
*     LOR = REAL (Returned)
*        The lowest radius in arc seconds.
*     HIR = REAL (Returned)
*        The highest radius in arc seconds.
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
      INTEGER IPLOT
      CHARACTER * ( * ) RADISP

*  Arguments Returned:
      REAL LOR
      REAL HIR

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( 80 ) LOWER( 3 ) ! Instructions for the lower limit
      CHARACTER * ( 80 ) UPPER( 3 ) ! Instructions for the upper limit
      CHARACTER * ( 256 ) MODE   ! RADISP with the length that is needed
      LOGICAL DONE               ! Has the user given up?
      REAL X1, X2                ! X values of the positions
      REAL Y                     ! Y value of a position

*  Local Data:
      DATA LOWER / 'Select a point defining the lower radius limit.',
     :             'Keyboard "2" key:   Quit the program.',
     :             'Keyboard "." key:   Select lower radius limit.' /
      DATA UPPER / 'Select a point defining the upper radius limit.',
     :             'Keyboard "2" key:   Quit the program.',
     :             'Keyboard "." key:   Select upper radius limit.' /
*.

      LOR = 0.0
      HIR = 0.0

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      X1 = VAL__BADR
      Y = VAL__BADR
      CALL ESP1_GTCUR( IPLOT, AST__NULL, 3, LOWER, '.', CHAR( 0 ), '2',
     :                 X1, Y, DONE, STATUS )
      IF ( DONE ) CALL ESP1_QUIT( STATUS )
      X2 = X1
      CALL ESP1_GTCUR( IPLOT, AST__NULL, 3, UPPER, '.', CHAR( 0 ), '2',
     :                 X2, Y, DONE, STATUS )
      IF ( DONE ) CALL ESP1_QUIT( STATUS )

      IF ( STATUS .EQ. SAI__OK ) THEN
         LOR = MIN( X1, X2 )
         HIR = MAX( X1, X2 )
         MODE = RADISP
         CALL SEC1_UNCON( MODE, LOR, HIR, STATUS )
      END IF

      END
