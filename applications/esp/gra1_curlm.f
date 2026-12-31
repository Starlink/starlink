      SUBROUTINE GRA1_CURLM( IPLOT, X1, X2, STATUS )
*+
*  Name:
*     GRA1_CURLM

*  Purpose:
*     Gets two positions on the graph of GRAPHS with the cursor.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL GRA1_CURLM( IPLOT, X1, X2, STATUS )

*  Description:
*     The user can select each of the positions several times. The last one
*     is used when the user types a full stop, or presses the right button
*     of the mouse.

*  Arguments:
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot of the graph.
*     X1 = REAL (Returned)
*        The X value of the first position.
*     X2 = REAL (Returned)
*        The X value of the second position.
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

*  Arguments Returned:
      REAL X1
      REAL X2

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( 80 ) LINES( 2, 2 ) ! Instructions
      INTEGER I                  ! Index of the position
      INTEGER NLINE              ! Number of lines to display
      INTEGER USED               ! Number of times a position is selected
      LOGICAL DONE               ! Has the user finished?
      REAL X( 2 )                ! X values of the positions
      REAL Y                     ! Y value of a position
*.

      X1 = 0.0
      X2 = 0.0

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      LINES( 1, 1 ) = 'Select a point defining the lower limit for '//
     :                'radius using the space bar.'
      LINES( 1, 2 ) = 'Select a point defining the upper limit for '//
     :                'radius using the space bar.'
      X( 1 ) = VAL__BADR
      Y = VAL__BADR
      DO I = 1, 2
         LINES( 2, I ) = 'Type . or use button to exit.'
         IF ( I .EQ. 2 ) X( 2 ) = X( 1 )
         USED = 0
         NLINE = 2
         DONE = .FALSE.
         DO WHILE ( ( USED .EQ. 0 .OR. .NOT. DONE ) .AND.
     :              STATUS .EQ. SAI__OK )
            CALL ESP1_GTCUR( IPLOT, AST__NULL, NLINE, LINES( 1, I ),
     :                       'A 12', CHAR( 0 ), '.X', X( I ), Y, DONE,
     :                       STATUS )
            NLINE = 0
            IF ( .NOT. DONE ) THEN
               USED = USED + 1
            ELSE IF ( USED .EQ. 0 ) THEN
               CALL MSG_OUT( ' ', 'No points selected!!!', STATUS )
            END IF
         END DO
      END DO

      IF ( STATUS .EQ. SAI__OK ) THEN
         X1 = X( 1 )
         X2 = X( 2 )
      END IF

      END
