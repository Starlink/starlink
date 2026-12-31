      SUBROUTINE ESP1_INDEX( X, Y, DIM, XCO, YCO, INSIDE, STATUS )
*+
*  Name:
*     ESP1_INDEX

*  Purpose:
*     Finds the pixel at a position that was given with the cursor.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_INDEX( X, Y, DIM, XCO, YCO, INSIDE, STATUS )

*  Description:
*     This routine returns the indices of the pixel that contains a
*     position. A message is displayed if the position is not in the image.

*  Arguments:
*     X = REAL (Given)
*        The X position in GRID co-ordinates. The centre of the first pixel
*        is at 1.0.
*     Y = REAL (Given)
*        The Y position in GRID co-ordinates.
*     DIM( 2 ) = INTEGER (Given)
*        The dimensions of the image.
*     XCO = REAL (Returned)
*        The X index of the pixel.
*     YCO = REAL (Returned)
*        The Y index of the pixel.
*     INSIDE = LOGICAL (Returned)
*        Is the position in the image?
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

*  Arguments Given:
      REAL X
      REAL Y
      INTEGER DIM( 2 )

*  Arguments Returned:
      REAL XCO
      REAL YCO
      LOGICAL INSIDE

*  Status:
      INTEGER STATUS             ! Global status
*.

      INSIDE = .FALSE.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      INSIDE = X .GE. 0.5 .AND. X .LT. REAL( DIM( 1 ) ) + 0.5 .AND.
     :         Y .GE. 0.5 .AND. Y .LT. REAL( DIM( 2 ) ) + 0.5
      IF ( INSIDE ) THEN
         XCO = REAL( INT( X + 0.5 ) )
         YCO = REAL( INT( Y + 0.5 ) )
      ELSE
         CALL MSG_OUT( ' ', 'The position supplied, is not within '//
     :                 'the image.', STATUS )
      END IF

      END
