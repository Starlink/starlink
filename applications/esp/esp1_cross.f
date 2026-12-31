      SUBROUTINE ESP1_CROSS( IPLOT, X, Y, STATUS )
*+
*  Name:
*     ESP1_CROSS

*  Purpose:
*     Marks a position with a cross.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_CROSS( IPLOT, X, Y, STATUS )

*  Description:
*     This routine draws a marker in the shape of a plus sign.

*  Arguments:
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot.
*     X = REAL (Given)
*        The X co-ordinate in the current Frame of the Plot.
*     Y = REAL (Given)
*        The Y co-ordinate in the current Frame of the Plot.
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
      INTEGER IPLOT
      REAL X
      REAL Y

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER PLUS               ! PGPLOT's marker for a plus sign
      PARAMETER ( PLUS = 2 )

*  Local Variables:
      DOUBLE PRECISION POINT( 1, 2 ) ! The position
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      POINT( 1, 1 ) = DBLE( X )
      POINT( 1, 2 ) = DBLE( Y )
      CALL AST_MARK( IPLOT, 1, 2, 1, POINT, PLUS, STATUS )

      END
