      SUBROUTINE ESP1_SECTR( IPLOT, X, Y, RADIUS, POSANG, ANGWID,
     :                       STATUS )
*+
*  Name:
*     ESP1_SECTR

*  Purpose:
*     Draws a circle, or a sector of one.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_SECTR( IPLOT, X, Y, RADIUS, POSANG, ANGWID, STATUS )

*  Description:
*     This routine draws the outline of a sector of a circle as a curve in
*     the current Frame of a Plot. It draws the whole circle, without lines
*     to its centre, if the width of the sector is negative.

*  Arguments:
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot.
*     X = REAL (Given)
*        The X co-ordinate of the centre.
*     Y = REAL (Given)
*        The Y co-ordinate of the centre.
*     RADIUS = REAL (Given)
*        The radius.
*     POSANG = REAL (Given)
*        The direction of the middle of the sector, in radians, clockwise
*        from the Y axis.
*     ANGWID = REAL (Given)
*        The width of the sector in radians.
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
      REAL RADIUS
      REAL POSANG
      REAL ANGWID

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER NARC               ! Number of points on the arc
      PARAMETER ( NARC = 181 )
      DOUBLE PRECISION TWOPI     ! Angle of a whole circle
      PARAMETER ( TWOPI = 6.283185307179586D0 )

*  Local Variables:
      DOUBLE PRECISION ANGLE     ! Direction of a point on the arc
      DOUBLE PRECISION START     ! Direction of the first point
      DOUBLE PRECISION VERTEX( NARC + 2, 2 ) ! The points of the curve
      DOUBLE PRECISION WIDTH     ! Angle of the arc
      INTEGER I                  ! Loop count
      INTEGER N                  ! Number of points in VERTEX
      LOGICAL CIRCLE             ! Is the whole circle to be drawn?
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CIRCLE = ANGWID .LT. 0.0
      WIDTH = DBLE( ANGWID )
      IF ( CIRCLE ) WIDTH = TWOPI
      START = DBLE( POSANG ) - 0.5D0 * WIDTH

*  A sector starts at the centre of the circle.
      N = 0
      IF ( .NOT. CIRCLE ) THEN
         N = 1
         VERTEX( N, 1 ) = DBLE( X )
         VERTEX( N, 2 ) = DBLE( Y )
      END IF

      DO I = 1, NARC
         ANGLE = START + WIDTH * DBLE( I - 1 ) / DBLE( NARC - 1 )
         N = N + 1
         VERTEX( N, 1 ) = DBLE( X ) + DBLE( RADIUS ) * SIN( ANGLE )
         VERTEX( N, 2 ) = DBLE( Y ) + DBLE( RADIUS ) * COS( ANGLE )
      END DO

*  It ends there too.
      IF ( .NOT. CIRCLE ) THEN
         N = N + 1
         VERTEX( N, 1 ) = DBLE( X )
         VERTEX( N, 2 ) = DBLE( Y )
      END IF

      CALL AST_POLYCURVE( IPLOT, N, 2, NARC + 2, VERTEX, STATUS )

      END
