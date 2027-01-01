      SUBROUTINE ESP1_GRFIT( APP, IPLOT, WHATD, RADISP, RMAX, CONS,
     :                       GRAD, SIGMA, ZEROP, STATUS )
*+
*  Name:
*     ESP1_GRFIT

*  Purpose:
*     Draws the two fits to the brightness of a galaxy.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GRFIT( APP, IPLOT, WHATD, RADISP, RMAX, CONS, GRAD, SIGMA,
*                      ZEROP, STATUS )

*  Description:
*     This routine draws the exponential fit for a spiral galaxy as a
*     dashed curve, and the fit to the quarter power of the radius for an
*     elliptical galaxy as a full one. The STYLE parameter can change the
*     style of the curves by the names "Spiral" and "Elliptical".

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_GRAPHS".
*     IPLOT = INTEGER (Given)
*        An AST pointer to the Plot of the graph.
*     WHATD = CHARACTER * ( * ) (Given)
*        What the Y axis shows: "S" is the surface brightness, "B" is the
*        brightness relative to sigma, "C" is the count.
*     RADISP = CHARACTER * ( * ) (Given)
*        How the X axis shows the radius: "R" as it is, "Q" is the quarter
*        power, "L" is the logarithm and "S" is the square.
*     RMAX = REAL (Given)
*        The radius up to which the fits are drawn.
*     CONS( 2 ) = REAL (Given)
*        The constant terms of the fits to the logarithm of the count.
*     GRAD( 2 ) = REAL (Given)
*        The gradients of the fits.
*     SIGMA = REAL (Given)
*        The standard deviation of the background.
*     ZEROP = REAL (Given)
*        The zero point of the surface brightness.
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
      CHARACTER * ( * ) APP
      INTEGER IPLOT
      CHARACTER * ( * ) WHATD
      CHARACTER * ( * ) RADISP
      REAL RMAX
      REAL CONS( 2 )
      REAL GRAD( 2 )
      REAL SIGMA
      REAL ZEROP

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER NPOINT             ! Number of points on a curve
      PARAMETER ( NPOINT = 500 )

*  Local Variables:
      CHARACTER * ( 13 ) NAME( 2 ) ! Names of the curves in the style
      DOUBLE PRECISION POINT( NPOINT, 2 ) ! The points of a curve
      DOUBLE PRECISION R         ! Radius
      DOUBLE PRECISION X         ! Position on the X axis
      DOUBLE PRECISION Y         ! Logarithm of the count, then position
      INTEGER I                  ! Loop count
      INTEGER IPLOTC             ! Plot for a curve
      INTEGER J                  ! Index of the fit
      INTEGER STYLE( 2 )         ! Line styles of PGPLOT

*  Local Data:
      DATA NAME / '(SPI*RAL)', '(ELL*IPTICAL)' /
      DATA STYLE / 2, 1 /
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL AST_BEGIN( STATUS )
      DO J = 1, 2
         DO I = 1, NPOINT
            R = DBLE( RMAX ) * DBLE( I ) / DBLE( NPOINT )
            X = R
            IF ( RADISP .EQ. 'Q' ) X = R ** 0.25D0
            IF ( RADISP .EQ. 'L' ) X = LOG10( R )
            IF ( RADISP .EQ. 'S' ) X = R * R
            IF ( J .EQ. 1 ) THEN
               Y = DBLE( GRAD( J ) ) * R + DBLE( CONS( J ) )
            ELSE
               Y = DBLE( GRAD( J ) ) * R ** 0.25D0 + DBLE( CONS( J ) )
            END IF
            IF ( WHATD .EQ. 'S' ) THEN
               Y = DBLE( ZEROP ) - 2.5D0 * Y
            ELSE
               Y = 10.0D0 ** Y
               IF ( WHATD .EQ. 'B' ) Y = Y / DBLE( SIGMA )
            END IF
            POINT( I, 1 ) = X
            POINT( I, 2 ) = Y
         END DO
         CALL ESP1_GRCRV( APP, IPLOT, NAME( J ), STYLE( J ), IPLOTC,
     :                    STATUS )
         CALL AST_POLYCURVE( IPLOTC, NPOINT, 2, NPOINT, POINT, STATUS )
      END DO
      CALL AST_END( STATUS )

      END
