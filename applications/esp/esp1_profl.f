      SUBROUTINE ESP1_PROFL( TASK, SAME, PSIZE, ZEROP, NRES, RESULT,
     :                       VALIDP, STATUS )
*+
*  Name:
*     ESP1_PROFL

*  Purpose:
*     Displays the profile of a galaxy for ELLFOU and ELLPRO.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_PROFL( TASK, SAME, PSIZE, ZEROP, NRES, RESULT, VALIDP,
*                      STATUS )

*  Description:
*     This routine opens a device, draws a graph of the surface brightness
*     against the equivalent radius of the ellipses, and closes the
*     device. Nothing is drawn if the user does not want a graph.

*  Arguments:
*     TASK = CHARACTER * ( * ) (Given)
*        The name of the program, "ELLFOU" or "ELLPRO".
*     SAME = LOGICAL (Given)
*        Is the graph to be put on the image display?
*     PSIZE = REAL (Given)
*        The size of a pixel in arc seconds.
*     ZEROP = REAL (Given)
*        The zero point of the surface brightness.
*     NRES = INTEGER (Given)
*        The first dimension of RESULT.
*     RESULT( NRES, * ) = REAL (Given)
*        The profile. The third value of an ellipse is its ellipticity,
*        the fourth its semi-major axis in pixels, the sixth the count
*        above the background and the seventh the error of the count.
*     VALIDP = INTEGER (Given)
*        The number of ellipses.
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
      INCLUDE 'ELP_PAR'          ! ELLPRO constants
      INCLUDE 'PRM_PAR'          ! VAL constants

*  Arguments Given:
      CHARACTER * ( * ) TASK
      LOGICAL SAME
      REAL PSIZE
      REAL ZEROP
      INTEGER NRES
      REAL RESULT( NRES, * )
      INTEGER VALIDP

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER CIRCLE             ! PGPLOT's marker for a circle
      PARAMETER ( CIRCLE = 23 )

*  Local Variables:
      DOUBLE PRECISION X( ELP__RESUL ) ! Radius
      DOUBLE PRECISION Y( ELP__RESUL ) ! Surface brightness
      DOUBLE PRECISION YBAR( ELP__RESUL * 2 ) ! Ends of the error bars
      INTEGER I                  ! Loop count
      INTEGER IPLOT              ! Plot of the graph
      INTEGER J                  ! Index of an ellipse to draw
      INTEGER N                  ! Number of ellipses to draw
      LOGICAL GRAPH              ! Is there a graph?
      REAL COUNT                 ! Count above the background
      REAL FAINT                 ! Highest value of the brightness
      REAL BRIGHT                ! Lowest value of the brightness
      REAL HIGH                  ! Largest radius
      REAL SB                    ! Surface brightness
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL ESP1_GROPN( 'ESP_'//TASK, SAME, GRAPH, STATUS )
      IF ( .NOT. GRAPH ) RETURN

*  Find the range of the values. The brightness is only known if the count
*  is above the background.
      HIGH = 0.0
      BRIGHT = VAL__MAXR
      FAINT = VAL__MINR
      N = 0
      DO I = 1, VALIDP
         COUNT = RESULT( 6, I )
         HIGH = MAX( HIGH, PSIZE * SQRT( RESULT( 4, I ) *
     :               RESULT( 4, I ) * RESULT( 3, I ) ) )
         IF ( COUNT .GT. 0.0 ) THEN
            N = N + 1
            SB = ZEROP - 2.5 * LOG10( COUNT )
            BRIGHT = MIN( BRIGHT, SB )
            FAINT = MAX( FAINT, SB )
         END IF
      END DO
      IF ( N .EQ. 0 ) THEN
         BRIGHT = ZEROP
         FAINT = ZEROP
      END IF
      BRIGHT = BRIGHT - 0.2
      FAINT = FAINT + 0.2

*  Get the values to draw. An error bar that includes the background goes
*  down to the edge of the graph.
      J = 0
      DO I = 1, VALIDP
         COUNT = RESULT( 6, I )
         IF ( COUNT .GT. 0.0 ) THEN
            J = J + 1
            X( J ) = DBLE( PSIZE * SQRT( RESULT( 4, I ) *
     :               RESULT( 4, I ) * RESULT( 3, I ) ) )
            Y( J ) = DBLE( ZEROP - 2.5 * LOG10( COUNT ) )
            YBAR( J ) = DBLE( ZEROP -
     :                        2.5 * LOG10( COUNT + RESULT( 7, I ) ) )
            IF ( COUNT .GT. RESULT( 7, I ) ) THEN
               YBAR( N + J ) = DBLE( ZEROP -
     :                           2.5 * LOG10( COUNT - RESULT( 7, I ) ) )
            ELSE
               YBAR( N + J ) = DBLE( FAINT )
            END IF
         END IF
      END DO

*  Draw the graph.
      CALL ESP1_GRNEW( 'ESP_'//TASK, 0.0, 1.025 * HIGH, FAINT, BRIGHT,
     :                 TASK//' PROFILE', 'Radius * (arc seconds)',
     :                 'Surface Brightness Zp-2.5Log(I-Back)', IPLOT,
     :                 STATUS )
      CALL ESP1_GRDAT( 'ESP_'//TASK, IPLOT, N, X, Y, .TRUE., YBAR,
     :                 CIRCLE, STATUS )
      CALL ESP1_GRCLS( SAME, IPLOT, STATUS )

      END
