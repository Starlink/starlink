      SUBROUTINE GRA1_PLOT( ANGCON, ANGOFF, FTYPE, ZEROP, RADISP, WHATD,
     :                      POINTS, PSIZE, SIGMA, RESULT, RMAX, IPLOT,
     :                      STATUS )
*+
*  Name:
*     GRA1_PLOT

*  Purpose:
*     Draws one of the results of a profile against the radius.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL GRA1_PLOT( ANGCON, ANGOFF, FTYPE, ZEROP, RADISP, WHATD, POINTS,
*                     PSIZE, SIGMA, RESULT, RMAX, IPLOT, STATUS )

*  Description:
*     This routine draws a graph of a result of ELLFOU, ELLPRO or SECTOR on
*     the device that was opened with ESP1_GROPN.

*  Arguments:
*     ANGCON = LOGICAL (Given)
*        The convention for the sign of the position angle.
*     ANGOFF = REAL (Given)
*        The offset of the position angle in degrees.
*     FTYPE = CHARACTER * ( * ) (Given)
*        The program that made the profile: "ELF", "ELP" or "SEC".
*     ZEROP = REAL (Given)
*        The zero point of the surface brightness.
*     RADISP = CHARACTER * ( * ) (Given)
*        How the radius is shown: "R" as it is, "Q" is the quarter power,
*        "L" is the logarithm and "S" is the square.
*     WHATD = CHARACTER * ( * ) (Given)
*        The result to show.
*     POINTS = INTEGER (Given)
*        The number of radii in the profile.
*     PSIZE = REAL (Given)
*        The size of a pixel in arc seconds.
*     SIGMA = REAL (Given)
*        The standard deviation of the background.
*     RESULT( GRA__RESUL, 17 ) = REAL (Given)
*        The profile.
*     RMAX = REAL (Returned)
*        The highest radius in the graph in arc seconds.
*     IPLOT = INTEGER (Returned)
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
      INCLUDE 'GRA_PAR'          ! GRAPHS constants
      INCLUDE 'PRM_PAR'          ! VAL constants

*  Arguments Given:
      LOGICAL ANGCON
      REAL ANGOFF
      CHARACTER * ( * ) FTYPE
      REAL ZEROP
      CHARACTER * ( * ) RADISP
      CHARACTER * ( * ) WHATD
      INTEGER POINTS
      REAL PSIZE
      REAL SIGMA
      REAL RESULT( GRA__RESUL, 17 )

*  Arguments Returned:
      REAL RMAX
      INTEGER IPLOT

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER CIRCLE             ! PGPLOT's marker for a circle
      PARAMETER ( CIRCLE = 4 )
      INTEGER NWHAT              ! Number of results to choose from
      PARAMETER ( NWHAT = 15 )

*  Local Variables:
      CHARACTER * ( 3 ) CODE( NWHAT ) ! Values of WHATD
      CHARACTER * ( 31 ) LABEL( NWHAT ) ! Labels of the results
      CHARACTER * ( 256 ) MODE   ! RADISP with the length that is needed
      CHARACTER * ( 3 ) STAR     ! Sign of an equivalent radius
      CHARACTER * ( 40 ) LABELX  ! Label of the X axis
      CHARACTER * ( 256 ) WHAT   ! WHATD with the length that is needed
      DOUBLE PRECISION X( GRA__RESUL ) ! Values on the X axis
      DOUBLE PRECISION Y( GRA__RESUL ) ! Values on the Y axis
      DOUBLE PRECISION YBAR( GRA__RESUL * 2 ) ! Error bars, not used
      INTEGER COLUMN( NWHAT )    ! Columns of RESULT
      INTEGER FLAG               ! Can the values be shown?
      INTEGER I                  ! Loop count
      INTEGER J                  ! Index of the result
      INTEGER N                  ! Number of points in the graph
      INTEGER NS                 ! Length of STAR
      LOGICAL ELLIPS             ! Is it a profile of ellipses?
      REAL BRIGHT                ! Value of the result
      REAL HIGHP                 ! Highest value of the result
      REAL HIGHR                 ! Highest value of the radius
      REAL LOWP                  ! Lowest value of the result
      REAL LOWR                  ! Lowest value of the radius
      REAL RADIUS                ! Radius
      REAL TEMP                  ! Temporary storage

*  Local Data:
      DATA CODE / 'S', 'B', 'C', 'E', 'P', 'X', 'Y', 'FS1', 'FC1',
     :            'FS2', 'FC2', 'FS3', 'FC3', 'FS4', 'FC4' /
      DATA COLUMN / 3 * 5, 7, 6, 1, 2, 10, 11, 12, 13, 14, 15, 16, 17 /
      DATA LABEL / 'Surface Brightness Zp-2.5Log(I)', '(I-BACK)/Sigma',
     :             'Counts', 'Ellipticity', 'Position angle',
     :             'X co-ordinate', 'Y co-ordinate', 'Sine(theta)',
     :             'Cos(theta)', 'Sine(2xtheta)', 'Cos(2xtheta)',
     :             'Sine(3xtheta)', 'Cos(3xtheta)', 'Sine(4xtheta)',
     :             'Cos(4xtheta)' /
*.

      RMAX = 0.0
      IPLOT = AST__NULL

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      MODE = RADISP
      WHAT = WHATD
      J = 1
      DO WHILE ( CODE( J ) .NE. WHATD .AND. J .LT. NWHAT )
         J = J + 1
      END DO
      ELLIPS = FTYPE .EQ. 'ELF' .OR. FTYPE .EQ. 'ELP'

*  Get the values to show, and their range.
      LOWR = VAL__MAXR
      HIGHR = VAL__MINR
      LOWP = VAL__MAXR
      HIGHP = VAL__MINR
      N = 0
      DO I = 1, POINTS
         RADIUS = RESULT( I, 4 ) * PSIZE
         IF ( ELLIPS ) RADIUS = PSIZE * SQRT( RESULT( I, 4 ) *
     :                          RESULT( I, 4 ) * RESULT( I, 7 ) )
         RMAX = MAX( RMAX, RADIUS )
         BRIGHT = RESULT( I, COLUMN( J ) )
         IF ( WHATD .EQ. 'P' ) THEN
            IF ( .NOT. ANGCON ) BRIGHT = -BRIGHT
            BRIGHT = BRIGHT + ANGOFF
         END IF
         CALL GRA1_CONV( MODE, WHAT, SIGMA, ZEROP, FLAG, RADIUS, BRIGHT,
     :                   STATUS )
         IF ( FLAG .EQ. 0 ) THEN
            N = N + 1
            X( N ) = DBLE( RADIUS )
            Y( N ) = DBLE( BRIGHT )
            LOWR = MIN( LOWR, RADIUS )
            HIGHR = MAX( HIGHR, RADIUS )
            LOWP = MIN( LOWP, BRIGHT )
            HIGHP = MAX( HIGHP, BRIGHT )
         END IF
      END DO
      IF ( N .EQ. 0 ) THEN
         LOWR = 0.0
         HIGHR = 1.0
         LOWP = 0.0
         HIGHP = 1.0
      END IF

*  Leave some space around the points. The surface brightness is lower
*  where the galaxy is brighter.
      IF ( WHATD .EQ. 'S' ) THEN
         TEMP = HIGHP + 0.25
         HIGHP = LOWP - 0.25
         LOWP = TEMP
      ELSE
         HIGHP = HIGHP + 0.1 * ABS( HIGHP )
         LOWP = LOWP - 0.1 * ABS( LOWP )
      END IF
      TEMP = 0.025 * ( HIGHR - LOWR )
      LOWR = LOWR - TEMP
      HIGHR = HIGHR + TEMP

*  A star shows that the radius is that of a circle with the same area.
      STAR = ' '
      NS = 0
      IF ( ELLIPS ) THEN
         STAR = '(*)'
         NS = 3
      END IF
      LABELX = 'Radius'//STAR( : NS )//' (arc seconds)'
      IF ( RADISP .EQ. 'Q' ) THEN
         LABELX = 'Power Radius'//STAR( : NS )//' (**0.25)'
      ELSE IF ( RADISP .EQ. 'L' ) THEN
         LABELX = 'Logarithmic Radius'//STAR( : NS )
      ELSE IF ( RADISP .EQ. 'S' ) THEN
         LABELX = 'Radius'//STAR( : NS )//' Squared'
      END IF

*  Draw the graph.
      CALL ESP1_GRNEW( 'ESP_GRAPHS', LOWR, HIGHR, LOWP, HIGHP,
     :                 'GALAXY PROFILE', LABELX, LABEL( J ), IPLOT,
     :                 STATUS )
      CALL ESP1_GRDAT( 'ESP_GRAPHS', IPLOT, N, X, Y, .FALSE., YBAR,
     :                 CIRCLE, STATUS )

      END
