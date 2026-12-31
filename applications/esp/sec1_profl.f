      SUBROUTINE SEC1_PROFL( SAME, CURSOR, SURF, RADISP, NVP, RLIM,
     :                       NUMBER, SUMMAT, PSIZE, BACK, SIGMA, ZEROP,
     :                       LOR, HIR, GRAD, CONS, COUNT, SLEN, STATUS )
*+
*  Name:
*     SEC1_PROFL

*  Purpose:
*     Displays the profile of a sector, and finds the scale lengths.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL SEC1_PROFL( SAME, CURSOR, SURF, RADISP, NVP, RLIM, NUMBER,
*                      SUMMAT, PSIZE, BACK, SIGMA, ZEROP, LOR, HIR, GRAD,
*                      CONS, COUNT, SLEN, STATUS )

*  Description:
*     This routine opens a device and draws a graph of the brightness
*     against the radius. The user then selects the range of radii in which
*     the galaxy is fitted, as a spiral and as an elliptical one, and the
*     fits are added to the graph. The device is closed at the end.
*
*     The fits are also done if there is no graph. There are no fits if
*     there are only two points.

*  Arguments:
*     SAME = LOGICAL (Given)
*        Is the graph to be put on the image display?
*     CURSOR = LOGICAL (Given)
*        Is the range of radii to be selected with the cursor? The FITLIM
*        parameter gives the range if this is false, or if the device does
*        not have a cursor. The fits use all radii if this is true and
*        there is no graph.
*     SURF = LOGICAL (Given)
*        Is the surface brightness to be shown? The brightness relative to
*        SIGMA is shown otherwise.
*     RADISP = CHARACTER * ( * ) (Given)
*        How the radius is shown: "R" as it is, "Q" is the quarter power,
*        "L" is the logarithm and "S" is the square.
*     NVP = INTEGER (Given)
*        The number of radii at which there are pixels.
*     RLIM = INTEGER (Given)
*        The number of elements of NUMBER and SUMMAT to use.
*     NUMBER( SEC__RESUL ) = REAL (Given)
*        The number of pixels at each radius. The first element is for the
*        centre and the radius increases by one pixel.
*     SUMMAT( SEC__RESUL ) = REAL (Given)
*        The sum of the counts of the pixels at each radius.
*     PSIZE = REAL (Given)
*        The size of a pixel in arc seconds.
*     BACK = REAL (Given)
*        The count of the background.
*     SIGMA = REAL (Given)
*        The standard deviation of the background.
*     ZEROP = REAL (Given)
*        The zero point of the surface brightness.
*     LOR = REAL (Returned)
*        The lowest radius of the fits in arc seconds.
*     HIR = REAL (Returned)
*        The highest radius of the fits in arc seconds.
*     GRAD( 2 ) = REAL (Returned)
*        The gradients of the fits.
*     CONS( 2 ) = REAL (Returned)
*        The constant terms of the fits.
*     COUNT( 2 ) = INTEGER (Returned)
*        The number of points in the fits.
*     SLEN( 2 ) = REAL (Returned)
*        The scale lengths.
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
      INCLUDE 'SEC_PAR'          ! SECTOR constants

*  Arguments Given:
      LOGICAL SAME
      LOGICAL CURSOR
      LOGICAL SURF
      CHARACTER * ( * ) RADISP
      INTEGER NVP
      INTEGER RLIM
      REAL NUMBER( SEC__RESUL )
      REAL SUMMAT( SEC__RESUL )
      REAL PSIZE
      REAL BACK
      REAL SIGMA
      REAL ZEROP

*  Arguments Returned:
      REAL LOR
      REAL HIR
      REAL GRAD( 2 )
      REAL CONS( 2 )
      INTEGER COUNT( 2 )
      REAL SLEN( 2 )

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER CIRCLE             ! PGPLOT's marker for a circle
      PARAMETER ( CIRCLE = 4 )

*  Local Variables:
      CHARACTER * ( 10 ) ANSWER  ! Answer of PGPLOT
      CHARACTER * ( 40 ) LABELX  ! Label of the X axis
      CHARACTER * ( 40 ) LABELY  ! Label of the Y axis
      CHARACTER * ( 256 ) MODE   ! RADISP with the length that is needed
      CHARACTER WHATD            ! What the Y axis shows
      DOUBLE PRECISION X( SEC__RESUL ) ! Values on the X axis
      DOUBLE PRECISION Y( SEC__RESUL ) ! Values on the Y axis
      DOUBLE PRECISION YBAR( SEC__RESUL * 2 ) ! Error bars, not used
      INTEGER FLAG               ! Can the values be shown?
      INTEGER I                  ! Loop count
      INTEGER IPLOT              ! Plot of the graph
      INTEGER N                  ! Number of points in the graph
      INTEGER NC                 ! Length of ANSWER
      LOGICAL GRAPH              ! Is there a graph?
      LOGICAL MORE               ! Is another range needed?
      LOGICAL USECUR             ! Is the cursor used for the range?
      REAL BRIGHT                ! Brightness
      REAL HIGHP                 ! Highest value of the brightness
      REAL HIGHR                 ! Highest value of the radius
      REAL LOWP                  ! Lowest value of the brightness
      REAL LOWR                  ! Lowest value of the radius
      REAL MARGIN                ! Space around the points
      REAL RADIUS                ! Radius
      REAL TEMP                  ! Temporary storage
*.

      LOR = 0.0
      HIR = 0.0
      DO I = 1, 2
         GRAD( I ) = 0.0
         CONS( I ) = 0.0
         COUNT( I ) = 0
         SLEN( I ) = 0.0
      END DO

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      IPLOT = AST__NULL
      CALL ESP1_GROPN( 'ESP_SECTOR', SAME, GRAPH, STATUS )
      USECUR = .FALSE.

      IF ( GRAPH ) THEN

*  Get the values to show, and their range.
         MODE = RADISP
         LOWR = VAL__MAXR
         HIGHR = VAL__MINR
         LOWP = VAL__MAXR
         HIGHP = VAL__MINR
         N = 0
         DO I = 1, RLIM
            IF ( NUMBER( I ) .GT. 0.0 ) THEN
               RADIUS = REAL( I - 1 ) * PSIZE
               BRIGHT = SUMMAT( I ) / NUMBER( I )
               CALL SEC1_CONV( MODE, SURF, BACK, SIGMA, ZEROP, FLAG,
     :                         RADIUS, BRIGHT, STATUS )
               IF ( FLAG .EQ. 0 ) THEN
                  N = N + 1
                  X( N ) = DBLE( RADIUS )
                  Y( N ) = DBLE( BRIGHT )
                  LOWR = MIN( LOWR, RADIUS )
                  HIGHR = MAX( HIGHR, RADIUS )
                  LOWP = MIN( LOWP, BRIGHT )
                  HIGHP = MAX( HIGHP, BRIGHT )
               END IF
            END IF
         END DO
         IF ( N .EQ. 0 ) THEN
            LOWR = 0.0
            HIGHR = 1.0
            LOWP = 0.0
            HIGHP = 1.0
         END IF
         MARGIN = 0.025 * ( HIGHR - LOWR )
         LOWR = LOWR - MARGIN
         HIGHR = HIGHR + MARGIN
         MARGIN = 0.025 * ( HIGHP - LOWP )
         LOWP = LOWP - MARGIN
         HIGHP = HIGHP + MARGIN

*  The surface brightness is lower where the galaxy is brighter.
         IF ( SURF ) THEN
            WHATD = 'S'
            LABELY = 'Surface Brightness Zp-2.5Log(I-Back)'
            TEMP = LOWP
            LOWP = HIGHP
            HIGHP = TEMP
         ELSE
            WHATD = 'B'
            LABELY = '(I-Back)/Sigma'
         END IF
         LABELX = 'Radius (arc seconds)'
         IF ( RADISP .EQ. 'Q' ) LABELX = 'Power Radius (R**0.25)'
         IF ( RADISP .EQ. 'L' ) LABELX = 'Logarithmic Radius'
         IF ( RADISP .EQ. 'S' ) LABELX = 'Radius Squared'

*  Draw the graph.
         CALL ESP1_GRNEW( 'ESP_SECTOR', LOWR, HIGHR, LOWP, HIGHP,
     :                    'GALAXY PROFILE', LABELX, LABELY, IPLOT,
     :                    STATUS )
         CALL ESP1_GRDAT( 'ESP_SECTOR', IPLOT, N, X, Y, .FALSE., YBAR,
     :                    CIRCLE, STATUS )
         IF ( CURSOR ) THEN
            CALL PGQINF( 'CURSOR', ANSWER, NC )
            USECUR = ANSWER( 1 : 1 ) .EQ. 'Y'
         END IF
      END IF

      IF ( NVP .GT. 2 .AND. STATUS .EQ. SAI__OK ) THEN

*  Use all radii if the user cannot see the graph to select a range.
         IF ( CURSOR .AND. .NOT. GRAPH ) THEN
            LOR = 0.0
            HIR = ( REAL( RLIM ) - 1.0 ) * PSIZE
         ELSE

*  Get a range that is wide enough.
            MORE = .TRUE.
            DO WHILE ( MORE .AND. STATUS .EQ. SAI__OK )
               IF ( USECUR ) THEN
                  CALL SEC1_CURLM( IPLOT, RADISP, LOR, HIR, STATUS )
               ELSE
                  CALL ESP1_FTLIM( LOR, HIR, STATUS )
               END IF
               MORE = ( HIR - LOR ) / PSIZE .LT. 2.0
               IF ( MORE .AND. STATUS .EQ. SAI__OK ) THEN
                  CALL MSG_BLANK( STATUS )
                  CALL MSG_OUT( ' ', 'The radius range supplied, is '//
     :                          'too narrow to be used.', STATUS )
                  IF ( .NOT. USECUR ) CALL PAR_CANCL( 'FITLIM', STATUS )
               END IF
            END DO
         END IF

*  Fit the brightness against the radius.
         CALL SEC1_LINRE( LOR, HIR, NUMBER, SUMMAT, PSIZE, BACK, RLIM,
     :                    GRAD, CONS, COUNT, SLEN, STATUS )

*  Draw the fits up to the edge of the graph.
         IF ( GRAPH ) THEN
            CALL ESP1_GRFIT( 'ESP_SECTOR', IPLOT, WHATD, RADISP,
     :                       1.25 * REAL( RLIM ) * PSIZE, CONS, GRAD,
     :                       SIGMA, ZEROP, STATUS )
         END IF
      END IF

      IF ( GRAPH ) CALL ESP1_GRCLS( SAME, IPLOT, STATUS )

      END
