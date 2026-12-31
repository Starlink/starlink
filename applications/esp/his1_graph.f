      SUBROUTINE HIS1_GRAPH( ADEV, BARRAY, HIGHB, LOW, MODE, SDEV,
     :                       SMOBAR, BARSIZ, HEIG, X1, Y1, NUMDAT,
     :                       BINWID, X, Y, STATUS )
*+
*  Name:
*     HIS1_GRAPH

*  Purpose:
*     Displays the histogram of an image.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL HIS1_GRAPH( ADEV, BARRAY, HIGHB, LOW, MODE, SDEV, SMOBAR,
*                      BARSIZ, HEIG, X1, Y1, NUMDAT, BINWID, X, Y, STATUS )

*  Description:
*     This routine draws the histogram as small dots on the device that was
*     opened with ESP1_GROPN. Bold dots show the smoothed histogram near
*     the mode, and lines show the chords, and their centres, that were
*     used to find the projected mode. The STYLE parameter can change the
*     style of the lines by the name "Chords".

*  Arguments:
*     ADEV = DOUBLE PRECISION (Given)
*        The absolute deviation of the pixels.
*     BARRAY( BARSIZ ) = DOUBLE PRECISION (Given)
*        The histogram.
*     HIGHB = DOUBLE PRECISION (Given)
*        The highest value in the histogram.
*     LOW = REAL (Given)
*        The pixel value of the first element of the histogram.
*     MODE( 4 ) = DOUBLE PRECISION (Given)
*        The values of the mode.
*     SDEV( 2 ) = DOUBLE PRECISION (Given)
*        The standard deviation, and that of the background.
*     SMOBAR( BARSIZ ) = DOUBLE PRECISION (Given)
*        The smoothed histogram.
*     BARSIZ = INTEGER (Given)
*        The number of elements in the histogram.
*     HEIG( HIS__CHORM ) = REAL (Given)
*        The heights of the chords.
*     X1( HIS__CHORM ) = REAL (Given)
*        The square roots of half the lengths of the chords.
*     Y1( HIS__CHORM ) = REAL (Given)
*        The centres of the chords.
*     NUMDAT = INTEGER (Given)
*        The number of chords.
*     BINWID = REAL (Given)
*        The width of an element of the histogram.
*     X( BARSIZ ) = DOUBLE PRECISION (Returned)
*        Work space.
*     Y( BARSIZ ) = DOUBLE PRECISION (Returned)
*        Work space.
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
      INCLUDE 'HIS_PAR'          ! HISTPEAK constants

*  Arguments Given:
      INTEGER BARSIZ
      DOUBLE PRECISION ADEV
      DOUBLE PRECISION BARRAY( BARSIZ )
      DOUBLE PRECISION HIGHB
      REAL LOW
      DOUBLE PRECISION MODE( 4 )
      DOUBLE PRECISION SDEV( 2 )
      DOUBLE PRECISION SMOBAR( BARSIZ )
      REAL HEIG( HIS__CHORM )
      REAL X1( HIS__CHORM )
      REAL Y1( HIS__CHORM )
      INTEGER NUMDAT
      REAL BINWID

*  Arguments Returned:
      DOUBLE PRECISION X( BARSIZ )
      DOUBLE PRECISION Y( BARSIZ )

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER BIG                ! PGPLOT's marker for the bold dots
      PARAMETER ( BIG = 20 )
      INTEGER SMALL              ! PGPLOT's marker for the small dots
      PARAMETER ( SMALL = 1 )

*  Local Variables:
      DOUBLE PRECISION CHORD( 2, 2 ) ! Ends of a line
      DOUBLE PRECISION HALF      ! Half the length of a chord
      DOUBLE PRECISION TICK      ! Half the length of a centre mark
      DOUBLE PRECISION YBAR( 1, 2 ) ! Error bars, not used
      INTEGER I                  ! Loop count
      INTEGER IPLOT              ! Plot of the graph
      INTEGER IPLOTC             ! Plot for the chords
      INTEGER J                  ! First element to show
      INTEGER K                  ! Last element to show
      INTEGER N                  ! Number of values
      REAL AV1                   ! Pixel value at the left of the graph
      REAL AV2                   ! Pixel value at the right
      REAL VALUE                 ! Mode
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  The middle of the graph is the average of the known modes, without the
*  projected one.
      VALUE = 0.0
      N = 0
      DO J = 1, 4
         IF ( J .NE. 3 .AND. ABS( MODE( J ) ) .GT. HIS__VSMAL ) THEN
            N = N + 1
            VALUE = VALUE + REAL( MODE( J ) )
         END IF
      END DO
      IF ( N .GT. 0 ) VALUE = VALUE / REAL( N )

*  Find the range of pixel values.
      IF ( SDEV( 2 ) .LT. HIS__VSMAL ) THEN
         AV1 = VALUE - 3.0 * REAL( ADEV )
         AV2 = VALUE + 3.0 * REAL( ADEV )
      ELSE
         AV1 = VALUE - 3.0 * REAL( SDEV( 2 ) + ADEV ) / 2.0
         AV2 = VALUE + 4.0 * REAL( SDEV( 2 ) + ADEV ) / 2.0
      END IF
      CALL ESP1_GRNEW( 'ESP_HISTPEAK', AV1, AV2, 0.0,
     :                 1.05 * REAL( HIGHB ),
     :                 'Histogram of pixel count value versus '//
     :                 'frequency.', 'Pixel count value',
     :                 'Number of pixels', IPLOT, STATUS )

*  Draw the histogram.
      J = MAX( 1, NINT( ( AV1 - LOW ) / BINWID ) + 1 )
      K = MIN( BARSIZ, NINT( ( AV2 - LOW ) / BINWID ) + 1 )
      N = 0
      DO I = J, K
         IF ( BARRAY( I ) .GT. 0.0D0 ) THEN
            N = N + 1
            X( N ) = DBLE( LOW ) + DBLE( I - 1 ) * DBLE( BINWID )
            Y( N ) = BARRAY( I )
         END IF
      END DO
      CALL ESP1_GRDAT( 'ESP_HISTPEAK', IPLOT, N, X, Y, .FALSE., YBAR,
     :                 SMALL, STATUS )

*  Draw the part of the smoothed histogram that is near the mode.
      VALUE = REAL( MODE( 1 ) )
      IF ( ABS( MODE( 2 ) ) .GT. HIS__VSMAL ) VALUE = REAL( MODE( 2 ) )
      J = MAX( 1, NINT( ( VALUE - REAL( ADEV ) - LOW ) / BINWID ) + 1 )
      K = MIN( BARSIZ,
     :         NINT( ( VALUE + REAL( ADEV ) - LOW ) / BINWID ) + 1 )
      N = 0
      DO I = J, K
         IF ( SMOBAR( I ) .GT. 0.0D0 ) THEN
            N = N + 1
            X( N ) = DBLE( LOW ) + DBLE( I - 1 ) * DBLE( BINWID )
            Y( N ) = SMOBAR( I )
         END IF
      END DO
      CALL ESP1_GRDAT( 'ESP_HISTPEAK', IPLOT, N, X, Y, .FALSE., YBAR,
     :                 BIG, STATUS )

*  Draw the chords, and mark their centres.
      CALL ESP1_GRCRV( 'ESP_HISTPEAK', IPLOT, '(CHO*RDS)', 1, IPLOTC,
     :                 STATUS )
      TICK = 0.01D0 * HIGHB
      DO I = 1, NUMDAT
         HALF = DBLE( X1( I ) ) * DBLE( X1( I ) )
         CHORD( 1, 1 ) = DBLE( Y1( I ) ) - HALF
         CHORD( 2, 1 ) = DBLE( Y1( I ) ) + HALF
         CHORD( 1, 2 ) = DBLE( HEIG( I ) )
         CHORD( 2, 2 ) = DBLE( HEIG( I ) )
         CALL AST_POLYCURVE( IPLOTC, 2, 2, 2, CHORD, STATUS )
         CHORD( 1, 1 ) = DBLE( Y1( I ) )
         CHORD( 2, 1 ) = DBLE( Y1( I ) )
         CHORD( 1, 2 ) = DBLE( HEIG( I ) ) - TICK
         CHORD( 2, 2 ) = DBLE( HEIG( I ) ) + TICK
         CALL AST_POLYCURVE( IPLOTC, 2, 2, 2, CHORD, STATUS )
      END DO
      IF ( IPLOTC .NE. AST__NULL ) CALL AST_ANNUL( IPLOTC, STATUS )
      IF ( IPLOT .NE. AST__NULL ) CALL AST_ANNUL( IPLOT, STATUS )

      END
