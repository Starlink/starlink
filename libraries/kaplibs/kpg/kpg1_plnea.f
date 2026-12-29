      SUBROUTINE KPG1_PLNEA( R, G, B, COLIND, EXACT, STATUS )
*+
*  Name:
*     KPG1_PLNEA

*  Purpose:
*     Finds the pen of the palette whose colour is nearest to another.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL KPG1_PLNEA( R, G, B, COLIND, EXACT, STATUS )

*  Description:
*     This routine finds the PGPLOT colour index within the palette
*     whose colour is nearest to a given one. A city-block metric is
*     used.
*
*     A close colour is only accepted if the close colour is not equal
*     to the background colour.  This avoids pens becoming invisible.

*  Arguments:
*     R = REAL (Given)
*        The red intensity, in the range 0.0 to 1.0.
*     G = REAL (Given)
*        The green intensity, in the range 0.0 to 1.0.
*     B = REAL (Given)
*        The blue intensity, in the range 0.0 to 1.0.
*     COLIND = INTEGER (Returned)
*        The colour index within the palette of the colour or its
*        nearest equivalent.
*     EXACT = LOGICAL (Returned)
*        Whether that index has the colour itself.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Prior Requirements:
*     -  A PGPLOT image-display workstation must be open and active.

*  Copyright:
*     Copyright (C) 1991 Science & Engineering Research Council.
*     Copyright (C) 1998, 1999 Central Laboratory of the Research
*                   Councils.
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This programme is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either Version 2 of
*     the License, or (at your option) any later version.
*
*     This programme is distributed in the hope that it will be
*     useful, but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE.  See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this programme; if not, write to the Free Software
*     Foundation, Inc., 51, Franklin Street, Fifth Floor, Boston, MA
*     02110-1301, USA.

*  Authors:
*     MJC: Malcolm J. Currie (STARLINK)
*     DSB: David S. Berry (STARLINK)
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     2026 December 28 (TIMJ):
*        Original version, from KPG1_PLCIP by MJC and DSB.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'CTM_PAR'          ! Colour-table management definitions

*  Arguments Given:
      REAL R
      REAL G
      REAL B

*  Arguments Returned:
      INTEGER COLIND
      LOGICAL EXACT

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER NPRICL             ! Number of primary colours
      PARAMETER ( NPRICL = 3 )

      REAL COPREC                ! Colour precision for colours to be
      PARAMETER ( COPREC = 0.001 ) ! identical

*  Local Variables:
      INTEGER CI1                ! Lowest available colour index
      INTEGER CI2                ! Highest available colour index
      INTEGER HI                 ! Highest palette colour index
      INTEGER I                  ! Loop counter
      LOGICAL BACKG              ! Is this the background colour?
      REAL B0                    ! Blue intensity of background
      REAL CLOMET                ! Closest metric
      REAL G0                    ! Green intensity of background
      REAL METRIC                ! Metric for a colour in the colour set
      REAL PALETT( NPRICL, 0:CTM__RSVPN - 1 ) ! Palette colours
      REAL R0                    ! Red intensity of background
*.

*  Initialise the returned values.
      COLIND = 1
      EXACT = .FALSE.

*  Check the inherited global status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Find the range of colour indices available on the current graphics
*  device.
      CALL PGQCOL( CI1, CI2 )

*  Note the highest colour index in the palette.
      HI = MIN( CI2, CTM__RSVPN - 1 )

*  Inquire the palette colour indices.
      DO I = 0, HI
         CALL PGQCR( I, PALETT( 1, I ), PALETT( 2, I ),
     :               PALETT( 3, I ) )
      END DO

*  Note the background colour.
      R0 = PALETT( 1, 0 )
      G0 = PALETT( 2, 0 )
      B0 = PALETT( 3, 0 )

*  Loop to find a colour corresponding to the input colour's RGB.
*  ==============================================================

*  If a match is found within the colour precision then the loop can
*  be exited.  For efficiency use a city-block metric to find the
*  closest colour.  The closest match must therefore be less than
*  three.
      I = 0
      CLOMET = 3.0
      COLIND = HI

      DO WHILE ( .NOT. EXACT .AND. I .LE. HI )
         METRIC = ABS( R - PALETT( 1, I ) ) +
     :            ABS( G - PALETT( 2, I ) ) +
     :            ABS( B - PALETT( 3, I ) )

*  Set a flag if this colour is close to the background colour, and thus
*  would be difficult to see if used.
         BACKG = ( ABS( R0 - PALETT( 1, I ) ) +
     :             ABS( G0 - PALETT( 2, I ) ) +
     :             ABS( B0 - PALETT( 3, I ) ) .LE. 0.5 )

*  Accept this colour if it matches the requested colour exactly, or if
*  it is close to the requested colour and is not close to the
*  background colour.
         IF ( METRIC .EQ. 0 .OR.
     :        METRIC .LT. 3 * COPREC .AND. .NOT. BACKG ) THEN

*  A match is found so exit and record the colour index.
            EXACT = .TRUE.
            COLIND = I

         ELSE

*  Look to see whether or not the latest colour is nearer than the
*  previous nearest.
            IF ( METRIC .LT. CLOMET .AND. .NOT. BACKG ) THEN
               CLOMET = METRIC
               COLIND = I
            END IF

            I = I + 1
         END IF
      END DO

      END
