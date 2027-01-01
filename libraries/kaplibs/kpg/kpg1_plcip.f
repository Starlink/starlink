      SUBROUTINE KPG1_PLCIP( COLOUR, COLIND, STATUS )
*+
*  Name:
*     KPG1_PLCIP

*  Purpose:
*     Finds the pen for a named colour (PGPLOT version of KPG1_PALCI).

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL KPG1_PLCIP( COLOUR, COLIND, STATUS )

*  Description:
*     This routine finds the PGPLOT colour index of a
*     named colour.  The required colour must be in the standard colour
*     set, and SAI__ERROR status is returned if it is not.  If the
*     named colour is not present, and there is no spare pen for it (see
*     below), the index of the colour nearest to
*     the requested colour is returned.  A city-block metric is used.
*
*     A close colour is only accepted if the close colour is not equal
*     to the background colour.  This avoids pens becoming invisible.
*
*     A spare pen is one outside of the palette and of those used for
*     images, which is set to the named colour.  Giza has 64 of them, and
*     the same colour always gets the same one.  They are set for the
*     device that is open, and only until it is closed.  So the index
*     means nothing to another program, and must not be saved for one
*     (see KPG1_ASLPN).
*
*     There is no spare pen for a colour if they are all in use, if the
*     device cannot have the colour (because it only has shades of grey,
*     for instance), and with a PGPLOT that has no spare pens.  All
*     colours that the device cannot have take one spare pen at most.

*  Arguments:
*     COLOUR = CHARACTER * ( * ) (Given)
*        The name of the colour whose colour index is required.
*        Note at least eighteen characters are required to avoid
*        truncation.  The name may be abbreviated.  If there is any
*        ambiguity, the first match (in alphabetical order) is selected.
*        It can also be an HTML code (see KPG1_NMCOL).
*     COLIND = INTEGER (Returned)
*        The colour index of the colour or its
*        nearest equivalent.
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
*     1991 July 19 (MJC):
*        Original version.
*     27-FEB-1998 (DSB):
*        Changed for use with PGPLOT instead of GKS.  Re-formatted to
*        modern style.
*     9-JUN-1999 (DSB):
*        Avoid accepting close colours which are equal to the background
*        colour, and thus invisible.
*     2026 December 28 (TIMJ):
*        Set a spare pen to a colour that is not in the palette. Search
*        the palette with KPG1_PLNEA.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants

*  Arguments Given:
      CHARACTER COLOUR*(*)

*  Arguments Returned:
      INTEGER COLIND

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      REAL COPREC                ! Colour precision for colours to be
      PARAMETER ( COPREC = 0.001 ) ! identical

*  Local Variables:
      CHARACTER VALUE*40         ! Answer to a question about PGPLOT
      INTEGER CI1                ! Lowest available colour index
      INTEGER CI2                ! Highest available colour index
      INTEGER DEVID              ! PGPLOT identifier of the device
      INTEGER FIRST              ! First spare pen
      INTEGER I                  ! Loop count
      INTEGER IOERR              ! Fortran I/O status
      INTEGER LAST               ! Last spare pen
      INTEGER LENGTH             ! Used length of the answer
      INTEGER NEXT               ! First spare pen that is not set
      INTEGER PEN                ! Spare pen
      INTEGER TRIED              ! Pen that did not take a colour, or 0
      INTEGER TRYDEV             ! Identifier of the device that has it
      LOGICAL EXACT              ! Does the pen have the colour?
      REAL B                     ! Blue intensity
      REAL G                     ! Green intensity
      REAL PENRGB( 3 )           ! Colour of a pen
      REAL R                     ! Red intensity

      SAVE TRIED, TRYDEV
      DATA TRIED / 0 /, TRYDEV / 0 /
*.

*  Check the inherited global status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Find the RGB intensities of the named colour.
      CALL KPG1_NMCOL( COLOUR, R, G, B, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Find the range of colour indices available on the current graphics
*  device.
      CALL PGQCOL( CI1, CI2 )

*  For Xoverlay devices, the above call returns CI1=0 implying that
*  the background can be written to.  This is technically correct
*  because writing to the background causes any foreground graphics to
*  be "rubbed out".  However, the pen representation for the background
*  gives rgb=0,0,0 (i.e. it thinks the background is a black pen).  This
*  is not correct, therefore do not allow pen 0 to be used if CI1 is
*  zero and CI2 = 1.
      IF( CI1 .EQ. 0 .AND. CI2 .EQ. 1 ) THEN
         COLIND = 1

*  Otherwise...
      ELSE

*  Look for the colour in the palette.
         CALL KPG1_PLNEA( R, G, B, COLIND, EXACT, STATUS )

*  If it is not there, ask for the spare pens.  Giza returns three
*  numbers, and a PGPLOT without spare pens a question mark.
         IF ( .NOT. EXACT ) THEN
            CALL PGQINF( 'SPARE COLORS', VALUE, LENGTH )
            READ( VALUE, *, IOSTAT = IOERR ) FIRST, NEXT, LAST

            IF ( IOERR .EQ. 0 ) THEN

*  A pen that did not take its colour is free for others, as nothing has
*  been drawn with it.  It is lost when the device is closed, and one
*  that has just been opened has no spare pen that is set.
               CALL PGQID( DEVID )
               IF ( DEVID .NE. TRYDEV .OR. NEXT .EQ. FIRST ) TRIED = 0
               TRYDEV = DEVID

*  Use the first one that has the colour, and at the latest one that is
*  free, which is set to it.  On a device that cannot have the colour
*  that pen has another one now, and is not used.
               I = FIRST
               DO WHILE ( .NOT. EXACT .AND. I .LE. NEXT )
                  PEN = I
                  IF ( I .EQ. NEXT .AND. TRIED .NE. 0 ) PEN = TRIED
                  IF ( PEN .LE. LAST ) THEN
                     IF ( I .EQ. NEXT ) CALL PGSCR( PEN, R, G, B )
                     CALL PGQCR( PEN, PENRGB( 1 ), PENRGB( 2 ),
     :                           PENRGB( 3 ) )
                     EXACT = ABS( R - PENRGB( 1 ) ) +
     :                       ABS( G - PENRGB( 2 ) ) +
     :                       ABS( B - PENRGB( 3 ) ) .LT. 3 * COPREC
                  END IF
                  I = I + 1
               END DO

               IF ( EXACT ) THEN
                  COLIND = PEN
                  IF ( PEN .EQ. TRIED ) TRIED = 0
               ELSE IF ( PEN .LE. LAST ) THEN
                  TRIED = PEN
               END IF
            END IF
         END IF
      END IF

      END
