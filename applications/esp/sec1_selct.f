      SUBROUTINE SEC1_SELCT( COLOUR, NDF1, XCO, YCO, POSANG, ANGWID,
     :                       RADIUS, MIRROR, STATUS )
*+
*  Name:
*     SEC1_SELCT

*  Purpose:
*     Selects a sector on the image display.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL SEC1_SELCT( COLOUR, NDF1, XCO, YCO, POSANG, ANGWID, RADIUS,
*                      MIRROR, STATUS )

*  Description:
*     The user selects the centre of a galaxy, the middle of the outer
*     limit of the sector and its angular width with the cursor on the
*     image display. The sector is drawn, and also the opposite one if the
*     MIRROR parameter is true. An error is reported if the user prefers to
*     leave the program.

*  Arguments:
*     COLOUR = INTEGER (Given)
*        The colour index of the sector. The style decides if it is
*        negative.
*     NDF1 = INTEGER (Given and Returned)
*        The NDF. If this is NDF__NOID on entry, the identifier of the
*        displayed one is returned.
*     XCO = REAL (Returned)
*        The X index of the pixel at the centre. The first pixel is 1.
*     YCO = REAL (Returned)
*        The Y index of the pixel at the centre.
*     POSANG = REAL (Returned)
*        The direction of the sector in radians, clockwise from the Y axis.
*     ANGWID = REAL (Returned)
*        The angular width of the sector in radians.
*     RADIUS = REAL (Returned)
*        The radius of the sector in pixels.
*     MIRROR = LOGICAL (Returned)
*        Is the opposite sector to be used too?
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
      INTEGER COLOUR

*  Arguments Given and Returned:
      INTEGER NDF1

*  Arguments Returned:
      REAL XCO
      REAL YCO
      REAL POSANG
      REAL ANGWID
      REAL RADIUS
      LOGICAL MIRROR

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( 80 ) CENTRE( 4 ) ! Instructions for the centre
      CHARACTER * ( 80 ) LIMIT( 4 ) ! Instructions for the outer limit
      CHARACTER * ( 80 ) WIDTH( 4 ) ! Instructions for the width
      DOUBLE PRECISION LINE( 2, 2 ) ! The middle of the sector
      INTEGER DIM( 2 )           ! Dimensions of the image
      INTEGER IPLOT              ! Plot of the image display
      INTEGER IWCS               ! Co-ordinates of the NDF
      INTEGER NDIM               ! Number of dimensions
      INTEGER PFLAG              ! Is there a problem with the angle?
      LOGICAL DONE               ! Has the user given up?
      LOGICAL INSIDE             ! Is the position in the image?
      REAL ANGLE                 ! Direction of the edge of the sector
      REAL DISTAN                ! Distance of the third position
      REAL X( 3 ), Y( 3 )        ! The positions

*  Local Data:
      DATA CENTRE / 'Select the centre of the galaxy.',
     :              'Keyboard "2" key:   Quit the program.',
     :              'Keyboard "." key:   Select the galaxy.',
     :              'Keyboard "1" key:   Show the cursor co-ordinates.'/
      DATA LIMIT / 'Indicate centre of the outer limit of the sector.',
     :             'Keyboard "2" key:   Quit the program.', ' ',
     :             'Keyboard "1" key:   Show the cursor co-ordinates.'/
      DATA WIDTH / 'Select the sector angular width.',
     :             'Keyboard "2" key:   Quit the program.',
     :             'Keyboard "." key:   Select width of the sector.',
     :             'Keyboard "1" key:   Show the cursor co-ordinates.'/
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL ESP1_IMOPN( 'ESP_SECTOR', COLOUR, NDF1, IWCS, IPLOT, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Get the centre of the galaxy.
      CALL NDF_DIM( NDF1, 2, DIM, NDIM, STATUS )
      X( 1 ) = VAL__BADR
      Y( 1 ) = VAL__BADR
      INSIDE = .FALSE.
      DO WHILE ( .NOT. INSIDE .AND. STATUS .EQ. SAI__OK )
         CALL ESP1_GTCUR( IPLOT, IWCS, 4, CENTRE, '.', '1A ', '2',
     :                    X( 1 ), Y( 1 ), DONE, STATUS )
         IF ( DONE ) CALL ESP1_QUIT( STATUS )
         CALL ESP1_INDEX( X( 1 ), Y( 1 ), DIM, XCO, YCO, INSIDE,
     :                    STATUS )
      END DO
      CALL ESP1_CROSS( IPLOT, X( 1 ), Y( 1 ), STATUS )

*  Get the direction and radius of the sector.
      LIMIT( 3 ) = 'Keyboard "." key:   Select centre of the outer '//
     :             'limit of the sector.'
      X( 2 ) = X( 1 )
      Y( 2 ) = Y( 1 )
      PFLAG = 1
      DO WHILE ( PFLAG .NE. 0 .AND. STATUS .EQ. SAI__OK )
         CALL ESP1_GTCUR( IPLOT, IWCS, 4, LIMIT, '.', '1A ', '2',
     :                    X( 2 ), Y( 2 ), DONE, STATUS )
         IF ( DONE ) CALL ESP1_QUIT( STATUS )
         PFLAG = 0
         CALL SEC1_POSAN( X( 1 ), Y( 1 ), X( 2 ), Y( 2 ), POSANG,
     :                    RADIUS, PFLAG, STATUS )
      END DO
      LINE( 1, 1 ) = DBLE( X( 1 ) )
      LINE( 2, 1 ) = DBLE( X( 2 ) )
      LINE( 1, 2 ) = DBLE( Y( 1 ) )
      LINE( 2, 2 ) = DBLE( Y( 2 ) )
      CALL AST_POLYCURVE( IPLOT, 2, 2, 2, LINE, STATUS )

*  Get the direction of one of its edges.
      X( 3 ) = X( 2 )
      Y( 3 ) = Y( 2 )
      PFLAG = 1
      DO WHILE ( PFLAG .NE. 0 .AND. STATUS .EQ. SAI__OK )
         CALL ESP1_GTCUR( IPLOT, IWCS, 4, WIDTH, '.', '1A ', '2',
     :                    X( 3 ), Y( 3 ), DONE, STATUS )
         IF ( DONE ) CALL ESP1_QUIT( STATUS )
         PFLAG = 0
         CALL SEC1_POSAN( X( 1 ), Y( 1 ), X( 3 ), Y( 3 ), ANGLE, DISTAN,
     :                    PFLAG, STATUS )
      END DO
      IF ( POSANG - ANGLE .GT. SEC__PIVAL ) THEN
         ANGLE = ANGLE + 2.0 * SEC__PIVAL
      ELSE IF ( ANGLE - POSANG .GT. SEC__PIVAL ) THEN
         ANGLE = ANGLE - 2.0 * SEC__PIVAL
      END IF
      ANGWID = 2.0 * ABS( POSANG - ANGLE )
      CALL ESP1_SECTR( IPLOT, X( 1 ), Y( 1 ), RADIUS, POSANG, ANGWID,
     :                 STATUS )
      CALL MSG_BLANK( STATUS )

*  See if the opposite sector is to be used as well.
      MIRROR = .FALSE.
      CALL PAR_GET0L( 'MIRROR', MIRROR, STATUS )
      IF ( MIRROR ) THEN
         CALL ESP1_SECTR( IPLOT, X( 1 ), Y( 1 ), RADIUS,
     :                    POSANG + SEC__PIVAL, ANGWID, STATUS )
      END IF

      CALL ESP1_IMCLS( IWCS, IPLOT, STATUS )

      END
