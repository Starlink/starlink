      SUBROUTINE ESP1_GALAX( APP, COLOUR, RDEF, NDF1, XCO, YCO, RLIM,
     :                       STATUS )
*+
*  Name:
*     ESP1_GALAX

*  Purpose:
*     Selects a galaxy on the image display for ELLFOU and ELLPRO.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GALAX( APP, COLOUR, RDEF, NDF1, XCO, YCO, RLIM, STATUS )

*  Description:
*     The user selects the centre of a galaxy, and then a position at its
*     outer limit, with the cursor on the image display. The centre is
*     marked with a cross, and the limit with a circle. An error is
*     reported if the user prefers to leave the program.

*  Arguments:
*     APP = CHARACTER * ( * ) (Given)
*        The name of the application, as in "ESP_ELLPRO".
*     COLOUR = INTEGER (Given)
*        The colour index of the cross and circle. The style decides if it
*        is negative.
*     RDEF = REAL (Given)
*        The outer limit to use if the selected one is less than 5 pixels.
*     NDF1 = INTEGER (Given and Returned)
*        The NDF. If this is NDF__NOID on entry, the identifier of the
*        displayed one is returned.
*     XCO = REAL (Returned)
*        The X index of the pixel at the centre. The first pixel is 1.
*     YCO = REAL (Returned)
*        The Y index of the pixel at the centre.
*     RLIM = REAL (Returned)
*        The distance of the outer limit from the centre in pixels.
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
      INCLUDE 'PRM_PAR'          ! VAL constants

*  Arguments Given:
      CHARACTER * ( * ) APP
      INTEGER COLOUR
      REAL RDEF

*  Arguments Given and Returned:
      INTEGER NDF1

*  Arguments Returned:
      REAL XCO
      REAL YCO
      REAL RLIM

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER * ( 80 ) CENTRE( 4 ) ! Instructions for the centre
      CHARACTER * ( 80 ) LIMIT( 4 ) ! Instructions for the outer limit
      INTEGER DIM( 2 )           ! Dimensions of the image
      INTEGER IPLOT              ! Plot of the image display
      INTEGER IWCS               ! Co-ordinates of the NDF
      INTEGER NDIM               ! Number of dimensions
      LOGICAL DONE               ! Has the user given up?
      LOGICAL INSIDE             ! Is the position in the image?
      REAL X, Y                  ! Position of the centre
      REAL XL, YL                ! Position on the outer limit

*  Local Data:
      DATA CENTRE / 'Select the centre of the galaxy to be profiled.',
     :              'Keyboard "2" key:   Quit the program.',
     :              'Keyboard "." key:   Select the galaxy.',
     :              'Keyboard "1" key:   Show the cursor co-ordinates.'/
      DATA LIMIT / 'Indicate the outer limit of the galaxy.',
     :             'Keyboard "2" key:   Quit the program.',
     : 'Keyboard "." key:   Select the outer limit of the galaxy.',
     :             'Keyboard "1" key:   Show the cursor co-ordinates.'/
*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL ESP1_IMOPN( APP, COLOUR, NDF1, IWCS, IPLOT, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Get the centre of the galaxy. This is the centre of the pixel.
      CALL NDF_DIM( NDF1, 2, DIM, NDIM, STATUS )
      X = VAL__BADR
      Y = VAL__BADR
      INSIDE = .FALSE.
      DO WHILE ( .NOT. INSIDE .AND. STATUS .EQ. SAI__OK )
         CALL ESP1_GTCUR( IPLOT, IWCS, 4, CENTRE, '.', '1A ', '2', X, Y,
     :                    DONE, STATUS )
         IF ( DONE ) CALL ESP1_QUIT( STATUS )
         CALL ESP1_INDEX( X, Y, DIM, XCO, YCO, INSIDE, STATUS )
      END DO
      CALL ESP1_CROSS( IPLOT, X, Y, STATUS )

*  Get the outer limit.
      XL = X
      YL = Y
      CALL ESP1_GTCUR( IPLOT, IWCS, 4, LIMIT, '.', '1A ', '2', XL, YL,
     :                 DONE, STATUS )
      IF ( DONE ) CALL ESP1_QUIT( STATUS )
      RLIM = SQRT( ( X - XL ) * ( X - XL ) + ( Y - YL ) * ( Y - YL ) )
      IF ( RLIM .LT. 5.0 ) RLIM = RDEF
      CALL ESP1_SECTR( IPLOT, X, Y, RLIM, 0.0, -1.0, STATUS )

      CALL ESP1_IMCLS( IWCS, IPLOT, STATUS )

      END
