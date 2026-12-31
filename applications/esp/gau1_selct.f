      SUBROUTINE GAU1_SELCT( COLOUR, MXSOUR, NDF1, XCO, YCO, RLIM,
     :                       NSOUR, STATUS )
*+
*  Name:
*     GAU1_SELCT

*  Purpose:
*     Selects sources on the image display.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL GAU1_SELCT( COLOUR, MXSOUR, NDF1, XCO, YCO, RLIM, NSOUR,
*                      STATUS )

*  Description:
*     The user selects the centre of a source, and then a position at its
*     outer limit, with the cursor on the image display, until there are no
*     more sources. The centre is marked with a cross, and the limit with
*     a circle.

*  Arguments:
*     COLOUR = INTEGER (Given)
*        The colour index of the crosses and circles. The style decides if
*        it is negative.
*     MXSOUR = INTEGER (Given)
*        The maximum number of sources.
*     NDF1 = INTEGER (Given and Returned)
*        The NDF. If this is NDF__NOID on entry, the identifier of the
*        displayed one is returned.
*     XCO( MXSOUR ) = REAL (Returned)
*        The X indices of the pixels at the centres. The first pixel is 1.
*     YCO( MXSOUR ) = REAL (Returned)
*        The Y indices of the pixels at the centres.
*     RLIM( MXSOUR ) = REAL (Returned)
*        The distances between the pixels at the outer limits and at the
*        centres, in pixels.
*     NSOUR = INTEGER (Returned)
*        The number of sources.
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
      INTEGER COLOUR
      INTEGER MXSOUR

*  Arguments Given and Returned:
      INTEGER NDF1

*  Arguments Returned:
      REAL XCO( MXSOUR )
      REAL YCO( MXSOUR )
      REAL RLIM( MXSOUR )
      INTEGER NSOUR

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      REAL RMIN                  ! Smallest radius in pixels
      PARAMETER ( RMIN = 3.0 )

*  Local Variables:
      CHARACTER * ( 2 ) ENDKEY   ! Keys to give up
      CHARACTER * ( 80 ) CENTRE( 4 ) ! Instructions for the centre
      CHARACTER * ( 80 ) LIMIT( 4 ) ! Instructions for the outer limit
      INTEGER DIM( 2 )           ! Dimensions of the image
      INTEGER IPLOT              ! Plot of the image display
      INTEGER IWCS               ! Co-ordinates of the NDF
      INTEGER NDIM               ! Number of dimensions
      LOGICAL DONE               ! Has the user given up?
      LOGICAL INSIDE             ! Is the position in the image?
      REAL RADIUS                ! Distance of the outer limit
      REAL X, Y                  ! Position of the source
      REAL XL, YL                ! Position on the outer limit

*  Local Data:
      DATA CENTRE / 'Select the source location',
     :              'Left mouse button:        Select location.',
     :        'Middle mouse button:      Show cursor coordinates.',
     :              'Right button or CTRL-C:  Quit selection.' /
      DATA LIMIT / 'Indicate the outer limit of the source.',
     :             'Left mouse button:        Select location.',
     :        'Middle mouse button:      Show cursor coordinates.',
     :             'Right button or CTRL-C:  Quit selection.' /
*.

      NSOUR = 0

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL ESP1_IMOPN( 'ESP_GAUFIT', COLOUR, NDF1, IWCS, IPLOT, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

*  CTRL-C comes from the window as a character.
      ENDKEY = 'X'//CHAR( 3 )
      CALL NDF_DIM( NDF1, 2, DIM, NDIM, STATUS )
      X = VAL__BADR
      Y = VAL__BADR

      DONE = .FALSE.
      DO WHILE ( .NOT. DONE .AND. NSOUR .LT. MXSOUR .AND.
     :           STATUS .EQ. SAI__OK )

*  Get the position of a source.
         INSIDE = .FALSE.
         DO WHILE ( .NOT. INSIDE .AND. .NOT. DONE .AND.
     :              STATUS .EQ. SAI__OK )
            CALL ESP1_GTCUR( IPLOT, IWCS, 4, CENTRE, 'A ', 'D', ENDKEY,
     :                       X, Y, DONE, STATUS )
            IF ( .NOT. DONE ) THEN
               CALL ESP1_INDEX( X, Y, DIM, XCO( NSOUR + 1 ),
     :                          YCO( NSOUR + 1 ), INSIDE, STATUS )
            END IF
         END DO

         IF ( .NOT. DONE ) THEN
            CALL ESP1_CROSS( IPLOT, XCO( NSOUR + 1 ), YCO( NSOUR + 1 ),
     :                       STATUS )
            IF ( NSOUR + 1 .EQ. MXSOUR ) THEN
               CALL MSG_BLANK( STATUS )
               CALL MSG_OUT( ' ', 'WARNING!', STATUS )
               CALL MSG_SETI( 'N', MXSOUR )
               CALL MSG_OUT( ' ', 'Only ^N sources allowed. This is '//
     :                       'the last.', STATUS )
            END IF

*  Get its outer limit. The source does not count without one.
            XL = X
            YL = Y
            CALL ESP1_GTCUR( IPLOT, IWCS, 4, LIMIT, 'A ', 'D', ENDKEY,
     :                       XL, YL, DONE, STATUS )
         END IF

         IF ( .NOT. DONE .AND. STATUS .EQ. SAI__OK ) THEN
            NSOUR = NSOUR + 1
            XL = REAL( INT( XL + 0.5 ) )
            YL = REAL( INT( YL + 0.5 ) )
            RADIUS = SQRT( ( XL - XCO( NSOUR ) ) ** 2 +
     :                     ( YL - YCO( NSOUR ) ) ** 2 )
            IF ( RADIUS .LT. RMIN ) THEN
               RADIUS = RMIN
               CALL MSG_SETR( 'R', RMIN )
               CALL MSG_OUT( ' ', 'Radius corrected to ^R', STATUS )
            END IF
            RLIM( NSOUR ) = RADIUS
            CALL ESP1_SECTR( IPLOT, XCO( NSOUR ), YCO( NSOUR ), RADIUS,
     :                       0.0, -1.0, STATUS )
         END IF
      END DO

      IF ( DONE ) THEN
         CALL MSG_BLANK( STATUS )
         CALL MSG_OUT( ' ', 'You have opted to quit source selection.',
     :                 STATUS )
         CALL MSG_BLANK( STATUS )
      END IF

      CALL ESP1_IMCLS( IWCS, IPLOT, STATUS )

      END
