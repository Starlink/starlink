      SUBROUTINE PHO1_GTCUR( IPLOT, NX, NY, XG, YG, CHOICE, X, Y,
     :                       STATUS )
*+
*  Name:
*     PHO1_GTCUR

*  Purpose:
*     Gets a position on the image, and what to do there.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PHO1_GTCUR( IPLOT, NX, NY, XG, YG, CHOICE, X, Y, STATUS )

*  Description:
*     This routine waits until the user presses one of the buttons or
*     keys that OUTMEN describes. Positions outside the picture or the
*     image are ignored.

*  Arguments:
*     IPLOT = INTEGER (Given)
*        An AST pointer to a Plot made by PHO1_GROPN.
*     NX = INTEGER (Given)
*        The size of the image in X.
*     NY = INTEGER (Given)
*        The size of the image in Y.
*     XG = REAL (Given and Returned)
*        The X position of the cursor in the PGPLOT window.
*     YG = REAL (Given and Returned)
*        The Y position of the cursor in the PGPLOT window.
*     CHOICE = INTEGER (Returned)
*        1 for the left button or the 1 key, 2 for the middle button or
*        the 2 key, and -1 for the right button, the full stop or the 0
*        key. It is -1 if an error occurs.
*     X = REAL (Returned)
*        The X position in the array co-ordinates of PHOTOM. It is not
*        set if CHOICE is -1.
*     Y = REAL (Returned)
*        The Y position in the array co-ordinates of PHOTOM. It is not
*        set if CHOICE is -1.
*     STATUS = INTEGER (Given and Returned)
*        The global status. It is an error if the user closes the window.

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
      INTEGER IPLOT
      INTEGER NX
      INTEGER NY

*  Arguments Given and Returned:
      REAL XG
      REAL YG

*  Arguments Returned:
      INTEGER CHOICE
      REAL X
      REAL Y

*  Status:
      INTEGER STATUS             ! Global status

*  Local Constants:
      INTEGER NKEY               ! Number of keys
      PARAMETER ( NKEY = 6 )
      CHARACTER * ( NKEY ) KEYS  ! The keys. PGPLOT returns A, D and X for
      PARAMETER ( KEYS = 'A1D2.0' ) ! the buttons, and "." is the same as X

*  Local Variables:
      CHARACTER ACTDES( NKEY ) * ( 1 ) ! Descriptions, which are not used
      DOUBLE PRECISION XA( 1 )   ! X position in the image
      DOUBLE PRECISION XW( 1 )   ! X position in the window
      DOUBLE PRECISION YA( 1 )   ! Y position in the image
      DOUBLE PRECISION YW( 1 )   ! Y position in the window
      INTEGER ACT( 1 )           ! Index of the key pressed
      INTEGER NP                 ! Number of positions given
      REAL X1, X2, Y1, Y2        ! Bounds of the window
      REAL XC( 1 )               ! X position of the cursor
      REAL YC( 1 )               ! Y position of the cursor

*  Local Data:
      DATA ACTDES / NKEY * ' ' /
*.

      CHOICE = 0
      DO WHILE ( CHOICE .EQ. 0 )

*  Leave the loop if there is an error.
         IF ( STATUS .NE. SAI__OK ) THEN
            CHOICE = -1

         ELSE

*  Get a position within the picture. None is returned if the user wants
*  to finish with the right button or a full stop.
            CALL PGQWIN( X1, X2, Y1, Y2 )
            CALL KPG1_PGCUR( .FALSE., ' ', NKEY, ACTDES, KEYS, X1, X2,
     :                       Y1, Y2, 0, XG, YG, 1, 0, 0, 0, -32,
     :                       AST__NULL, XC, YC, ACT, NP, STATUS )
            IF ( STATUS .NE. SAI__OK .OR. NP .EQ. 0 ) THEN
               CHOICE = -1
            ELSE IF ( ACT( 1 ) .GT. 4 ) THEN
               CHOICE = -1

*  Convert it to a position in the image.
            ELSE
               XG = XC( 1 )
               YG = YC( 1 )
               XW( 1 ) = DBLE( XG )
               YW( 1 ) = DBLE( YG )
               CALL AST_TRAN2( IPLOT, 1, XW, YW, .TRUE., XA, YA,
     :                         STATUS )

*  Use the position if it is in the image. A bad value is not.
               IF ( XA( 1 ) .GE. 0.0D0 .AND. XA( 1 ) .LE. DBLE( NX )
     :              .AND. YA( 1 ) .GE. 0.0D0 .AND.
     :              YA( 1 ) .LE. DBLE( NY ) ) THEN
                  X = REAL( XA( 1 ) )
                  Y = REAL( YA( 1 ) )
                  CHOICE = ( ACT( 1 ) + 1 ) / 2
               ELSE IF ( STATUS .EQ. SAI__OK ) THEN
                  CALL MSG_OUT( ' ', 'Position is outside the image. '//
     :                          'Please try again.', STATUS )
               END IF
            END IF
         END IF
      END DO

      END
