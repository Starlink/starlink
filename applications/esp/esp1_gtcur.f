      SUBROUTINE ESP1_GTCUR( IPLOT, IWCS, NLINE, LINES, SELKEY, SHOKEY,
     :                       ENDKEY, X, Y, DONE, STATUS )
*+
*  Name:
*     ESP1_GTCUR

*  Purpose:
*     Gets a position with the cursor.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GTCUR( IPLOT, IWCS, NLINE, LINES, SELKEY, SHOKEY, ENDKEY,
*                      X, Y, DONE, STATUS )

*  Description:
*     This routine displays instructions, and waits until the user selects
*     a position or gives up. The user can look at the co-ordinates of
*     positions before that. Keys that have no meaning are ignored.
*
*     KPG1_PGCUR is not used as it cannot return the position at which a
*     full stop is typed, which is the key that selects in most of ESP.

*  Arguments:
*     IPLOT = INTEGER (Given)
*        An AST pointer to a Plot with the co-ordinates in which the
*        position is returned as its current Frame. If this is AST__NULL,
*        the position is returned in the co-ordinates of the PGPLOT window.
*     IWCS = INTEGER (Given)
*        An AST pointer to a FrameSet that has the co-ordinates in which
*        the position is returned as its base Frame. The position is shown
*        to the user in its current Frame. Nothing is shown if this is
*        AST__NULL.
*     NLINE = INTEGER (Given)
*        The number of lines of the instructions. This can be zero.
*     LINES( * ) = CHARACTER * ( * ) (Given)
*        The instructions.
*     SELKEY = CHARACTER * ( * ) (Given)
*        The keys that select a position, in upper case. The left, middle
*        and right buttons of the mouse are A, D and X.
*     SHOKEY = CHARACTER * ( * ) (Given)
*        The keys that show the co-ordinates of a position.
*     ENDKEY = CHARACTER * ( * ) (Given)
*        The keys to give up.
*     X = REAL (Given and Returned)
*        The X co-ordinate of the position. On entry this is where the
*        cursor should be at first. The centre of the window is used if it
*        is VAL__BADR.
*     Y = REAL (Given and Returned)
*        The Y co-ordinate of the position.
*     DONE = LOGICAL (Returned)
*        Has the user given up? The position is not changed then.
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

*  Arguments Given:
      INTEGER IPLOT
      INTEGER IWCS
      INTEGER NLINE
      CHARACTER * ( * ) LINES( * )
      CHARACTER * ( * ) SELKEY
      CHARACTER * ( * ) SHOKEY
      CHARACTER * ( * ) ENDKEY

*  Arguments Given and Returned:
      REAL X
      REAL Y

*  Arguments Returned:
      LOGICAL DONE

*  Status:
      INTEGER STATUS             ! Global status

*  External References:
      INTEGER PGBAND             ! Reads the cursor

*  Local Variables:
      CHARACTER KEY              ! The key or button
      DOUBLE PRECISION XC( 1 )   ! X in the current Frame of the Plot
      DOUBLE PRECISION XG( 1 )   ! X in the window
      DOUBLE PRECISION YC( 1 )   ! Y in the current Frame of the Plot
      DOUBLE PRECISION YG( 1 )   ! Y in the window
      INTEGER I                  ! Loop count
      LOGICAL MORE               ! Wait for another key?
      LOGICAL SELECT             ! Does the key select the position?
      REAL X1, X2, Y1, Y2        ! Bounds of the window
      REAL XW, YW                ! Position in the window
*.

      DONE = .FALSE.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Find where the cursor should be at first.
      CALL PGQWIN( X1, X2, Y1, Y2 )
      XW = 0.5 * ( X1 + X2 )
      YW = 0.5 * ( Y1 + Y2 )
      IF ( X .NE. VAL__BADR .AND. Y .NE. VAL__BADR ) THEN
         IF ( IPLOT .EQ. AST__NULL ) THEN
            XW = X
            YW = Y
         ELSE
            XC( 1 ) = DBLE( X )
            YC( 1 ) = DBLE( Y )
            CALL AST_TRAN2( IPLOT, 1, XC, YC, .FALSE., XG, YG, STATUS )
            IF ( XG( 1 ) .NE. AST__BAD .AND.
     :           YG( 1 ) .NE. AST__BAD ) THEN
               XW = REAL( XG( 1 ) )
               YW = REAL( YG( 1 ) )
            END IF
         END IF
      END IF

*  Display the instructions.
      IF ( NLINE .GT. 0 ) CALL MSG_BLANK( STATUS )
      DO I = 1, NLINE
         CALL MSG_OUT( ' ', LINES( I ), STATUS )
      END DO
      CALL MSG_SYNC( STATUS )

      MORE = .TRUE.
      DO WHILE ( MORE .AND. STATUS .EQ. SAI__OK )

*  Wait for a key. There is none if the user has closed the window. Asking
*  again would open the window again.
         IF ( PGBAND( 0, 1, XW, YW, XW, YW, KEY ) .NE. 1 ) THEN
            STATUS = SAI__ERROR
            CALL ERR_REP( 'ESP1_GTCUR_CURSOR', 'The graphics cursor '//
     :                    'could not be read. The window may have '//
     :                    'been closed.', STATUS )
            GO TO 99
         END IF
         CALL CHR_UCASE( KEY )
         SELECT = INDEX( SELKEY, KEY ) .GT. 0

*  Leave if the user has given up.
         IF ( INDEX( ENDKEY, KEY ) .GT. 0 ) THEN
            DONE = .TRUE.
            MORE = .FALSE.

*  Convert the position.
         ELSE IF ( SELECT .OR. INDEX( SHOKEY, KEY ) .GT. 0 ) THEN
            XC( 1 ) = DBLE( XW )
            YC( 1 ) = DBLE( YW )
            IF ( IPLOT .NE. AST__NULL ) THEN
               XG( 1 ) = XC( 1 )
               YG( 1 ) = YC( 1 )
               CALL AST_TRAN2( IPLOT, 1, XG, YG, .TRUE., XC, YC,
     :                         STATUS )
            END IF

*  Show it, and return it if it has been selected.
            IF ( XC( 1 ) .EQ. AST__BAD .OR. YC( 1 ) .EQ. AST__BAD ) THEN
               CALL MSG_OUT( ' ', 'Position is outside the image. '//
     :                       'Please try again.', STATUS )
            ELSE
               IF ( IWCS .NE. AST__NULL ) THEN
                  CALL ESP1_CRPT( IWCS, REAL( XC( 1 ) ),
     :                            REAL( YC( 1 ) ), STATUS )
               END IF
               IF ( SELECT ) THEN
                  X = REAL( XC( 1 ) )
                  Y = REAL( YC( 1 ) )
                  MORE = .FALSE.
               END IF
            END IF
         END IF
      END DO

 99   CONTINUE

      END
