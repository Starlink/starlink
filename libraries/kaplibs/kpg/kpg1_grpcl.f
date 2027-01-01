      SUBROUTINE KPG1_GRPCL( GRPEXP, IGRP, SIZE, ADDED, FLAG, STATUS )
*+
*  Name:
*     KPG1_GRPCL

*  Purpose:
*     Expands a group expression in which "#" can start a colour.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL KPG1_GRPCL( GRPEXP, IGRP, SIZE, ADDED, FLAG, STATUS )

*  Description:
*     This routine appends the strings that a GRP group expression gives
*     to a group, as GRP_GRPEX does (see SUN/150). The only difference
*     is that a "#" in the expression does not start a comment if it is
*     followed by exactly six hexadecimal digits, and then by the end or
*     by a character that is neither a letter nor a digit. Such text is
*     the HTML code of a colour, and becomes part of the string.
*
*     In a file that the expression names, each "#" starts a comment.

*  Arguments:
*     GRPEXP = CHARACTER * ( * ) (Given)
*        The group expression. An error is reported if its length with
*        one more character for each colour is above GRP__SZGEX.
*     IGRP = INTEGER (Given)
*        The group to which the strings are appended. If there is a
*        colour in the expression, its ESCAPE control character is set
*        to one that cannot be typed.
*     SIZE = INTEGER (Returned)
*        The number of strings in the group, and 1 if an error occurs
*        while it is empty.
*     ADDED = INTEGER (Returned)
*        The number of strings added to the group.
*     FLAG = LOGICAL (Returned)
*        Whether the last character is the flag character of the group.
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
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     28-DEC-2026 (TIMJ):
*        Original version.
*     {enter_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'GRP_PAR'          ! GRP constants

*  Arguments Given:
      CHARACTER GRPEXP*(*)
      INTEGER IGRP

*  Arguments Returned:
      INTEGER SIZE
      INTEGER ADDED
      LOGICAL FLAG

*  Status:
      INTEGER STATUS             ! Global status

*  External References:
      INTEGER CHR_LEN            ! Used length of a string
      LOGICAL CHR_ISALF          ! Is a character a letter?
      LOGICAL CHR_ISDIG          ! Is a character a digit?

*  Local Constants:
      CHARACTER HEXDIG*22        ! The hexadecimal digits
      PARAMETER ( HEXDIG = '0123456789ABCDEFabcdef' )
      INTEGER ESCCOD             ! Code of the escape character
      PARAMETER ( ESCCOD = 1 )
      INTEGER NDIG               ! Number of digits in a colour
      PARAMETER ( NDIG = 6 )

*  Local Variables:
      CHARACTER ESC*1            ! Escape character
      CHARACTER TEXT*(GRP__SZGEX)! Expression with escaped colours
      INTEGER I                  ! Position in the given expression
      INTEGER J                  ! Position of a digit
      INTEGER LENG               ! Used length of the given expression
      INTEGER NC                 ! Length of the escaped expression
      INTEGER NCOL               ! Number of colours
      LOGICAL COLOUR             ! Is there a colour at this position?
      LOGICAL VERBAT             ! In a section without control
                                 ! characters?
*.

*  Initialise.
      SIZE = 1
      ADDED = 0
      FLAG = .FALSE.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      ESC = CHAR( ESCCOD )
      LENG = CHR_LEN( GRPEXP )
      NC = 0
      NCOL = 0
      VERBAT = .FALSE.

*  Copy the expression, with an escape character before each colour.
      DO I = 1, LENG

*  Between "<!!" and "!!>" GRP itself escapes all control characters.
         IF( I + 2 .LE. LENG ) THEN
            IF( GRPEXP( I : I + 2 ) .EQ. '<!!' ) VERBAT = .TRUE.
            IF( GRPEXP( I : I + 2 ) .EQ. '!!>' ) VERBAT = .FALSE.
         END IF

*  See if there is a colour here.
         COLOUR = .FALSE.
         IF( GRPEXP( I : I ) .EQ. '#' .AND. I + NDIG .LE. LENG .AND.
     :       .NOT. VERBAT ) THEN
            COLOUR = .TRUE.
            DO J = I + 1, I + NDIG
               IF( INDEX( HEXDIG, GRPEXP( J : J ) ) .EQ. 0 ) THEN
                  COLOUR = .FALSE.
               END IF
            END DO

            J = I + NDIG + 1
            IF( J .LE. LENG ) THEN
               IF( CHR_ISALF( GRPEXP( J : J ) ) .OR.
     :             CHR_ISDIG( GRPEXP( J : J ) ) ) COLOUR = .FALSE.
            END IF
         END IF

         IF( COLOUR ) THEN
            NCOL = NCOL + 1
            NC = NC + 1
            IF( NC .LE. GRP__SZGEX ) TEXT( NC : NC ) = ESC
         END IF

         NC = NC + 1
         IF( NC .LE. GRP__SZGEX ) TEXT( NC : NC ) = GRPEXP( I : I )
      END DO

*  Without a colour, use the expression as it is.
      IF( NCOL .EQ. 0 ) THEN
         CALL GRP_GRPEX( GRPEXP, GRP__NOID, IGRP, SIZE, ADDED, FLAG,
     :                   STATUS )

*  Report an error if the escaped one is too long.
      ELSE IF( NC .GT. GRP__SZGEX ) THEN
         CALL GRP_GRPSZ( IGRP, SIZE, STATUS )
         SIZE = MAX( 1, SIZE )
         IF( STATUS .EQ. SAI__OK ) THEN
            STATUS = SAI__ERROR
            CALL ERR_REP( 'KPG1_GRPCL_ERR1', 'The list of values is '//
     :                    'too long.', STATUS )
         END IF

*  GRP removes the escape characters again.
      ELSE
         CALL GRP_SETCC( IGRP, 'ESCAPE', ESC, STATUS )
         CALL GRP_GRPEX( TEXT( : NC ), GRP__NOID, IGRP, SIZE, ADDED,
     :                   FLAG, STATUS )
      END IF

      END
