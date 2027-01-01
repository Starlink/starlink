      SUBROUTINE PHO1_GRCLS( IPLOT, STATUS )
*+
*  Name:
*     PHO1_GRCLS

*  Purpose:
*     Closes the graphics device opened by PHO1_GROPN.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PHO1_GRCLS( IPLOT, STATUS )

*  Description:
*     This routine frees the Plots made by PHO1_GROPN, and closes the
*     device and the graphics database. The picture that was current
*     before the device was opened is the current picture again.

*  Arguments:
*     IPLOT( 3 ) = INTEGER (Given and Returned)
*        AST pointers to the Plots. AST__NULL is allowed, and is returned.
*     STATUS = INTEGER (Given and Returned)
*        The global status. The routine is executed if it is not SAI__OK
*        on entry, and reports no error then.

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

*  Arguments Given and Returned:
      INTEGER IPLOT( 3 )

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      INTEGER I                  ! Loop counter
*.

      DO I = 1, 3
         IF ( IPLOT( I ) .NE. AST__NULL ) THEN
            CALL AST_ANNUL( IPLOT( I ), STATUS )
            IPLOT( I ) = AST__NULL
         END IF
      END DO

      CALL KPG1_PGCLS( 'DEVICE', .FALSE., STATUS )

      END
