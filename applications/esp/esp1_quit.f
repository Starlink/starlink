      SUBROUTINE ESP1_QUIT( STATUS )
*+
*  Name:
*     ESP1_QUIT

*  Purpose:
*     Reports that the user has chosen to leave the program.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_QUIT( STATUS )

*  Description:
*     This routine sets STATUS, which ends the program, and says why.

*  Arguments:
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

*  Status:
      INTEGER STATUS             ! Global status
*.

      IF ( STATUS .NE. SAI__OK ) RETURN
      CALL MSG_BLANK( STATUS )
      STATUS = SAI__ERROR
      CALL ERR_REP( 'ESP1_QUIT_QUIT', 'You have opted to leave the '//
     :              'program.', STATUS )

      END
