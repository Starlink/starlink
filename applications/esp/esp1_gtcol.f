      SUBROUTINE ESP1_GTCOL( COLOUR, STATUS )
*+
*  Name:
*     ESP1_GTCOL

*  Purpose:
*     Gets the colour of what is drawn on the image.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_GTCOL( COLOUR, STATUS )

*  Description:
*     This routine returns the value of the COLOUR parameter if there is
*     one on the command line. The user is not asked for it.

*  Arguments:
*     COLOUR = INTEGER (Returned)
*        The colour index, or -1 if the user has not given one.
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
      INCLUDE 'SUBPAR_PAR'       ! SUBPAR constants

*  Arguments Returned:
      INTEGER COLOUR

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      INTEGER STATE              ! State of the parameter
*.

      COLOUR = -1

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL PAR_STATE( 'COLOUR', STATE, STATUS )
      IF ( STATE .EQ. SUBPAR__ACTIVE .OR.
     :     STATE .EQ. SUBPAR__FPROMPT ) THEN
         CALL PAR_GET0I( 'COLOUR', COLOUR, STATUS )
         CALL MSG_OUT( ' ', 'Command line COLOUR value used.', STATUS )
      END IF

      END
