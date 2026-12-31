      SUBROUTINE ESP1_FTLIM( LOR, HIR, STATUS )
*+
*  Name:
*     ESP1_FTLIM

*  Purpose:
*     Gets the range of radii for the fits from the keyboard.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL ESP1_FTLIM( LOR, HIR, STATUS )

*  Description:
*     This routine returns the two values of the FITLIM parameter in
*     ascending order.

*  Arguments:
*     LOR = REAL (Returned)
*        The lowest radius in arc seconds.
*     HIR = REAL (Returned)
*        The highest radius in arc seconds.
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

*  Arguments Returned:
      REAL LOR
      REAL HIR

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      INTEGER NVAL               ! Number of values
      REAL INP( 2 )              ! The values
*.

      LOR = 0.0
      HIR = 0.0

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL PAR_EXACR( 'FITLIM', 2, INP, STATUS )
      IF ( STATUS .NE. SAI__OK ) RETURN

      IF ( INP( 1 ) .LT. INP( 2 ) ) THEN
         LOR = INP( 1 )
         HIR = INP( 2 )
      ELSE
         CALL MSG_BLANK( STATUS )
         CALL MSG_OUT( ' ', 'WARNING!!!', STATUS )
         CALL MSG_OUT( ' ', 'The low and high values were swapped.',
     :                 STATUS )
         CALL MSG_BLANK( STATUS )
         LOR = INP( 2 )
         HIR = INP( 1 )
      END IF

      END
