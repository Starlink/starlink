      SUBROUTINE AGP_ACCUM( ACCUM, STATUS )
*+
*  Name:
*     AGP_ACCUM

*  Purpose:
*     Inquire whether the open device adds each plot to those that are
*     in its file

*  Invocation:
*     CALL AGP_ACCUM( ACCUM, STATUS )

*  Description:
*     Inquire whether the device that PGPLOT has open is an accumulating
*     one, such as "aps_l", "apdf_l" or "asvg_l". These add each plot to
*     those that are in the file already. Any other device that writes a
*     file replaces what is in it.

*  Arguments:
*     ACCUM = LOGICAL (Returned)
*        True if the open device adds plots to those in its file. False
*        if it does not, if no device is open, or if an error has
*        occurred.
*     STATUS = INTEGER (Given and Returned)
*        The global status

*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful,but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*  Authors:
*     TIMJ: Tim Jenness

*  History:
*     28-DEC-2026 (TIMJ):
*        Original version.
*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'SAE_PAR'

*  Global Variables:
      INCLUDE 'agi_eps'

*  Arguments Returned:
      LOGICAL ACCUM

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER STRING*6           ! PGPLOT state
      INTEGER LENSTR               ! Used length of STRING
*.

*  Initialize
      ACCUM = .FALSE.

*  Check status on entry
      IF( STATUS .NE. SAI__OK ) RETURN

*  There is the name of the old file in common if a PostScript device
*  accumulates, and a flag if a PDF or SVG device does.
      CALL PGQINF( 'STATE', STRING, LENSTR )
      IF( STRING( : LENSTR ) .NE. 'CLOSED' ) THEN
         ACCUM = OLDEPS .NE. ' ' .OR. ADDPLT
      END IF

      END
