      LOGICAL FUNCTION AGP1_WNOWN( AGINAM )
*+
*  Name:
*     AGP1_WNOWN

*  Purpose:
*     Says if an AGI workstation name is that of a window with its own name.

*  Invocation:
*     RESULT = AGP1_WNOWN( AGINAM )

*  Description:
*     Returns .TRUE. if AGP1_WNAME made the AGI workstation name for a
*     window that is not the one of a device in the AGP common blocks.

*  Arguments:
*     AGINAM = CHARACTER * ( * ) (Given)
*        The AGI workstation name, in upper case.

*  Returned Value:
*     AGP1_WNOWN = LOGICAL
*        .TRUE. if it is a name for such a window.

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
*     31-DEC-2026 (TIMJ):
*        Original version.
*-

*  Type Definitions:
      IMPLICIT NONE

*  Arguments Given:
      CHARACTER AGINAM*(*)

*  External References:
      INTEGER CHR_LEN             ! Used length of a string

*  Local Variables:
      INTEGER L                   ! Used length of the name
*.

*  A code always has ten characters. Older versions of AGI had a device
*  with the name AGI_WD.
      AGP1_WNOWN = .FALSE.
      L = CHR_LEN( AGINAM )
      IF( L .GT. 6 ) THEN
         AGP1_WNOWN = AGINAM( : 6 ) .EQ. 'AGI_W_' .OR.
     :                ( AGINAM( : 5 ) .EQ. 'AGI_W' .AND. L .EQ. 15 )
      END IF

      END
