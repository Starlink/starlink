      LOGICAL FUNCTION AGP1_WINDW( ITYPE )
*+
*  Name:
*     AGP1_WINDW

*  Purpose:
*     Says if a graphics device is a window.

*  Invocation:
*     RESULT = AGP1_WINDW( ITYPE )

*  Description:
*     Returns .TRUE. if a device in the AGP common blocks draws in a window
*     on a screen. This version of PGPLOT draws in files only, so these
*     devices cannot be opened.

*  Arguments:
*     ITYPE = INTEGER (Given)
*        The index of the device within the AGP common block arrays.

*  Returned Value:
*     AGP1_WINDW = LOGICAL
*        .TRUE. if the device is a window.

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
*     {enter_new_authors_here}

*  History:
*     27-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'AGP_CONST'

*  Global Variables:
      INCLUDE 'AGP_COM'

*  Arguments Given:
      INTEGER ITYPE

*  External References:
      EXTERNAL AGP1_INIT          ! Initializes AGP common blocks
*.

      AGP1_WINDW = AGP_PTY( ITYPE ) .EQ. 'GWM' .OR.
     :             AGP_PTY( ITYPE ) .EQ. 'XSERVE'

      END
