      INTEGER FUNCTION ECH_PGBEG( DEVICE, NX, NY )
*+
*  Name:
*     ECH_PGBEG

*  Purpose:
*     Open a graphics device by its Starlink or PGPLOT name.

*  Invocation:
*     ISTAT = ECH_PGBEG( DEVICE, NX, NY )

*  Description:
*     This function does what PGBEG does, and also accepts the Starlink
*     names of devices, such as "xwindows" or "ps_l".

*  Arguments:
*     DEVICE = CHARACTER * ( * ) (Given)
*        The name of the graphics device.
*     NX = INTEGER (Given)
*        The number of panels across the page.
*     NY = INTEGER (Given)
*        The number of panels down the page.

*  Returned Value:
*     ECH_PGBEG = INTEGER
*        One if the device is open, and -1 if it could not be opened.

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

*  Global Constants:
      INCLUDE 'SAE_PAR'

*  Arguments Given:
      CHARACTER DEVICE*(*)
      INTEGER NX
      INTEGER NY

*  External References:
      INTEGER PGBEG

*  Local Variables:
      INTEGER STATUS
      CHARACTER SPEC*132
*.

      ECH_PGBEG = 0
      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP_TRANS( DEVICE, SPEC, STATUS )
      IF ( STATUS .EQ. SAI__OK ) THEN
         ECH_PGBEG = PGBEG( 0, SPEC, NX, NY )
      ELSE
         CALL ERR_FLUSH( STATUS )
      END IF
      CALL ERR_RLSE

*  A negative value makes the caller go on without plots.
      IF ( ECH_PGBEG .NE. 1 ) ECH_PGBEG = -1

      END
