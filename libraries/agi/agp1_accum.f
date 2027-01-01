      SUBROUTINE AGP1_ACCUM( DEVNAM, STATUS )
*+
*  Name:
*     AGP1_ACCUM

*  Purpose:
*     Find out if a device adds to the plot in a PDF or SVG file.

*  Invocation:
*     CALL AGP1_ACCUM( DEVNAM, STATUS )

*  Description:
*     If the device is one of the AGI "accumulating" PDF or SVG
*     pseudo-devices, this routine replaces its type by that of the
*     corresponding PGPLOT device, and sets a flag in common. Otherwise
*     it clears the flag. PGPLOT adds to the plot in the file itself if
*     it opens the device with the /APPEND option.

*  Arguments:
*     DEVNAM = CHARACTER * ( * ) (Given and Returned)
*        The native PGPLOT device specification. The name of the file,
*        if there is one, does not change.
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
      INCLUDE 'agp/AGP_CONST'

*  Global Variables:
      INCLUDE 'agi_eps'

*  Arguments Given and Returned:
      CHARACTER DEVNAM*(*)

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER BASE*(AGP__SZPTY)
      INTEGER ISEP
*.

*  Check status on entry
      IF( STATUS .NE. SAI__OK ) RETURN

*  Ensure the flag in common is clear to begin with.
      ADDPLT = .FALSE.

*  The device type follows the last "/".
      CALL CHR_LASTO( DEVNAM, '/', ISEP )
      IF( ISEP .NE. 0 ) THEN
         CALL AGP1_ACTYP( DEVNAM( ISEP + 1 : ), BASE, ADDPLT )
         IF( ADDPLT ) DEVNAM( ISEP + 1 : ) = BASE
      END IF

      END
