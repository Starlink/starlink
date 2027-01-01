************************************************************************

      SUBROUTINE AGI_NBASE ( STATUS )

*+
*  Name:
*     AGI_NBASE
*
*  Purpose:
*     Start again with a base picture of the size that the device has now
*
*  Invocation:
*     CALL AGI_NBASE( STATUS )
*
*  Description:
*     Delete all the pictures on the current device, and create a new base
*     picture that covers the display surface as it is now. An application
*     that gives a device a page of another size calls this routine after
*     that. Without it the next application that opens the device deletes
*     all the pictures, and sends a message to the user that the size of
*     the display has changed.
*
*     This routine will only execute if the current picture is the base
*     picture, otherwise no action is taken. All picture identifiers
*     associated with this device are released except for the current one,
*     which is that of the new base picture. AGI_PDEL does the same but
*     keeps the size of the base picture.
*
*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status.
*
*  Notes:
*     -  If a device is open in PGPLOT it has to be the current one, as it
*     is the one whose size is found.
*     -  All pictures stay if the size of the device cannot be found.
*
*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.
*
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
*
*  Authors:
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}
*
*  History:
*     30-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}
*-

*  Type Definitions :
      IMPLICIT NONE

*  Status :
      INTEGER STATUS
*.

      CALL AGI_1PDEL( .TRUE., STATUS )

      END
