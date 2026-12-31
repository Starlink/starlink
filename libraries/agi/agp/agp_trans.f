      SUBROUTINE AGP_TRANS( DEVICE, SPEC, STATUS )
*+
*  Name:
*     AGP_TRANS

*  Purpose:
*     Find the PGPLOT specification for the name of a graphics device.

*  Invocation:
*     CALL AGP_TRANS( DEVICE, SPEC, STATUS )

*  Description:
*     This routine lets an application that calls PGBEG or PGOPEN
*     itself, and does not use the AGI database, accept the same device
*     names as all other applications.
*
*     The name can be a Starlink name such as "xwindows" or
*     "ps_l;plot.ps", or a PGPLOT specification such as "plot.ps/PS". It
*     can also be the name of an environment variable that holds either.
*
*     If the name is a question mark, the available devices are listed
*     and an error is reported, so that the application asks again.

*  Arguments:
*     DEVICE = CHARACTER * ( * ) (Given)
*        The name of the graphics device.
*     SPEC = CHARACTER * ( * ) (Returned)
*        The PGPLOT device specification. Blank if an error is reported.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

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

*  Arguments Returned:
      CHARACTER SPEC*(*)

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER AGINAM*20        ! AGI name of the device, not used
*.

*  Check the inherited status.
      SPEC = ' '
      IF( STATUS .NE. SAI__OK ) RETURN

      CALL AGP1_TRANS( ' ', DEVICE, SPEC, AGINAM, STATUS )

      END
