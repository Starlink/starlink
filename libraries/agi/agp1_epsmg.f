      SUBROUTINE AGP1_EPSMG( STATUS )
*+
*  Name:
*     AGP1_EPSMG

*  Purpose:
*     Close an accumulating device, so that its file has the new plot.

*  Invocation:
*     CALL AGP1_EPSMG( STATUS )

*  Description:
*     This routine closes PGPLOT if the device that is in use, or was in
*     use until PGPLOT was closed, is an accumulating one. It does
*     nothing for any other device.
*
*     PGPLOT itself adds the new plot to a PDF or SVG file when it is
*     closed. This is done whatever the value of status, so that the
*     next application in the same process cannot draw on this file.
*
*     For an accumulating postscript device, the file holding the new
*     postscript output is then appended to any existing file holding
*     postscript output from a previous command. This is not done if
*     there is an error on entry.
*
*     An error is reported if the plot could not be written.

*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status

*  Copyright:
*     Copyright (C) 2013 Science & Technology Facilities Council.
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
*     DSB: David Berry (STARLINK)
*     TIMJ: Tim Jenness

*  History:
*     20-MAR-2013 (DSB):
*        Original version.
*     28-DEC-2026 (TIMJ):
*        Close devices that add to a PDF or SVG file, and report a plot
*        that could not be written.
*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'SAE_PAR'

*  Global Variables:
      INCLUDE 'agi_eps'

*  Status:
      INTEGER STATUS

*  Local Variables:
*.

*  Close a device that adds to a PDF or SVG file, whatever the status.
      IF( ADDPLT ) CALL AGP1_PGEND( STATUS )

*  Check status
      IF( STATUS .NE. SAI__OK ) RETURN

*  If both old and new EPS files have been recorded in common, then
*  merge them. First ensure PGPLOT is closed down so that any remaining
*  postscript output is written to the output file.
      IF( OLDEPS .NE. ' ' .AND. NEWEPS .NE. ' ' ) THEN
         CALL AGP1_PGEND( STATUS )
         IF( STATUS .EQ. SAI__OK ) THEN
            CALL AGP1_MERGE( OLDEPS, NEWEPS, CLREPS, STATUS )
         END IF
      END IF

*  Ensure the names are clear in common.
      OLDEPS = ' '
      NEWEPS = ' '

      END
