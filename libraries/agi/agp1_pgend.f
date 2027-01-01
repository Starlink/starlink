      SUBROUTINE AGP1_PGEND( STATUS )
*+
*  Name:
*     AGP1_PGEND

*  Purpose:
*     Close PGPLOT, and report a plot that could not be written.

*  Invocation:
*     CALL AGP1_PGEND( STATUS )

*  Description:
*     Close PGPLOT whatever the value of status. If its plot could not
*     be written to the file, for example because the disk is full, an
*     error is reported, unless there is one already (see AGP1_WRERR).
*
*     Nothing is reported if PGPLOT is closed already, unless the
*     application has closed the device of AGP itself. So there is one
*     report for each plot.

*  Arguments:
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

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER STATE*6
      INTEGER LENGTH
      LOGICAL CLOSES
*.

*  Close PGPLOT without checking the status. No device is open from now
*  on, and none adds to a PDF or SVG file. AGPOPN is still true if the
*  application has closed the device that AGP opened. PGPLOT had no
*  error of an earlier plot when that was opened.
      CALL PGQINF( 'STATE', STATE, LENGTH )
      CLOSES = AGPOPN .OR. STATE .NE. 'CLOSED'
      CALL PGEND
      AGPOPN = .FALSE.
      ADDPLT = .FALSE.

*  See if the plot could be written.
      IF( CLOSES ) CALL AGP1_WRERR( STATUS )

      END
