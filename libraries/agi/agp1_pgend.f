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
*     error is reported, unless there is one already. What there is of a
*     plot for an accumulating PostScript device is removed then, as it
*     cannot be merged with the old file.
*
*     Nothing is reported if PGPLOT is closed already, so that there is
*     one report for each plot.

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
      INCLUDE 'ERR_PAR'

*  Global Variables:
      INCLUDE 'agi_eps'

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER REASON*(ERR__SZMSG)
      CHARACTER STATE*6
      INTEGER LENGTH
*.

*  Close PGPLOT without checking the status. No device adds to a PDF or
*  SVG file from now on.
      CALL PGQINF( 'STATE', STATE, LENGTH )
      CALL PGEND
      ADDPLT = .FALSE.

*  Ask Giza for the first file that could not be written, and the
*  reason. PGPLOT does not know this item and returns a question mark.
      IF( STATE .NE. 'CLOSED' ) THEN
         CALL PGQINF( 'WRITE ERROR', REASON, LENGTH )
         IF( LENGTH .GT. 0 .AND. REASON .NE. '?' ) THEN

*  Part of a plot cannot be merged with an old EPS file.
            IF( NEWEPS .NE. ' ' ) CALL AGP1_EPSRM( NEWEPS )
            OLDEPS = ' '
            NEWEPS = ' '

            IF( STATUS .EQ. SAI__OK ) THEN
               STATUS = SAI__ERROR
               CALL MSG_SETC( 'REASON', REASON )
               CALL ERR_REP( 'AGP1_PGEND_WRITE', 'The plot could not '//
     :                       'be written: ^REASON', STATUS )
            END IF
         END IF
      END IF

      END
