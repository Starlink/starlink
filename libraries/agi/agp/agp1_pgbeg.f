      SUBROUTINE AGP1_PGBEG( PARAM, WKNAME, STATUS )
*+
*  Name:
*     AGP1_PGBEG
*
*  Purpose:
*     Ensure PGPLOT is open for plotting on the specified device.
*
*  Invocation:
*     CALL AGP1_PGBEG( PARAM, WKNAME, STATUS )
*
*  Description:
*     This routine does nothing if PGPLOT is already active.

*  Arguments:
*     PARAM = CHARACTER * ( * ) (Given)
*        Parameter name associated with the graphics device. May be
*        blank. Only used for error messages.
*     WKNAME = CHARACTER * ( * ) (Given)
*        Workstation name
*     STATUS = INTEGER (Given and Returned)
*        The global status
*
*  Copyright:
*     Copyright (C) 2001 Central Laboratory of the Research Councils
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

*  Authors:
*     DSB: David S. Berry (STARLINK)
*     TIMJ: Tim Jenness
*
*  History:
*     1-NOV-2001 (DSB):
*        Original version
*     14-JAN-2013 (DSB):
*        Release the error context.
*     20-MAR-2013 (DSB):
*        Added merging of EPS output files.
*     27-DEC-2026 (TIMJ):
*        Allow the longest device name that AGP1_TRANS returns, and do
*        not open the device if its name is not usable.
*     28-DEC-2026 (TIMJ):
*        Add accumulating PDF and SVG devices, and let the others
*        replace their file. Remember which device was opened.
*     29-DEC-2026 (TIMJ):
*        Say what to use if a window cannot be opened.
*     31-DEC-2026 (TIMJ):
*        Know the AGI names of all windows.
*-

*  Type Definitions :
      IMPLICIT NONE

*  Global constants :
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGP_CONST'
      INCLUDE 'AGI_ERR'
      INCLUDE 'AGI_PAR'

*  Global Variables :
      INCLUDE 'AGP_COM'
      INCLUDE 'agi_eps'

*  Arguments Given :
      CHARACTER PARAM*(*)
      CHARACTER WKNAME*(*)

*  Status :
      INTEGER STATUS

*  Local Constants :
      CHARACTER APPOPT*7
      PARAMETER ( APPOPT = '/APPEND' )

*  External References :
      EXTERNAL AGP1_INIT
      LOGICAL AGP1_WINDW
      LOGICAL AGP1_WNOWN

*  Local variables :
      INTEGER PGBEG
      INTEGER CF, CL, I, ISEP, LENSTR, ISTAT
      CHARACTER BASE*(AGP__SZPTY)
      CHARACTER DEVNAM*(AGP__SZUSP+LEN(AGI__APSPX)+LEN(APPOPT))
      CHARACTER STRING*40
      CHARACTER AGINAM*(AGP__SZANM)
      LOGICAL PSEUDO, WINDOW
*.

*  Check inherited status.
      IF( STATUS .NE. SAI__OK ) RETURN

*  Do nothing if PGPLOT is already open
      CALL PGQINF( 'STATE', STRING, LENSTR )
      IF( STRING( :LENSTR ) .EQ. 'CLOSED' ) THEN

*  Indicate no device is currently opened.
         AGP_CRAWN = ' '
         AGPOPN = .FALSE.
         ADDPLT = .FALSE.

*  Find the native PGPLOT device specification for the supplied
*  workstation name. Leave room for the prefix that AGP1_EPSCH adds to
*  the file name and for the option that is added below.
         DEVNAM = ' '
         CALL AGP1_TRANS( PARAM, WKNAME, DEVNAM( : AGP__SZUSP ),
     :                    AGINAM, STATUS )

*  Set flags in common to indicate if postscript files need to
*  be merged when the device is closed.
         CALL AGP1_EPSCH( DEVNAM, STATUS )

*  Set a flag in common to indicate if the device adds to the plot in a
*  PDF or SVG file, and get the name that PGPLOT has for the device.
         CALL AGP1_ACCUM( DEVNAM, STATUS )
         IF( STATUS .NE. SAI__OK ) GO TO 999

*   Mark a new error context to trap errors from PGBEG
         CALL ERR_MARK

*   Append the /APPEND option to the device name, to prevent the screen
*   clearing. A PDF or SVG device with this option adds to the plot in
*   its file, so leave it out if the device should replace the file.
         CALL CHR_FANDL( DEVNAM, CF, CL )
         CALL CHR_LASTO( DEVNAM, '/', ISEP )
         CALL AGP1_ACTYP( DEVNAM( ISEP + 1 : ), BASE, PSEUDO )
         IF( BASE .EQ. ' ' .OR. ADDPLT ) THEN
            CALL CHR_APPND( APPOPT, DEVNAM, CL )
         END IF

*   Now open the device for PGPLOT
         ISTAT = PGBEG( 0, DEVNAM( : CL ), 1, 1 )

*   Annul any errors caused by the /APPEND option in PGBEG.
*   Devices that cannot support /APPEND report an error but continue.
         IF ( ISTAT .EQ. 1 ) THEN
            CALL ERR_STAT( STATUS )
            IF ( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )

*  Success... save the AGI name of the currently opened PGPLOT device,
*  and note in common which device AGP1_CLOSE has to close.
            AGP_CRAWN = AGINAM
            AGPOPN = .TRUE.
            CALL PGQID( AGPID )
            CALL PGQINF( 'DEV/TYPE', AGPDEV, LENSTR )

         ELSE

*  There is no plot to add to an old file.
            ADDPLT = .FALSE.
            OLDEPS = ' '
            NEWEPS = ' '
            STATUS = AGI__WKNOP
            CALL ERR_REP( 'AGP1_PGBEG_WKNOP',
     :                    'Problems opening workstation', STATUS )

*  A window needs a screen. No other device has the AGI name of one.
            WINDOW = AGP1_WNOWN( AGINAM )
            DO I = 1, AGP__NDEV
               IF( AGP_ANM( I ) .EQ. AGINAM ) WINDOW = AGP1_WINDW( I )
            END DO
            IF( WINDOW ) THEN
               CALL MSG_SETC( 'DEV', WKNAME )
               CALL ERR_REP( 'AGP1_PGBEG_WINDW', 'Graphics device '//
     :                       '''^DEV'' is a window. Use ''png'', or '//
     :                       'a PDF device such as ''pdf_l'', which '//
     :                       'need none.', STATUS )
            END IF
         END IF

*   Release the error context.
         CALL ERR_RLSE

      END IF

 999  CONTINUE

      END
