      SUBROUTINE GDSET( STATUS )
*+
*  Name:
*     GDSET

*  Purpose:
*     Selects a current graphics device.

*  Language:
*     Starlink Fortran 77

*  Type of Module:
*     ADAM A-task

*  Invocation:
*     CALL GDSET( STATUS )

*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status.

*  Description:
*     This application selects a current graphics device.  This device
*     will be used for all applications requiring an image-display
*     until changed explicitly.

*  Usage:
*     gdset device

*  ADAM Parameters:
*     DEVICE = DEVICE (Read)
*        The graphics device to become the current graphics device.

*  Examples:
*     gdset xwindows
*        Makes the xwindows device the current graphics device.

*  Copyright:
*     Copyright (C) 1991 Science & Engineering Research Council.
*     Copyright (C) 2001, 2004 Central Laboratory of the Research
*     Councils. All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful, but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE. See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51 Franklin Street,Fifth Floor, Boston, MA
*     02110-1301, USA

*  Authors:
*     MJC: Malcolm J. Currie  (STARLINK)
*     DSB: David Berry (STARLINK)
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     1991 June 27 (MJC):
*        Original version.
*     1991 October 17 (MJC):
*        Added an AGI_ANNUL to ensure that the global parameter is
*        updated every invocation.
*     5-DEC-2001 (DSB):
*        Report output file when using PS devices.
*     2004 September 3 (TIMJ):
*        Use CNF_PVAL
*     21-MAR-2013 (DSB):
*        Report output file when using PS devices.
*     27-DEC-2026 (TIMJ):
*        Report the whole name of an output file in another directory,
*        and report the output file of every device that writes one.
*     28-DEC-2026 (TIMJ):
*        Use AGP_ACCUM to find out if plots are added to the file.
*     31-DEC-2026 (TIMJ):
*        Report that the null device draws nothing.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE            ! No implicit typing allowed

*  Global Constants:
      INCLUDE  'SAE_PAR'       ! Global SSE definitions
      INCLUDE  'AGI_PAR'       ! AGI constants

*  Status:
      INTEGER STATUS

*  Local Variables:
      CHARACTER FILE*300      ! Name of the file without its prefix
      CHARACTER STRING*300    ! PGPLOT information
      CHARACTER TYPE*20       ! PGPLOT device type
      INTEGER IDIR            ! Index of last "/" in the file name
      INTEGER LENSTR          ! Used length of STRING or TYPE
      INTEGER LPX             ! Length of AGI__APSPX string
      INTEGER PICID           ! AGI input picture identifier
      LOGICAL ACCUM           ! Does the device add plots to its file?
*.

*  Check the inherited status on entry.
      IF( STATUS .NE. SAI__OK ) RETURN

*  Open the AGI workstation to read the device.
      CALL AGI_ASSOC( 'DEVICE', 'READ', PICID, STATUS )

*  If a device that writes a file has been opened, tell the user the name
*  of the output file, and tell them whether this file will be
*  over-writen or appended to by each subsequent plot. An "accumulating"
*  PS device has a PGPLOT file name that, after any directory, starts
*  with the string given by AGI__APSPX. Its output will be appended to
*  the file *without* the AGI__APSPX prefix. The null device is also a
*  hardcopy device with a file name, but it never writes the file.
      CALL PGQINF( 'STATE', STRING, LENSTR )
      IF( STRING .EQ. 'OPEN' ) THEN

         CALL PGQINF( 'TYPE', TYPE, LENSTR )
         CALL PGQINF( 'HARDCOPY', STRING, LENSTR )
         IF( TYPE .EQ. 'NULL' ) THEN
            CALL MSG_BLANK( STATUS )
            CALL MSG_OUT( ' ', 'Nothing will be drawn by default, '//
     :                    'and no file will be written.', STATUS )
            CALL MSG_BLANK( STATUS )

         ELSE IF( STRING .EQ. 'YES' ) THEN

            CALL PGQINF( 'FILE', STRING, LENSTR )
            IF( STRING .NE. ' ' ) THEN
               CALL MSG_BLANK( STATUS )

               CALL AGP_ACCUM( ACCUM, STATUS )
               IF( ACCUM ) THEN

*  Remove any prefix added by AGI.
                  LPX = LEN( AGI__APSPX )
                  CALL CHR_LASTO( STRING, '/', IDIR )
                  FILE = STRING( IDIR + 1 : )
                  IF( FILE( : LPX ) .EQ. AGI__APSPX ) THEN
                     STRING( IDIR + 1 : ) = FILE( LPX + 1 : )
                  END IF

                  CALL MSG_SETC( 'X', 'Each subsequent plot will be '//
     :                           'appended to any existing file with '//
     :                           'this name.' )
               ELSE
                  CALL MSG_SETC( 'X', 'Each subsequent plot will '//
     :                           'overwrite any existing file with '//
     :                           'this name.' )
               END IF

               CALL MSG_SETC( 'F', STRING )
               CALL MSG_OUT( ' ', 'All output will go to file ^F by '//
     :                       'default. ^X ', STATUS )
               CALL MSG_BLANK( STATUS )
            END IF

         END IF

      END IF

*  Annul the workstation.
      CALL AGI_ANNUL( PICID, STATUS )

*  Issue a context message if an error has occurred.
      IF( STATUS .NE. SAI__OK ) THEN
         CALL ERR_REP( 'GDSET_ERR', 'GDSET: Error selecting a '//
     :                 'graphics device.', STATUS )
      END IF

      END
