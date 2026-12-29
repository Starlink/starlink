      SUBROUTINE AGP1_CLOSE( STATUS )
*+
*  Name:
*     AGP1_CLOSE

*  Purpose:
*     Close the device that AGP has opened.

*  Invocation:
*     CALL AGP1_CLOSE( STATUS )

*  Description:
*     This routine is for the end of an application, when the last AGI
*     picture is released. It closes the device that AGP opened, so that
*     the next application in the same process cannot draw on it. This
*     is done whatever the value of status. Devices that the application
*     has opened itself stay open, and the same one stays selected. Such
*     a device cannot be told from that of AGP if the application has
*     closed that and opened the same file again.
*
*     The plot of an accumulating PostScript device is then added to
*     those in the old file, even if the application has closed the
*     device itself. This is not done if there is an error on entry: the
*     old file stays as it is, and what there is of the plot is removed.
*     Such a plot stays in its temporary file if AGP_DEACT has closed
*     the device before.
*
*     An error is reported if the plot could not be written, unless
*     there is one already. This is so too if the application has closed
*     the device itself, but not if it has opened another one after
*     that, as PGPLOT then forgets the error.
*
*     AGI_END and AGI_CANCL call AGI_ANNUL, and so this routine, with a
*     good status whatever that of the application is. After an error,
*     they add the plot to the old file nevertheless, and a plot that
*     could not be written is reported in addition to the error.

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
      CHARACTER DEVICE*( LEN( AGPDEV ) )
      CHARACTER STATE*6
      INTEGER ID
      INTEGER LENGTH
      INTEGER SELID
      LOGICAL OTHER
      LOGICAL SAME
*.

      IF( AGPOPN ) THEN

*  Note which device is selected, and whether it is open. Then select
*  that of AGP.
         CALL PGQID( SELID )
         CALL PGQINF( 'STATE', STATE, LENGTH )
         OTHER = STATE .NE. 'CLOSED'
         IF( SELID .NE. AGPID ) CALL PGSLCT( AGPID )

*  The application can have closed it, and the identifier may now be
*  that of a device which the application has opened.
         CALL PGQID( ID )
         CALL PGQINF( 'STATE', STATE, LENGTH )
         CALL PGQINF( 'DEV/TYPE', DEVICE, LENGTH )
         SAME = ID .EQ. AGPID .AND. STATE .NE. 'CLOSED' .AND.
     :          DEVICE .EQ. AGPDEV
         IF( SAME ) THEN
            CALL PGCLOS
            IF( SELID .EQ. AGPID ) OTHER = .FALSE.
         END IF

*  See if the plot could be written, whoever has closed the device.
*  PGPLOT had no error of an earlier plot when AGP opened it.
         CALL AGP1_WRERR( STATUS )

*  Select the device of the application again, if there is one.
         IF( OTHER .AND. SELID .NE. AGPID ) CALL PGSLCT( SELID )
         AGPOPN = .FALSE.
         ADDPLT = .FALSE.

*  Another application can call AGP_ACTIV now, unless this one has
*  replaced the device of AGP by its own, and that is still open.
         AGPCLS = SAME .OR. .NOT. OTHER

*  After an error, the plot of an accumulating PostScript device is not
*  added to the old file.
         IF( STATUS .NE. SAI__OK .AND. NEWEPS .NE. ' ' ) THEN
            CALL AGP1_EPSRM( NEWEPS )
            OLDEPS = ' '
            NEWEPS = ' '
         END IF
      END IF

*  Do any required merging of output EPS files.
      CALL AGP1_EPSMG( STATUS )

      END
