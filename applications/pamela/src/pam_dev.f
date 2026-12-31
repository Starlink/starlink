      SUBROUTINE PAM_DEV( DEVICE, STATUS )
*+
*  Name:
*     PAM_DEV

*  Purpose:
*     Asks for the graphics device.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_DEV( DEVICE, STATUS )

*  Description:
*     This routine gets a value for parameter DEVICE, so that a task can
*     ask for the device together with its other parameters and open it
*     later. The device can have the name that KAPPA uses, such as
*     "pdf_l", or that of PGPLOT, such as "plot.pdf/pdf". If there is no
*     device of the name, the error is shown and the user is asked
*     again.
*
*     PAR_GET0C cannot be used for this, because the parameter has the
*     type DEVICE and KAPPA stores it as the name of an object.

*  Environment Parameters:
*     DEVICE = DEVICE (Read)
*        The graphics device.

*  Arguments:
*     DEVICE = CHARACTER * ( * ) (Returned)
*        The name of the device for PGOPEN. A task that calls PAM_PLOT
*        does not need it.
*     STATUS = INTEGER (Given and Returned)
*        The global status. It is an error if the value is null (!).

*  Copyright:
*     Copyright (C) 2026 Science & Technology Facilities Council.
*     All Rights Reserved.

*  Licence:
*     This program is free software; you can redistribute it and/or
*     modify it under the terms of the GNU General Public License as
*     published by the Free Software Foundation; either Version 2 of
*     the License, or (at your option) any later version.
*
*     This program is distributed in the hope that it will be
*     useful, but WITHOUT ANY WARRANTY; without even the implied
*     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
*     PURPOSE.  See the GNU General Public License for more details.
*
*     You should have received a copy of the GNU General Public License
*     along with this program; if not, write to the Free Software
*     Foundation, Inc., 51, Franklin Street, Fifth Floor, Boston, MA
*     02110-1301, USA.

*  Authors:
*     TIMJ: Tim Jenness
*     {enter_new_authors_here}

*  History:
*     31-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Global Constants:
      INCLUDE 'SAE_PAR'          ! Standard SAE constants
      INCLUDE 'PAR_ERR'          ! PAR error constants

*  Arguments Returned:
      CHARACTER DEVICE*(*)

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER AGINAM*32        ! Name of the device in the database
      CHARACTER NAME*256         ! Name that the user gave
      INTEGER IPAR               ! Number of the parameter
      LOGICAL FOUND              ! There is such a device

*.

*  Initialise the returned value.
      DEVICE = ' '

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Ask until the user gives the name of a device, or no name. Without a
*  user the second question sets the status to PAR__NOUSR.
      CALL SUBPAR_FINDPAR( 'DEVICE', IPAR, STATUS )
      FOUND = .FALSE.
      DO WHILE( .NOT. FOUND .AND. STATUS .EQ. SAI__OK )
         CALL SUBPAR_GETNAME( IPAR, NAME, STATUS )
         IF( STATUS .EQ. SAI__OK ) THEN
            CALL AGP1_TRANS( 'DEVICE', NAME, DEVICE, AGINAM, STATUS )
            IF( STATUS .EQ. SAI__OK ) THEN
               FOUND = .TRUE.

*  SUBPAR_GETNAME has kept the name as the current value of the task,
*  which is suggested in the next question. Replace it with a blank.
            ELSE
               CALL ERR_FLUSH( STATUS )
               CALL PAR_CANCL( 'DEVICE', STATUS )
               CALL SUBPAR_CURSAV( IPAR, ' ', STATUS )
            END IF

         ELSE IF( STATUS .EQ. PAR__NULL ) THEN
            CALL ERR_REP( 'PAM_DEV_NULL', 'Parameter DEVICE is null '//
     :                    '(!), but the plot needs a graphics device.',
     :                    STATUS )
         END IF
      END DO

      END
