      SUBROUTINE PAM_DEV( STATUS )
*+
*  Name:
*     PAM_DEV

*  Purpose:
*     Asks for the graphics device.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL PAM_DEV( STATUS )

*  Description:
*     This routine gets a value for parameter DEVICE, so that a task can
*     ask for the device together with its other parameters. PAM_PLOT
*     opens it later, and then does not ask again, except if there is no
*     device of the name.
*
*     PAR_GET0C cannot be used for this, because the parameter has the
*     type DEVICE and KAPPA stores it as the name of an object.

*  Environment Parameters:
*     DEVICE = DEVICE (Read)
*        The graphics device.

*  Arguments:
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

*  Status:
      INTEGER STATUS             ! Global status

*  Local Variables:
      CHARACTER NAME*256         ! Name that the user gave
      INTEGER IPAR               ! Number of the parameter

*.

*  Check the inherited status.
      IF ( STATUS .NE. SAI__OK ) RETURN

      CALL SUBPAR_FINDPAR( 'DEVICE', IPAR, STATUS )
      CALL SUBPAR_GETNAME( IPAR, NAME, STATUS )
      IF( STATUS .EQ. PAR__NULL ) THEN
         CALL ERR_REP( 'PAM_DEV_NULL', 'Parameter DEVICE is null '//
     :                 '(!), but the plot needs a graphics device.',
     :                 STATUS )
      END IF

      END
