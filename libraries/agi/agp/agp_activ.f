************************************************************************

      SUBROUTINE AGP_ACTIV ( STATUS )

*+
*  Name:
*     AGP_ACTIV
*
*  Purpose:
*     Initialise PGPLOT (native PGPLOT version)
*
*  Invocation:
*     CALL AGP_ACTIV( STATUS )
*
*  Description:
*     Initialise PGPLOT. This has to be called before any other AGP or
*     PGPLOT routines. An error is returned if this or any other
*     graphics interface is active. PGPLOT is not active any more when
*     its device has been closed because the last picture identifier was
*     released, even if AGP_DEACT has not been called.
*
*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status
*
*  Algorithm:
*     Check status on entry.
*     Check that no other graphics packages are active.
*
*
*  Copyright:
*     Copyright (C) 1999 Central Laboratory of the Research Councils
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
*     NE:  Nick Eaton (Durham University)
*     BKM: Brian McIlwrath (Starlink, RAL)
*     TIMJ: Tim Jenness
*
*  History:
*     Aug 1988 (NE):
*        Original version
*     Jun 1990 (NE):
*        Test graphics package flags
*     Apr 1991 (NE):
*        See if this package is already open
*     Dec 1999 (BKM):
*        Revise logic for native PGPLOT
*     28-DEC-2026 (TIMJ):
*        Do not give an error if AGI has closed the device

*-
*  Type Definitions :
      IMPLICIT NONE

*  Global constants :
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

*  Global variables :
      INCLUDE 'agi_idips'
      INCLUDE 'agi_eps'

*  Status :
      INTEGER STATUS
*.

*   Check status on entry
      IF ( STATUS .EQ. SAI__OK ) THEN

*   Check graphics package flags. That of PGPLOT stays set if a program
*   releases its last picture without a call of AGP_DEACT
         IF ( ( CPGPON .AND. .NOT. AGPCLS ) .OR. CIDION .OR.
     :        CGKSON ) THEN
            STATUS = AGI__GRPON
            CALL ERR_REP( 'AGP_ACTIV_GRPON', 'Graphics package in use',
     :                    STATUS )
         ELSE

*   Indicate that PGPLOT is now active
            CPGPON = .TRUE.
            AGPCLS = .FALSE.
         ENDIF

      ENDIF

      END

