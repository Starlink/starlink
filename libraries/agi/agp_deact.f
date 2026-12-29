************************************************************************

      SUBROUTINE AGP_DEACT ( STATUS )

*+
*  Name:
*     AGP_DEACT
*
*  Purpose:
*     Close down PGPLOT
*
*  Invocation:
*     CALL AGP_DEACT( STATUS )
*
*  Description:
*     Close down PGPLOT whatever the value of status. This should be
*     called after all AGP and PGPLOT routines. An error is returned if
*     the plot could not be written to its file, for example because the
*     disk is full. If the device adds to the plots in a file, those that
*     are there already are kept.
*
*  Arguments:
*     STATUS = INTEGER (Given and Returned)
*        The global status
*
*  Algorithm:
*     Close down PGPLOT.
*     Clear the PGPLOT active flag.
*     If the plot could not be written then
*        Remove what there is of it for an accumulating device.
*        Report an error if there is none already.
*     Else
*        Add the plot to those in the file of an accumulating device.
*     Endif
*
*  Copyright:
*     Copyright (C) 1988, 1990, 1991 Science & Engineering Research Council.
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
*     NE: Nick Eaton (Durham University)
*     TIMJ: Tim Jenness
*
*  History:
*     Aug 1988 (NE):
*        Original version
*     Jun 1990 (NE):
*        Reset graphics package flag
*     Apr 1991 (NE):
*        Return error if interface is not active
*     27-DEC-2026 (TIMJ):
*        Return error if the plot could not be written
*     28-DEC-2026 (TIMJ):
*        Use AGP1_PGEND
*-
*  Type Definitions :
      IMPLICIT NONE

*  Global constants :
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

*  Global variables :
      INCLUDE 'agi_idips'

*  Status :
      INTEGER STATUS
*.

*   Signal an error if the interface is not active
      IF ( .NOT. CPGPON ) THEN
         STATUS = AGI__GRPNA
         CALL ERR_REP( 'AGP_DEACT_GRPNA', 'Graphics package not active',
     :                 STATUS )
         GOTO 99
      ENDIF

*   Without checking status close down PGPLOT
      CALL AGP1_PGEND( STATUS )

*   Reset the graphics package flag
      CPGPON = .FALSE.

*   Do any required merging of output EPS files.
      CALL AGP1_EPSMG( STATUS )

  99  CONTINUE

      END

