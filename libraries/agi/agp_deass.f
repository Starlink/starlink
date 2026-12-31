************************************************************************

      SUBROUTINE AGP_DEASS ( PARAM, PARCAN, STATUS )

*+
*  Name:
*     AGP_DEASS
*
*  Purpose:
*     Deassociate a device from AGI and PGPLOT.
*
*  Invocation:
*     CALL AGP_DEASS( PARAM, PARCAN, STATUS )
*
*  Description:
*     This is a wrap-up routine to deassociate a device from the AGI
*     database and to close down PGPLOT. The picture current when
*     AGP_ASSOC was called is reinstated. This routine calls AGP_DEACT,
*     AGI_END and either AGI_CANCL or AGI_ANNUL. This routine is
*     executed regardless of the given value of status.
*
*     It is not an error if PGPLOT is not active, or if there is no
*     context to end, as may be so if AGP_ASSOC failed. Any other error,
*     such as that of a plot that could not be written, is returned if
*     the given status is good. A bad status is returned as it was given,
*     also if there is no error report for it, as when the value of the
*     parameter is null.
*
*  Arguments:
*     PARAM = CHARACTER*(*) (Given)
*        The name of the ADAM parameter associated with the device.
*     PARCAN = LOGICAL (Given)
*        If true the parameter given by PARAM is cancelled, otherwise
*        it is annulled.
*     STATUS = INTEGER (Given and Returned)
*        The global status.
*
*  Algorithm:
*     Start a new error context with a good status.
*     Do each of these steps in an error environment of its own, so that
*     all are done and the first error is returned.
*     Deactivate the PGPLOT interface.
*     Annul the error if it was not active.
*     End the AGI context.
*     Annul the error if there was none.
*     If PARCAN is true then
*        Cancel the AGI device parameter.
*     Else
*        Annul the current picture identifier.
*     Endif
*     If the given status was bad then
*        Annul any error and return the given status.
*     Endif
*
*  Copyright:
*     Copyright (C) 1992 Science & Engineering Research Council.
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
*      7-JUL-1992 (NE):
*        Original version.
*     27-DEC-2026 (TIMJ):
*        Return the errors of AGP_DEACT and AGI_END, apart from those that
*        mean that there was nothing to close.
*     30-DEC-2026 (TIMJ):
*        Do not report an error about a bad status without a report.
*-

*  Type Definitions :
      IMPLICIT NONE

*  Global constants :
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'AGI_ERR'

*  Arguments Given :
      CHARACTER * ( * ) PARAM
      LOGICAL PARCAN

*  Status :
      INTEGER STATUS

*  Local variables :
      INTEGER ISTAT
      INTEGER PICID
*.

*  Do everything in an error context of its own that starts without an
*  error. ERR_BEGIN cannot have the given status, as it reports an error
*  if there is no report for that.
      ISTAT = STATUS
      CALL ERR_MARK
      STATUS = SAI__OK

*  Deactivate PGPLOT and close the workstation. An error results if the
*  workstation was not activated, which is of no interest here. Others
*  say that the plot could not be written.
      CALL ERR_BEGIN( STATUS )
      CALL AGP_DEACT( STATUS )
      IF ( STATUS .EQ. AGI__GRPNA ) CALL ERR_ANNUL( STATUS )
      CALL ERR_END( STATUS )

*  Close the AGI context and reinstate the input current picture. An
*  error results if AGP_ASSOC did not start a context, which is of no
*  interest either.
      CALL ERR_BEGIN( STATUS )
      CALL AGI_END( -1, STATUS )
      IF ( STATUS .EQ. AGI__BDNST ) CALL ERR_ANNUL( STATUS )
      CALL ERR_END( STATUS )

*  Close the AGI database.  Record the name of the workstation only
*  if it was used successfully.
      CALL ERR_BEGIN( STATUS )
      IF ( PARCAN ) THEN
         CALL AGI_CANCL( PARAM, STATUS )

*  Inquire the input picture identifier so that it may be annulled
*  and the database closed.
      ELSE
         CALL AGI_ICURP( PICID, STATUS )
         CALL AGI_ANNUL( PICID, STATUS )
      END IF
      CALL ERR_END( STATUS )

*  An error that happened before takes precedence over those from the
*  above.
      IF ( ISTAT .NE. SAI__OK ) THEN
         IF ( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
         STATUS = ISTAT
      END IF
      CALL ERR_RLSE

      END

