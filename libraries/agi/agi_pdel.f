************************************************************************

      SUBROUTINE AGI_PDEL ( STATUS )

*+
*  Name:
*     AGI_PDEL
*
*  Purpose:
*     Delete all the pictures on the current device
*
*  Invocation:
*     CALL AGI_PDEL( STATUS )
*
*  Description:
*     Delete all the pictures (except the base picture) on the current
*     device. This routine will only execute if the current picture is
*     the base picture, otherwise no action is taken. All picture
*     identifiers associated with this device are released except for
*     the current one. The base picture keeps its size, also if the
*     device has another size now, for which there is AGI_NBASE.
*
*  Arguments:
*     STATUS = INTEGER (Given and returned)
*        The global status.
*
*  Copyright:
*     Copyright (C) 1988, 1989, 1990, 1992, 1993 Science & Engineering Research Council.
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
*        Original version.
*     Jul 1989 (NE):
*         Read database locator from common block
*     Dec 1989 (NE):
*         Added label structure and CIDIID
*     Jun 1990 (NE):
*         Added MEMID parameter
*     Aug 1990 (NE):
*         Added number of pictures
*     Oct 1990 (NE):
*         Release picture identifiers
*     Nov 1990 (NE):
*         Copy any parameter name
*     Mar 1992 (NE):
*         Use AGI__SZPAR to define parameter string length
*     Jan 1993 (NE):
*         Update the header block
*     30-DEC-2026 (TIMJ):
*         Use AGI_1PDEL.
*-
*  Type Definitions :
      IMPLICIT NONE

*  Status :
      INTEGER STATUS
*.

      CALL AGI_1PDEL( .FALSE., STATUS )

      END
