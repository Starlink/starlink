      SUBROUTINE AGP1_ACTYP( PTYPE, BASE, PSEUDO )
*+
*  Name:
*     AGP1_ACTYP

*  Purpose:
*     Find the PDF or SVG device that a PGPLOT device type stands for.

*  Invocation:
*     CALL AGP1_ACTYP( PTYPE, BASE, PSEUDO )

*  Description:
*     AGP has a pseudo-device for each PDF and SVG device of PGPLOT,
*     which adds to the plot in the file instead of replacing it. This
*     routine says which device of PGPLOT a pseudo-device stands for.

*  Arguments:
*     PTYPE = CHARACTER * ( * ) (Given)
*        A PGPLOT device type in upper case, without a "/".
*     BASE = CHARACTER * ( * ) (Returned)
*        The PDF or SVG device type of PGPLOT that PTYPE stands for.
*        This is PTYPE itself if it is one of those, and blank if PTYPE
*        is neither one of those nor one of the pseudo-devices.
*     PSEUDO = LOGICAL (Returned)
*        .TRUE. if PTYPE is one of the pseudo-devices.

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
      INCLUDE 'agp/AGP_CONST'

*  Arguments Given:
      CHARACTER PTYPE*(*)

*  Arguments Returned:
      CHARACTER BASE*(*)
      LOGICAL PSEUDO

*  Local Constants:
      INTEGER NTYPE               ! Number of pseudo-devices
      PARAMETER ( NTYPE = 4 )

*  Local Variables:
      CHARACTER ADDTYP( NTYPE )*(AGP__SZPTY)! Pseudo-devices
      CHARACTER BASTYP( NTYPE )*(AGP__SZPTY)! What they stand for
      INTEGER I                   ! Loop count

*  Local Data:
      DATA ADDTYP / 'APDF', 'AVPDF', 'ASVG', 'AVSVG' /
      DATA BASTYP / 'PDF', 'VPDF', 'SVG', 'VSVG' /
*.

      BASE = ' '
      PSEUDO = .FALSE.

      DO I = 1, NTYPE
         IF( PTYPE .EQ. ADDTYP( I ) ) THEN
            BASE = BASTYP( I )
            PSEUDO = .TRUE.
         ELSE IF( PTYPE .EQ. BASTYP( I ) ) THEN
            BASE = BASTYP( I )
         END IF
      END DO

      END
