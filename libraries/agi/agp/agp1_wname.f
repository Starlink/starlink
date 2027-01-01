      SUBROUTINE AGP1_WNAME( PTYPE, PFILE, AGINAM )
*+
*  Name:
*     AGP1_WNAME

*  Purpose:
*     Gets the AGI workstation name of a window from the name that it has.

*  Invocation:
*     CALL AGP1_WNAME( PTYPE, PFILE, AGINAM )

*  Description:
*     Each window has pictures of its own in the AGI database, and so needs
*     an AGI workstation name of its own. If one of the devices in the AGP
*     common blocks is the window, this is the name of that device. For any
*     other window it is

*     - "AGI_W_" and the name of the window, such as AGI_W_MAP7, if that is
*     possible in an HDS name without loss. The name of the window then has
*     up to nine characters, and these are lower case letters, digits and
*     underscores.
*
*     - "AGI_W" and a code of ten digits and letters for any other name, as
*     HDS has no room for a longer name, and no difference between "Map7"
*     and "map7". The code is a hash of the name.
*
*     AGINAM is not changed if the device is not a window, or if its name is
*     blank.

*  Arguments:
*     PTYPE = CHARACTER * ( * ) (Given)
*        The PGPLOT device type, in upper case.
*     PFILE = CHARACTER * ( * ) (Given)
*        The PGPLOT file name, which is that of the window.
*     AGINAM = CHARACTER * ( * ) (Given and Returned)
*        The AGI workstation name.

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
*     31-DEC-2026 (TIMJ):
*        Original version.
*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'AGP_CONST'

*  Global Variables:
      INCLUDE 'AGP_COM'

*  Arguments Given:
      CHARACTER PTYPE*(*)
      CHARACTER PFILE*(*)

*  Arguments Given and Returned:
      CHARACTER AGINAM*(*)

*  External References:
      EXTERNAL AGP1_INIT          ! Initializes AGP common blocks
      INTEGER CHR_LEN             ! Used length of a string
      LOGICAL AGP1_WINDW          ! Is a device a window?

*  Local Constants:
      CHARACTER SAFE*37           ! Characters that HDS keeps
      PARAMETER ( SAFE = 'abcdefghijklmnopqrstuvwxyz0123456789_' )
      CHARACTER DIGITS*36         ! Digits of the code
      PARAMETER ( DIGITS = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ' )
      INTEGER MXSAFE              ! Longest name that is not coded
      PARAMETER ( MXSAFE = 9 )
      INTEGER NDIG                ! Digits for each half of the code
      PARAMETER ( NDIG = 5 )

*  Local Variables:
      CHARACTER WINDOW*(AGP__SZPFN)! Name of the window of a known device
      INTEGER HASH                ! Half of the hash value
      INTEGER I                   ! Loop count
      INTEGER J                   ! Loop count
      INTEGER L                   ! Used length of the name
      INTEGER MODULO( 2 )         ! Number of values of each half
      INTEGER MULT( 2 )           ! Multiplier for each half
      LOGICAL CODE                ! Is a code needed?

*  Local Data:
*  Two primes and multipliers for which a product has room in an INTEGER.
      DATA MODULO / 8388593, 8388587 /, MULT / 251, 241 /
*.

      IF( PFILE .EQ. ' ' ) RETURN
      IF( PTYPE .NE. 'GWM' .AND. PTYPE .NE. 'XSERVE' ) RETURN

*  See if it is the window of a known device. The table has no name for
*  that of /XSERVE, which is "xserve".
      DO I = 1, AGP__NDEV
         IF( AGP1_WINDW( I ) ) THEN
            WINDOW = AGP_PFN( I )
            IF( WINDOW .EQ. ' ' ) WINDOW = 'xserve'
            IF( PFILE .EQ. WINDOW ) THEN
               AGINAM = AGP_ANM( I )
               RETURN
            END IF
         END IF
      END DO

*  See if the name can be used as it is.
      L = CHR_LEN( PFILE )
      CODE = L .GT. MXSAFE
      DO I = 1, L
         IF( INDEX( SAFE, PFILE( I : I ) ) .EQ. 0 ) CODE = .TRUE.
      END DO

      IF( .NOT. CODE ) THEN
         AGINAM = 'AGI_W_' // PFILE( : L )
         CALL CHR_UCASE( AGINAM )

*  Otherwise get each half of the code.
      ELSE
         AGINAM = 'AGI_W'
         DO J = 1, 2
            HASH = 0
            DO I = 1, L
               HASH = MOD( HASH * MULT( J ) + ICHAR( PFILE( I : I ) ),
     :                     MODULO( J ) )
            END DO
            DO I = NDIG, 1, -1
               AGINAM( 5 + ( J - 1 ) * NDIG + I :
     :                 5 + ( J - 1 ) * NDIG + I ) =
     :              DIGITS( MOD( HASH, 36 ) + 1 : MOD( HASH, 36 ) + 1 )
               HASH = HASH / 36
            END DO
         END DO
      END IF

      END
