      SUBROUTINE ECH_ORDER_PNTR( BASE, OFFSET, PNTR, STATUS )
*+
*  Name:
*     ECH_ORDER_PNTR

*  Purpose:
*     Get a pointer to the part of a mapped array that holds one order.

*  Invocation:
*     CALL ECH_ORDER_PNTR( BASE, OFFSET, PNTR, STATUS )

*  Description:
*     An INTEGER is too short for an address, and so it holds a pointer
*     that CNF has registered, and that CNF_PVAL turns into the address.
*     Only the start of an array is registered when it is mapped. This
*     routine registers the address at a distance from the start.
*
*     An array has one such pointer at a time. The one that this routine
*     returned before for the same array is released. ECH_ORDER_FREE
*     releases the last one, and has to be called before the array is
*     unmapped. CNF cannot register memory that is later mapped at the
*     same address otherwise.

*  Arguments:
*     BASE = INTEGER (Given)
*        The pointer to the start of the array.
*     OFFSET = INTEGER (Given)
*        The distance from the start of the array, in bytes.
*     PNTR = INTEGER (Returned)
*        The pointer to the place at that distance. It is BASE if OFFSET
*        is zero.
*     STATUS = INTEGER (Given and Returned)
*        The global status.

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
      INCLUDE 'ECH_REPORT.INC'
      INCLUDE 'ECH_ORDER_PNTRS.INC'
      INCLUDE 'CNF_PAR'

*  Arguments Given:
      INTEGER BASE
      INTEGER OFFSET

*  Arguments Returned:
      INTEGER PNTR

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER I
      LOGICAL ISNEW
*.

      PNTR = BASE
      CALL ECH_ORDER_FREE( BASE )
      IF ( OFFSET .EQ. 0 ) RETURN

      PNTR = CNF_PREG( CNF_PVAL( BASE ) + OFFSET, ISNEW )
      IF ( PNTR .EQ. 0 ) THEN
         CALL ECH_SET_CONTEXT( 'PROBLEM', 'Pointer not registered' )
         STATUS = ECH__BAD_VMEMORY

*  Note it, unless something else has registered the address and will
*  release it.
      ELSE IF ( ISNEW ) THEN
         DO I = 1, MAX_ORDER_PNTRS
            IF ( ORDER_BASE( I ) .EQ. 0 ) THEN
               ORDER_BASE( I ) = BASE
               ORDER_PNTR( I ) = PNTR
               RETURN
            END IF
         END DO
         CALL CNF_UNREGP( PNTR )
         CALL ECH_SET_CONTEXT( 'PROBLEM', 'Too many pointers' )
         STATUS = ECH__BAD_VMEMORY
      END IF

      END


      SUBROUTINE ECH_ORDER_FREE( BASE )
*+
*  Name:
*     ECH_ORDER_FREE

*  Purpose:
*     Release the pointer from ECH_ORDER_PNTR for an array.

*  Invocation:
*     CALL ECH_ORDER_FREE( BASE )

*  Description:
*     Nothing is done if the array has no such pointer.

*  Arguments:
*     BASE = INTEGER (Given)
*        The pointer to the start of the array.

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

*  Global Variables:
      INCLUDE 'ECH_ORDER_PNTRS.INC'

*  Arguments Given:
      INTEGER BASE

*  Local Variables:
      INTEGER I
*.

      IF ( BASE .EQ. 0 ) RETURN
      DO I = 1, MAX_ORDER_PNTRS
         IF ( ORDER_BASE( I ) .EQ. BASE ) THEN
            CALL CNF_UNREGP( ORDER_PNTR( I ) )
            ORDER_BASE( I ) = 0
            ORDER_PNTR( I ) = 0
         END IF
      END DO

      END


      BLOCK DATA ECH_ORDER_DATA
*  No pointers are registered at first.
      IMPLICIT NONE
      INCLUDE 'ECH_ORDER_PNTRS.INC'
      DATA ORDER_BASE / MAX_ORDER_PNTRS * 0 /
      DATA ORDER_PNTR / MAX_ORDER_PNTRS * 0 /
      END
