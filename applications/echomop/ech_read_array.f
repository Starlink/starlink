      SUBROUTINE ECH_READ_ARRAY( LOBJECT, TYPE, NELEMENTS, ARRAY,
     :           STATUS )
*+
*  Name:
*     ECH_READ_ARRAY

*  Purpose:
*     Copy the values of an object into an array.

*  Invocation:
*     CALL ECH_READ_ARRAY( LOBJECT, TYPE, NELEMENTS, ARRAY, STATUS )

*  Arguments:
*     LOBJECT = CHARACTER * ( * ) (Given)
*        The name of the object, as ECH_ACCESS_OBJECT takes it.
*     TYPE = CHARACTER * ( * ) (Given)
*        The type of the array: BYTE, SHORT, INT, FLOAT or DOUBLE.
*     NELEMENTS = INTEGER (Given)
*        The number of elements in the array. If the object has fewer,
*        the rest of the array is not changed.
*     ARRAY( * ) = BYTE (Returned)
*        The array, which can have any of the types.
*     STATUS = INTEGER (Given and Returned)
*        The global status. It is not zero if the object does not exist.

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
      INCLUDE 'CNF_PAR'

*  Arguments Given:
      CHARACTER*( * ) LOBJECT
      CHARACTER*( * ) TYPE
      INTEGER NELEMENTS

*  Arguments Returned:
      BYTE ARRAY( * )

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER AUNIT              ! Bytes in an element
      INTEGER DIMS( 1 )          ! Not used
      INTEGER HANDLE             ! Not used
      INTEGER NMAP               ! Elements in the object
      INTEGER PNTR               ! Pointer to the object's values
      INTEGER TYPE_CODE          ! Not used
*.

      NMAP = NELEMENTS
      HANDLE = 0
      CALL ECH_ACCESS_OBJECT( LOBJECT, 'MAP-READ', TYPE, NMAP, PNTR,
     :     HANDLE, DIMS, 1, 0, ' ', STATUS )
      IF ( STATUS .EQ. 0 ) THEN
         CALL ECH_TYPEINFO( TYPE, TYPE_CODE, AUNIT )
         CALL ECH_COPY_BYTES( MIN( NMAP, NELEMENTS ) * AUNIT,
     :        %VAL( CNF_PVAL( PNTR ) ), ARRAY )
         CALL ECH_ACCESS_OBJECT( LOBJECT, 'UNMAP', TYPE, NMAP, PNTR,
     :        HANDLE, DIMS, 1, 0, ' ', STATUS )
      END IF

      END
