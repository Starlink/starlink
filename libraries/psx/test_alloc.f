      PROGRAM TEST_ALLOC
*+
*  Name:
*     TEST_ALLOC

*  Purpose:
*     Test subroutines PSX_MALLOC, PSX_REALLOC, PSX_CALLOC and PSX_FREE.

*  Copyright:
*     Copyright (C) 2006 Particle Physics & Astronomy Research Council.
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
*     TIMJ: Tim Jenness (JAC, Hawaii)

*  History:
*     17-APR-2006 (TIMJ):
*         Add prologue.
*     21-DEC-2026 (TIMJ):
*         Test the 64-bit routines with sizes just above 2**31 bytes,
*         writing only the first and last elements, and exit with an
*         error status if any test fails.

*-

      IMPLICIT NONE
      INCLUDE 'CNF_PAR'
      INCLUDE 'SAE_PAR'
      INTEGER STATUS

* Local Variables:
      INTEGER PNTR, PNTR2, PNTR3, PNTR4, PNTR5
      LOGICAL OK

* External References:
      LOGICAL CHKI8, CHKW

* Initialize STATUS
      STATUS = SAI__OK
      OK = .TRUE.

* Test PSX_MALLOC
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_MALLOC  --'
      PRINT *,' '

      CALL PSX_MALLOC( 40, PNTR, STATUS )
      IF (STATUS .EQ. SAI__OK) THEN
         CALL SUBI( %VAL(CNF_PVAL(PNTR)), 10 )
         CALL PRNTI( %VAL(CNF_PVAL(PNTR)), 10 )
      ELSE
         PRINT *,'Error calling PSX_MALLOC'
      END IF

* Test PSX_REALLOC
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_REALLOC  --'
      PRINT *,' '

      IF (STATUS .EQ. SAI__OK) THEN
         PRINT *,'Testing PSX_REALLOC'
         CALL PSX_REALLOC( 80, PNTR, STATUS )
         IF (STATUS .EQ. SAI__OK) THEN
            CALL SUBI( %VAL(CNF_PVAL(PNTR)), 20 )
            CALL PRNTI( %VAL(CNF_PVAL(PNTR)), 20 )
         ELSE
            PRINT *,'Error calling PSX_REALLOC'
         END IF
      END IF

* Test PSX_MALLOC8
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_MALLOC8  --'
      PRINT *,' '

*  The 64-bit routines are given sizes above 2**31 bytes. Only the
*  first and last elements are written, so that little of the memory
*  becomes resident.
      CALL PSX_MALLOC8( 3000000016_8, PNTR4, STATUS )
      IF (STATUS .EQ. SAI__OK) THEN
         CALL SETI8( %VAL(CNF_PVAL(PNTR4)), 375000002_8 )
         IF (.NOT. CHKI8( %VAL(CNF_PVAL(PNTR4)), 375000002_8 )) THEN
            PRINT *,'PSX_MALLOC8 memory does not hold its values'
            OK = .FALSE.
         END IF
      ELSE
         PRINT *,'Error calling PSX_MALLOC8'
         OK = .FALSE.
      END IF

* Test PSX_REALLOC8
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_REALLOC8  --'
      PRINT *,' '

      IF (STATUS .EQ. SAI__OK) THEN
         PRINT *,'Testing PSX_REALLOC8'
         CALL PSX_REALLOC8( 2400000000_8, PNTR4, STATUS )
         IF (STATUS .EQ. SAI__OK) THEN
            CALL SETI8( %VAL(CNF_PVAL(PNTR4)), 300000000_8 )
            IF (.NOT. CHKI8( %VAL(CNF_PVAL(PNTR4)),
     :                       300000000_8 )) THEN
               PRINT *,'PSX_REALLOC8 memory does not hold its values'
               OK = .FALSE.
            END IF
         ELSE
            PRINT *,'Error calling PSX_REALLOC8'
            OK = .FALSE.
         END IF
      END IF


* Test PSX_CALLOC - INTEGER
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_CALLOC, INTEGER  --'
      PRINT *,' '

      STATUS = SAI__OK
      PRINT *,'Testing PSX_CALLOC'
      CALL PSX_CALLOC( 10, '_INTEGER', PNTR2, STATUS )
      IF (STATUS .EQ. SAI__OK) THEN
         CALL SUBI( %VAL(CNF_PVAL(PNTR2)), 10 )
         CALL PRNTI( %VAL(CNF_PVAL(PNTR2)), 10 )
      ELSE
         PRINT *,'Error calling PSX_CALLOC'
      END IF

* Test PSX_CALLOC - WORD
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_CALLOC, WORD  --'
      PRINT *,' '

      STATUS = SAI__OK
      PRINT *,'Testing PSX_CALLOC'
      CALL PSX_CALLOC( 10, '_WORD', PNTR3, STATUS )
      IF (STATUS .EQ. SAI__OK) THEN
         CALL SUBW( %VAL(CNF_PVAL(PNTR3)), 10 )
         CALL PRNTW( %VAL(CNF_PVAL(PNTR3)), 10 )
      ELSE
         PRINT *,'Error calling PSX_CALLOC'
      END IF

* Test PSX_CALLOC8 - WORD (huge array)
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_CALLOC8, WORD  --'
      PRINT *,' '

      STATUS = SAI__OK
      PRINT *,'Testing PSX_CALLOC8'
      CALL PSX_CALLOC8( 2200000000_8, '_WORD', PNTR5, STATUS )
      IF (STATUS .EQ. SAI__OK) THEN
         IF (.NOT. CHKW( %VAL(CNF_PVAL(PNTR5)), 2200000000_8 )) THEN
            PRINT *,'PSX_CALLOC8 memory is not set to zero'
            OK = .FALSE.
         END IF
      ELSE
         PRINT *,'Error calling PSX_CALLOC8'
         OK = .FALSE.
      END IF

* Test PSX_FREE
      PRINT *,' '
      PRINT *,'--  Program TEST_ALLOC, function PSX_FREE  --'
      PRINT *,' '

      STATUS = SAI__OK
      PRINT *,'Testing PSX_FREE'
      CALL PSX_FREE( PNTR, STATUS )
      CALL PSX_FREE( PNTR2, STATUS )
      CALL PSX_FREE( PNTR3, STATUS )
      CALL PSX_FREE( PNTR4, STATUS )
      CALL PSX_FREE( PNTR5, STATUS )
      IF (STATUS .EQ. SAI__OK) THEN
         CONTINUE
      ELSE
         PRINT *,'Error calling PSX_FREE'
         OK = .FALSE.
      END IF

      IF (.NOT. OK) STOP 1

      END

      SUBROUTINE SUBI( ARRAY, N )
      INTEGER N, ARRAY( N )
      INTEGER I

      DO I = 1, N
         ARRAY( I ) = I
      END DO

      END

      SUBROUTINE PRNTI( ARRAY, N )
      INTEGER N, ARRAY( N )
      INTEGER I

      DO I = 1, N
         PRINT *,ARRAY( I )
      END DO

      END

      SUBROUTINE SUBW( ARRAY, N )
      INTEGER N
      INTEGER*2 ARRAY( N )
      INTEGER I

      DO I = 1, N
         ARRAY( I ) = I
      END DO

      END

      SUBROUTINE PRNTW( ARRAY, N )
      INTEGER N
      INTEGER*2 ARRAY( N )
      INTEGER I

      DO I = 1, N
         PRINT *,ARRAY( I )
      END DO

      END

      SUBROUTINE SETI8( ARRAY, N )
      INTEGER*8 N
      INTEGER*8 ARRAY( N )

      ARRAY( 1 ) = 1
      ARRAY( N ) = N

      END

      LOGICAL FUNCTION CHKI8( ARRAY, N )
      INTEGER*8 N
      INTEGER*8 ARRAY( N )

      CHKI8 = ARRAY( 1 ) .EQ. 1 .AND. ARRAY( N ) .EQ. N

      END

      LOGICAL FUNCTION CHKW( ARRAY, N )
      INTEGER*8 N
      INTEGER*2 ARRAY( N )

      CHKW = ARRAY( 1 ) .EQ. 0 .AND. ARRAY( N ) .EQ. 0

      END
