      SUBROUTINE KPS1_LFTAL( QUICK, ITYPE, ORDER, AXIS, NRANGE, RANGES,
     :                       USEVAR, IPVAR, USEMSK, MASK, DIMS, IPDAT,
     :                       AS, BS, WRK1, WRK2, STATUS )
*+
*  Name:
*     KPS1_LFTAL
*
*  Purpose:
*     Legacy adapter wrapper to handle scalar polynomial order calls from
*     the automatic masking routines (kps1_mf...) and forward them to the
*     updated array-based KPS1_LFTA.
*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'SAE_PAR'

*  Arguments Given:
      LOGICAL QUICK
      CHARACTER*( * ) ITYPE
      INTEGER ORDER              ! Received as a standard legacy scalar
      INTEGER AXIS
      INTEGER NRANGE
      INTEGER*8 RANGES( NRANGE )
      LOGICAL USEVAR
      INTEGER IPVAR
      LOGICAL USEMSK
      BYTE MASK( * )
      INTEGER*8 DIMS( * )
      INTEGER IPDAT

*  Arguments Given and Returned:
      DOUBLE PRECISION AS( ORDER + 1, ORDER + 1, * )
      DOUBLE PRECISION BS( ORDER + 1, * )
      DOUBLE PRECISION WRK1( * )
      INTEGER WRK2( * )

*  Status:
      INTEGER STATUS

*  Local Variables:
      INTEGER L_ORDER( 2 )       ! Temporary array to hold min/max bounds
      LOGICAL L_SAVORD           ! Local false toggle for order mapping
      INTEGER L_WINORD( 1 )      ! Dummy array placeholder

*.
*  Check inherited global status.
      IF ( STATUS .NE. SAI__OK ) RETURN

*  Map the incoming scalar order to both elements of the temporary array
*  so that the sweep loop runs exactly once for this specific order.
      L_ORDER( 1 ) = ORDER
      L_ORDER( 2 ) = ORDER
      L_SAVORD = .FALSE.

*  Forward the call seamlessly to the array-based dispatcher. 
*  We pass 'BS' twice: once as the active vector workspace and once as 
*  the 'BESTBS' champion array, because on a single-order pass, the final 
*  result will just be written back into the same memory track safely.
      CALL KPS1_LFTA( QUICK, ITYPE, L_ORDER, AXIS, NRANGE, RANGES,
     :                USEVAR, IPVAR, USEMSK, MASK, DIMS, IPDAT,
     ;                L_SAVORD, AS, BS, BS, L_WINORD, WRK1, WRK2, 
     :                STATUS )

      END

