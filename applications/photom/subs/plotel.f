************************************************************************

      SUBROUTINE PLOTEL ( IPLOT, NE, ELLIPS, STATUS )

*+
*  Name :
*     PLOTEL
*
*  Purpose :
*     This plots out the array in array ellips
*
*  Language :
*     FORTRAN
*
*  Invocation :
*     CALL PLOTEL( IPLOT, NE, ELLIPS, STATUS )
*
*  Description :
*     This plots out the array in array ellips
*
*  Arguments :
*     IPLOT = INTEGER (Given)
*        AST pointer to the Plot of the aperture, from PHO1_GROPN
*     NE = INTEGER (Given)
*        Number of vertices in array ellipse
*     ELLIPS( 2, NE ) = REAL (Given)
*        Array of vertices of ellipse
*     STATUS = INTEGER (Given and Returned)
*        The global status.
*
*  Algorithm :
*     {algorithm_description}...
*
*  Deficiencies :
*     {routine_deficiencies}...
*
*  Authors :
*     NE: Nick Eaton (Durham University)
*     TIMJ: Tim Jenness (Starlink)
*     {enter_new_authors_here}
*
*  History :
*     10-OCT-1987 (NE):
*        Original version.
*     31-DEC-2026 (TIMJ):
*        Draw with AST. Replaced the IZONE argument with IPLOT, and added
*        STATUS.
*     {enter_changes_here}
*
*  Bugs :
*     {note_any_bugs_here}
*-

*  Type Definitions :
      IMPLICIT NONE

*  Global Constants :
      INCLUDE 'SAE_PAR'

*  Arguments Given :
      INTEGER IPLOT
      INTEGER NE
      REAL ELLIPS( 2, NE )

*  Status :
      INTEGER STATUS

*  Local Variables :
      INTEGER I, J

      DOUBLE PRECISION VERTEX( NE + 1, 2 )
*.

      IF ( STATUS .NE. SAI__OK ) RETURN

*   Copy the vertices and repeat the first to close the ellipse
      DO J = 1, 2
         DO I = 1, NE
            VERTEX( I, J ) = DBLE( ELLIPS( J, I ) )
         ENDDO
         VERTEX( NE + 1, J ) = VERTEX( 1, J )
      ENDDO

*   Draw ellipse
      CALL AST_POLYCURVE( IPLOT, NE + 1, 2, NE + 1, VERTEX, STATUS )

      END

* $Id$
