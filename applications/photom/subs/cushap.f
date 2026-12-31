************************************************************************

      SUBROUTINE CUSHAP ( IPLOT, NX, NY, NE, ELLIPS, A, E, THETA,
     :                    STATUS )

*+
*  Name :
*     CUSHAP
*
*  Purpose :
*     This uses a display to interactively select the shape parameters for
*     the aperture.
*
*  Language :
*     FORTRAN
*
*  Invocation :
*     CALL CUSHAP( IPLOT, NX, NY, NE, ELLIPS, A, E, THETA, STATUS )
*
*  Description :
*     This uses a display to interactively select the shape parameters for
*     the aperture. The size of the aperture is selected from a list which
*     is a multiplicative factor of the current size. The orientation is
*     replicated around 90 degrees to increase the resolution. On entering
*     the routine the look up tables of e and theta are examined to find
*     the nearest, lower, value in the table.
*
*  Arguments :
*     IPLOT = INTEGER (Given)
*        AST pointer to the Plot of the aperture, from PHO1_GROPN
*     NX = INTEGER (Given)
*        X dimension of image array
*     NY = INTEGER (Given)
*        Y dimension of image array
*     NE = INTEGER (Given)
*        Number of vertices in ellipse
*     ELLIPS( 2, NE ) = REAL (Given)
*        Array of vertises of ellipse
*     A = REAL (Given and Returned)
*        Semi-major axis of ellipse
*     E = REAL (Given and Returned)
*        Eccentricity of ellipse
*     THETA = REAL (Given and Returned)
*        Orientation of ellipse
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
*     PWD: Peter W. Draper (Starlink, Durham University)
*     TIMJ: Tim Jenness (Starlink)
*     {enter_new_authors_here}
*
*  History :
*     10-OCT-1987 (NE):
*        Original version.
*     10-OCT-1989 (NE):
*        Added clear flag
*     10-AUG-1990 (NE):
*        Call to OUTMEN
*     8-NOV-1996 (PWD):
*        Added IMGDIS argument and associated changes to support mice
*        interactors.
*     31-DEC-2026 (TIMJ):
*        Use KAPLIBS and AST. The menu and the values of the parameters
*        are reported as messages, so nothing but the aperture is drawn.
*     {enter_changes_here}
*
*  Bugs :
*     {note_any_bugs_here}
*-

*  Type Definitions :
      IMPLICIT NONE

*  Global Constants :
      INCLUDE 'SAE_PAR'
      INCLUDE 'AST_PAR'

*  Arguments Given :
      INTEGER IPLOT
      INTEGER NX
      INTEGER NY
      INTEGER NE
      REAL ELLIPS( 2, NE )

*  Arguments Given and Returned :
      REAL A
      REAL E
      REAL THETA

*  Status :
      INTEGER STATUS

*  Local Variables :
      INTEGER CHOICE, IA, IE, IP, IT

      REAL A1, ALIST( 0:11 ), ELIST( 0:11 ), TADD, TLIST( 0:11 ),
     :     WX1, WX2, WY1, WY2, XCEN, XG, YCEN, YG

      DOUBLE PRECISION XA( 1 ), XW( 1 ), YA( 1 ), YW( 1 )

*  Local Data :
      DATA ALIST / 0.5, 0.6, 0.7, 0.8, 0.9, 1.0, 1.1,
     :             1.2, 1.4, 1.6, 1.8, 2.0 /
      DATA ELIST / 0.0, 0.2, 0.4, 0.5, 0.6, 0.7, 0.8, 0.85, 0.9,
     :              0.95, 0.97, 0.99 /
      DATA TLIST / 0.0, 7.5, 15.0, 22.5, 30.0, 37.5, 45.0, 52.5,
     :             60.0, 67.5, 75.0, 82.5 /

      SAVE ALIST, ELIST, TLIST
*.

      IF ( STATUS .NE. SAI__OK ) RETURN

*   Do some initialisations
      IA = 5
      CHOICE = 99
      IP = 0

*   Find the nearest look up table entry to the input values of e and theta
      IE = 0
      DO WHILE ( ( ELIST( IE + 1 ) .LE. E ) .AND. ( IE .LT. 11 ) )
         IE = IE + 1
      ENDDO

*   Make sure theta lies between 0 and 180
      DO WHILE ( THETA .LT. 0.0 )
         THETA = THETA + 180.0
      ENDDO
      DO WHILE ( THETA .GT. 180.0 )
         THETA = THETA - 180.0
      ENDDO

      IT = 0
      IF ( THETA .GT. 90.0 ) THEN
         TADD = 90.0
      ELSE
         TADD = 0.0
      ENDIF

      DO WHILE ( ( TLIST( IT + 1 ) + TADD .LE. THETA ) .AND.
     :           ( IT .LT. 11 ) )
         IT = IT + 1
      ENDDO

*   Set up the initial values of the menu parameters
      A1 = A * ALIST( IA )
      E = ELIST( IE )
      THETA = TLIST( IT ) + TADD

*   Inform the user of the choices
      CALL OUTMEN( 'change parameter', 'change value', STATUS )

*   Set the cursor to the middle of the picture
      CALL PGQWIN( WX1, WX2, WY1, WY2 )
      XG = 0.5 * ( WX1 + WX2 )
      YG = 0.5 * ( WY1 + WY2 )

*   Draw the aperture there, unless this is not a position in the image
      XW( 1 ) = DBLE( XG )
      YW( 1 ) = DBLE( YG )
      CALL AST_TRAN2( IPLOT, 1, XW, YW, .TRUE., XA, YA, STATUS )
      IF ( XA( 1 ) .NE. AST__BAD .AND. YA( 1 ) .NE. AST__BAD ) THEN
         XCEN = REAL( XA( 1 ) )
         YCEN = REAL( YA( 1 ) )
         CALL MAKELL ( XCEN, YCEN, A1, E, THETA, NE, ELLIPS )
         CALL PLOTEL ( IPLOT, NE, ELLIPS, STATUS )
      ENDIF

      DO WHILE ( CHOICE .GT. 0 )

*   Show the current parameter and its value
         IF ( IP .EQ. 0 ) THEN
            CALL MSG_FMTR( 'VALUE', 'F8.2', A1 )
            CALL MSG_OUT( ' ', 'SEMI-MAJOR   = ^VALUE', STATUS )
         ELSEIF ( IP .EQ. 1 ) THEN
            CALL MSG_FMTR( 'VALUE', 'F8.2', E )
            CALL MSG_OUT( ' ', 'ECCENTRICITY = ^VALUE', STATUS )
         ELSE
            CALL MSG_FMTR( 'VALUE', 'F8.1', THETA )
            CALL MSG_OUT( ' ', 'ORIENTATION  = ^VALUE', STATUS )
         ENDIF

*   Request the choice from the input device
         CALL PHO1_GTCUR ( IPLOT, NX, NY, XG, YG, CHOICE, XCEN, YCEN,
     :                     STATUS )

*   If choice = 1 change parameter
         IF ( CHOICE .EQ. 1 ) THEN
            IP = MOD( IP + 1, 3 )

*   If choice = 2 then update the parameter value
         ELSE IF ( CHOICE .EQ. 2 ) THEN

*   Change semi-major axis
            IF ( IP .EQ. 0 ) THEN
               IA = MOD( IA + 1, 12 )
               A1 = A * ALIST( IA )

*   Change eccentricity
            ELSEIF ( IP .EQ. 1 ) THEN
               IE = MOD( IE + 1, 12 )
               E = ELIST( IE )

*   Change orientation
            ELSEIF ( IP .EQ. 2 ) THEN
               IT = MOD( IT + 1, 12 )
               IF ( IT .EQ. 0 ) THEN
                  IF ( TADD .LT. 45.0 ) THEN
                     TADD = 90.0
                  ELSE
                     TADD = 0.0
                  ENDIF
               ENDIF
               THETA = TLIST( IT ) + TADD
            ENDIF

         ENDIF

*   Draw the new ellipse at the position of the cursor
         IF ( CHOICE .GT. 0 ) THEN
            CALL MAKELL ( XCEN, YCEN, A1, E, THETA, NE, ELLIPS )
            CALL PLOTEL ( IPLOT, NE, ELLIPS, STATUS )
         ENDIF

      ENDDO

*   Return the new value of the semi-major axis
      A = A * ALIST( IA )

*   Report the current values to the parameter system
      CALL PAR_PUT0R( 'SEMIM', A, STATUS )
      CALL PAR_PUT0R( 'ECCEN', E, STATUS )
      CALL PAR_PUT0R( 'ANGLE', THETA, STATUS )

      END

* $Id$
