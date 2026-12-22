      PROGRAM NCAREX
*+
*  Name:
*     NCAREX

*  Purpose:
*     Test program for NCAR demonstration subroutines.

*  Language:
*     Starlink Fortran 77

*  Description:
*     Opens GKS, asks for the number of a GKS workstation type on
*     standard input, and runs one NCAR demonstration subroutine on
*     it. The subroutine is chosen when this file is compiled, by
*     defining the preprocessor macro NCAREX_TEST as its name, for
*     example -DNCAREX_TEST=TAUTOG. The program exits with an error
*     status if the workstation cannot be opened or the demonstration
*     reports an error.
*
*     An interactive workstation is connected to the terminal. An
*     output-only workstation, such as a PostScript printer, writes to
*     the file named by the environment variable GCON74, or to fort.74
*     if it is not set.
*     IUNIT is for TISOHR which requires a scratch file.
*     Link with NCAR and GKS.

*  Authors:
*     PWH: P.W. Hill (St Andrews)
*     PCTR: P.C.T. Rees (STARLINK)

*  History:
*     3-SEP-1991 (PXWH):
*        Original version.
*     11-DEC-1991 (PCTR):
*        Added workstation prompt.
*        Use UNIT 0 for errors.
*     21-DEC-2026 (TIMJ):
*        Choose the demonstration with the NCAREX_TEST macro, connect
*        output-only workstations to a file, and exit with an error
*        status if the workstation cannot be opened or the
*        demonstration fails.

*  Bugs:

*-

*  Type Declarations:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'GKS_PAR'

*  Global Variables:
      INTEGER IUNIT
      COMMON / UNITS / IUNIT

*  Local Constants:
      INTEGER TCONID             ! Connection to the terminal
      PARAMETER ( TCONID = 5 )

      INTEGER FCONID             ! Connection to an output file
      PARAMETER ( FCONID = 74 )

      INTEGER IWKID
      PARAMETER ( IWKID = 1 )

      INTEGER KERRFL
      PARAMETER ( KERRFL = 0 )

*  Local Variables:
      INTEGER IERR
      INTEGER IOSTAT
      INTEGER IWKSTN
      INTEGER ICONID
      INTEGER IWKCAT
      INTEGER IOPSTA

*  Local Data:
      DATA IUNIT / 23 /

*  Open GKS.
      CALL GOPKS( KERRFL, -1 )

*  Prompt for and read the GKS worstation number.
 10   CONTINUE
      WRITE( *, '( ''Enter workstation number: '' )', IOSTAT=IOSTAT )

      IF ( IOSTAT .EQ. 0 ) THEN
         READ( *, *, IOSTAT=IOSTAT ) IWKSTN

         IF ( IOSTAT .EQ. -1 ) THEN
            WRITE( *, '( ''Exit test.'' )', IOSTAT=IOSTAT )
            GO TO 999
         ELSE IF ( IOSTAT .NE. 0 ) THEN
            WRITE( *, '( ''Error: read error.'' )', IOSTAT=IOSTAT )
            GO TO 10
         END IF
      ELSE
         WRITE( *, '( ''Error: unable to write to standard output.'' )', 
     :   IOSTAT=IOSTAT )
         GO TO 999
      END IF

*  Connect an output-only workstation to a file, and any other to the
*  terminal.
      CALL GQWKCA( IWKSTN, IERR, IWKCAT )
      IF ( IERR .EQ. 0 .AND.
     :     ( IWKCAT .EQ. GOUTPT .OR. IWKCAT .EQ. GMO ) ) THEN
         ICONID = FCONID
      ELSE
         ICONID = TCONID
      END IF

      CALL GOPWK( IWKID, ICONID, IWKSTN )
      CALL GQOPS( IOPSTA )
      IF ( IOPSTA .LT. GWSOP ) THEN
         WRITE( *, '( ''Error: unable to open workstation '', I6 )',
     :   IOSTAT=IOSTAT ) IWKSTN
         CALL GCLKS
         STOP 1
      END IF
      CALL GACWK( IWKID )

*  NCAR example to be run.
#ifdef NCAREX_TEST
      CALL NCAREX_TEST( IERR )
#else
#error "NCAREX_TEST must be defined as the name of the example to run"
#endif

*  Close the GKS workstation.
      CALL GDAWK( IWKID )
      CALL GCLWK( IWKID )
      CALL GCLKS

      CLOSE ( IUNIT, STATUS='DELETE' )

      IF ( IERR .NE. 0 ) THEN
         WRITE( *, '( ''Error: the example reported error '', I6 )',
     :   IOSTAT=IOSTAT ) IERR
         STOP 1
      END IF

 999  CONTINUE

      END
