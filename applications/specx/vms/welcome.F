      SUBROUTINE WELCOME
*+
*  Name:
*     WELCOME

*  Purpose:
*     Print $SYS_SPECX/specx_welcome.txt to terminal.

*  Language:
*     Starlink Fortran 77

*  Invocation:
*     CALL WELLCOME

*  Description:
*     This routine displays the welcome text of Specx. It does not run
*     another program for it, which could take commands for Specx from the
*     standard input.

*  Arguments:
*     None.

*  Authors:
*     hme: Horst Meyerdierks (UoE, Starlink)
*     timj: Tim Jenness (JACH, Hawaii)
*     {enter_new_authors_here}

*  History:
*     07 Feb 1994 (hme):
*        Original version.
*     01 Sep 1996 (timj)
*        Replaced CALL SYSTEM with STATUS = SH (much faster)
*     14 December 1999 (timj)
*        Merge all versions (VMS, Alpha, Sun) using the C pre processor
*     26 July 2004 (timj)
*        Autoconf version
*     {enter_further_changes_here}

*  Bugs:
*     {note_any_bugs_here}

*-

*  Type Definitions:
      IMPLICIT NONE              ! No implicit typing

*  Local Variables:
      INTEGER LUN
      INTEGER STATUS
      CHARACTER * ( 256 ) SYS_SPECX
      CHARACTER * ( 132 ) LINE

*  External functions:
      INTEGER GEN_ILEN
      INTEGER IGETLUN
      INTEGER IFREELUN

*.

*  Translate the environment variable
      STATUS = 0
      CALL UTRNLOG( 'SYS_SPECX', SYS_SPECX, STATUS )

*  Copy the text
      STATUS = IGETLUN( LUN, 'welcome', .TRUE. )
      IF ( STATUS .NE. 0 ) RETURN
      OPEN( LUN, FILE=SYS_SPECX(:GEN_ILEN(SYS_SPECX)) //
     :   '/specx_welcome.txt', STATUS='OLD', IOSTAT=STATUS )
      IF ( STATUS .NE. 0 ) THEN
         PRINT *, 'No welcome text in $SYS_SPECX: ',
     :      SYS_SPECX(:GEN_ILEN(SYS_SPECX))
      END IF
      DO WHILE ( STATUS .EQ. 0 )
         READ( LUN, '(A)', IOSTAT=STATUS ) LINE
         IF ( STATUS .EQ. 0 ) PRINT '(A)', LINE(:GEN_ILEN(LINE))
      END DO
      CLOSE( LUN, IOSTAT=STATUS )
      STATUS = IFREELUN( LUN )

      END
