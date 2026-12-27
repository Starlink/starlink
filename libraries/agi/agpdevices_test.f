      PROGRAM AGPDEVICES_TEST
*+
*  Name:
*     AGPDEVICES_TEST

*  Purpose:
*     Test the translation of graphics device names by AGP.

*  Language:
*     Starlink Fortran 77

*  Description:
*     Translates device names with AGP1_TRANS and compares the PGPLOT
*     device and the AGI workstation name with those expected, or the
*     error message when the name should be rejected. It also checks the
*     names of the two files that an accumulating PostScript device
*     uses. No device is opened.

*  Exit Value:
*     Zero for success, otherwise 1.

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
*     {enter_new_authors_here}

*  History:
*     27-DEC-2026 (TIMJ):
*        Original version.
*     {enter_further_changes_here}

*-

*  Type Definitions:
      IMPLICIT NONE

*  Global Constants:
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'

*  Local Constants:
      INTEGER NGONE              ! Number of devices without a driver
      PARAMETER ( NGONE = 20 )

*  Local Variables:
      CHARACTER GONE( NGONE )*8  ! Devices without a driver
      CHARACTER LONG*(AGP__SZUSP)! A file name with directories
      INTEGER I                  ! Loop count
      INTEGER NFAIL              ! Number of failures
      INTEGER STATUS             ! Global status

*  Local Data:
      DATA GONE / 'gif_l', 'gif_p', 'hpgl_l', 'hpgl_p', 'hpgl2',
     :            'xterm', 'wd_l', 'wd_p', 'tek_4010', 'tek_4107',
     :            '/GIF', '/VGIF', '/HPGL', '/VHPGL', '/HPGL2', '/WD',
     :            '/VWD', '/XTERM', '/TEK4010', '/TEK4100' /
*.

      NFAIL = 0
      STATUS = SAI__OK

*  Fill a string with short directory names.
      DO I = 1, LEN( LONG )
         LONG( I : I ) = 'd'
         IF( MOD( I, 10 ) .EQ. 5 ) LONG( I : I ) = '/'
      END DO

*  The devices that write files.
      CALL OKNAME( 'pdf_l', '/PDF', 'AGI_PDF', NFAIL )
      CALL OKNAME( 'pdf_p', '/VPDF', 'AGI_VPDF', NFAIL )
      CALL OKNAME( 'svg_l', '/SVG', 'AGI_SVG', NFAIL )
      CALL OKNAME( 'svg_p', '/VSVG', 'AGI_VSVG', NFAIL )
      CALL OKNAME( 'fig.svg/svg', 'fig.svg/SVG', 'AGI_SVG', NFAIL )
      CALL OKNAME( 'ps_l', '/PS', 'AGI_2701_0', NFAIL )
      CALL OKNAME( 'epsfcol_p', '/VCPS', 'AGI_2722_0', NFAIL )
      CALL OKNAME( 'tpng', '/TPNG', 'AGI_TPNG', NFAIL )

*  This version does not have some of the devices of other versions of
*  PGPLOT. The message for the whole name of one says what to use.
      DO I = 1, NGONE
         CALL BADNAM( GONE( I ), '''png''', '''pdf_l''', NFAIL )
      END DO
      CALL BADNAM( 'x.gif/GIF', '''png''', '''pdf_l''', NFAIL )
      CALL BADNAM( 'gif_l;sub/x.gif', '''png''', '''pdf_l''', NFAIL )
      CALL BADNAM( 'Gif', '''png''', '''pdf_l''', NFAIL )
      CALL BADNAM( 'nosuch', 'Unknown graphics device', 'nosuch',
     :             NFAIL )
      CALL BADNAM( 'hpg', 'Unknown graphics device', 'hpg', NFAIL )
      CALL BADNAM( '/tek40100', 'Unknown graphics device', 'tek40100',
     :             NFAIL )

*  Names without a directory.
      CALL OKNAME( 'pdf_l;fig.pdf', 'fig.pdf/PDF', 'AGI_PDF', NFAIL )
      CALL OKNAME( 'fig.pdf/pdf', 'fig.pdf/PDF', 'AGI_PDF', NFAIL )
      CALL OKNAME( '/pdf', '/PDF', 'AGI_PDF', NFAIL )
      CALL OKNAME( 'pscol_l', '/CPS', 'AGI_2721_0', NFAIL )
      CALL OKNAME( '/cps', '/CPS', 'AGI_2721_0', NFAIL )
      CALL OKNAME( 'pscol_l;fig.ps', 'fig.ps/CPS', 'AGI_2721_0', NFAIL )
      CALL OKNAME( 'fig.ps/cps', 'fig.ps/CPS', 'AGI_2721_0', NFAIL )

*  Names with a directory. A ";" that comes after a "/" is part of the
*  file name.
      CALL OKNAME( 'pdf_l;sub/fig.pdf', 'sub/fig.pdf/PDF', 'AGI_PDF',
     :             NFAIL )
      CALL OKNAME( '/a/b.c/fig.v2.pdf/pdf', '/a/b.c/fig.v2.pdf/PDF',
     :             'AGI_PDF', NFAIL )
      CALL OKNAME( 'pscol_l;sub/fig.ps', 'sub/fig.ps/CPS',
     :             'AGI_2721_0', NFAIL )
      CALL OKNAME( 'ps_p;/a/b.c/fig;2.ps', '/a/b.c/fig;2.ps/VPS',
     :             'AGI_2700_0', NFAIL )
      CALL OKNAME( 'sub/fig.ps/cps', 'sub/fig.ps/CPS', 'AGI_2721_0',
     :             NFAIL )
      CALL OKNAME( '/a/b.c/fig.v2.ps/ps', '/a/b.c/fig.v2.ps/PS',
     :             'AGI_2701_0', NFAIL )
      CALL OKNAME( 'sub/a;b.ps/ps', 'sub/a;b.ps/PS', 'AGI_2701_0',
     :             NFAIL )
      CALL BADNAM( 'sub/fig.ps', 'Unknown graphics device', 'fig.ps',
     :             NFAIL )
      CALL BADNAM( 'sub/', 'Blank graphics type', 'sub/', NFAIL )
      CALL BADNAM( ';sub/fig.ps', 'Blank graphics type', 'sub', NFAIL )

*  Blanks around and inside a name are ignored.
      CALL OKNAME( '   ps_l  ', '/PS', 'AGI_2701_0', NFAIL )
      CALL OKNAME( ' / cps ', '/CPS', 'AGI_2721_0', NFAIL )
      CALL OKNAME( '  ps_l ; a b/c d.ps ', 'ab/cd.ps/PS', 'AGI_2701_0',
     :             NFAIL )
      CALL OKNAME( ' a b/c d.ps / ps ', 'ab/cd.ps/PS', 'AGI_2701_0',
     :             NFAIL )

*  The value of an environment variable is split in the same way, and
*  each part may also be one.
      CALL PSX_PUTENV( 'AGPTEST_PGPLOT', 'sub/fig.ps/cps', STATUS )
      CALL PSX_PUTENV( 'AGPTEST_GNS', 'pscol_l;sub/fig.ps', STATUS )
      CALL PSX_PUTENV( 'AGPTEST_TYPE', 'ps_p', STATUS )
      CALL PSX_PUTENV( 'AGPTEST_FILE', '/a/b.c/fig.ps', STATUS )
      CALL OKNAME( 'AGPTEST_PGPLOT', 'sub/fig.ps/CPS', 'AGI_2721_0',
     :             NFAIL )
      CALL OKNAME( 'AGPTEST_GNS', 'sub/fig.ps/CPS', 'AGI_2721_0',
     :             NFAIL )
      CALL OKNAME( 'AGPTEST_TYPE;AGPTEST_FILE', '/a/b.c/fig.ps/VPS',
     :             'AGI_2700_0', NFAIL )
      CALL OKNAME( 'AGPTEST_FILE/ps', '/a/b.c/fig.ps/PS', 'AGI_2701_0',
     :             NFAIL )

*  The longest names, and names that are one character too long, for the
*  whole device or for the PGPLOT device that it becomes. Blanks before
*  a name do not count.
      CALL OKNAME( LONG( : AGP__SZUSP - 3 )//'/ps',
     :             LONG( : AGP__SZUSP - 3 )//'/PS', 'AGI_2701_0',
     :             NFAIL )
      CALL OKNAME( 'ps_l;'//LONG( : AGP__SZUSP - 5 ),
     :             LONG( : AGP__SZUSP - 5 )//'/PS', 'AGI_2701_0',
     :             NFAIL )
      CALL OKNAME( '   '//LONG( : AGP__SZUSP - 3 )//'/ps',
     :             LONG( : AGP__SZUSP - 3 )//'/PS', 'AGI_2701_0',
     :             NFAIL )
      CALL BADNAM( LONG( : AGP__SZUSP - 2 )//'/ps', 'too long',
     :             '255', NFAIL )
      CALL BADNAM( '   '//LONG( : AGP__SZUSP - 2 )//'/ps', 'too long',
     :             '255', NFAIL )
      CALL BADNAM( 'ps_l;'//LONG( : AGP__SZUSP - 4 ), 'too long',
     :             '255', NFAIL )
      CALL PSX_PUTENV( 'AGPTEST_LONG', LONG( : AGP__SZUSP - 2 ),
     :                 STATUS )
      CALL BADNAM( 'ps_l;AGPTEST_LONG', 'too long', '255', NFAIL )

*  A GNS type may be longer than the names in the table if it starts with
*  one of the longest of them, but not with a shorter one. A PGPLOT type
*  may not be longer.
      CALL OKNAME( 'epsfcol_portrait', '/VCPS', 'AGI_2722_0', NFAIL )
      CALL OKNAME( 'EPSFCOL_LANDSCAPE', '/CPS', 'AGI_2723_0', NFAIL )
      CALL OKNAME( 'epsfcol_portrait;sub/o.ps', 'sub/o.ps/VCPS',
     :             'AGI_2722_0', NFAIL )
      CALL OKNAME( 'x2windows_1', 'xwindows2/GWM', 'AGI_3801_2', NFAIL )
      CALL BADNAM( 'pscol_portrait', 'Unknown graphics device',
     :             'pscol_portrait', NFAIL )
      CALL BADNAM( 'epsfcolour_p', 'Unknown graphics device',
     :             'epsfcolour_p', NFAIL )
      CALL BADNAM( '/xserver', 'Unknown graphics device', 'xserver',
     :             NFAIL )

*  An accumulating device writes a temporary file beside the real one.
      CALL OKNAME( 'aps_l;sub/fig.ps', 'sub/fig.ps/APS', 'AGI_2703_0',
     :             NFAIL )
      CALL OKACC( '/APS', 'AGIPS_pgplot.ps/PS', 'pgplot.ps',
     :            'AGIPS_pgplot.ps', NFAIL )
      CALL OKACC( 'fig.ps/AVPS', 'AGIPS_fig.ps/VPS', 'fig.ps',
     :            'AGIPS_fig.ps', NFAIL )
      CALL OKACC( 'sub/fig.ps/ACPS', 'sub/AGIPS_fig.ps/CPS',
     :            'sub/fig.ps', 'sub/AGIPS_fig.ps', NFAIL )
      CALL OKACC( '/a/b.c/fig.v2.ps/AVCPS',
     :            '/a/b.c/AGIPS_fig.v2.ps/VCPS', '/a/b.c/fig.v2.ps',
     :            '/a/b.c/AGIPS_fig.v2.ps', NFAIL )
      CALL OKACC( '"sub/fig.ps"/APS', 'sub/AGIPS_fig.ps/PS',
     :            'sub/fig.ps', 'sub/AGIPS_fig.ps', NFAIL )
      CALL OKACC( 'sub/fig.ps/PS', 'sub/fig.ps/PS', ' ', ' ', NFAIL )
      CALL BADACC( LONG( : AGP__SZUSP - 5 )//'/APS', 'too long',
     :             NFAIL )

      IF( STATUS .NE. SAI__OK ) THEN
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF

      IF( NFAIL .GT. 0 ) THEN
         PRINT *, NFAIL, ' failures'
         CALL EXIT( 1 )
      END IF
      PRINT *, 'All device names are translated as expected'

      END


      SUBROUTINE OKNAME( NAME, PGPDEV, AGIDEV, NFAIL )

*  Check that a device name is translated to a given PGPLOT device,
*  ignoring case, and to a given AGI workstation name.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'

      CHARACTER NAME*(*)
      CHARACTER PGPDEV*(*)
      CHARACTER AGIDEV*(*)
      INTEGER NFAIL

      INTEGER CHR_LEN
      LOGICAL CHR_SIMLR

      CHARACTER AGINAM*(AGP__SZANM)
      CHARACTER PSPEC*(AGP__SZUSP)
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP1_TRANS( ' ', NAME, PSPEC, AGINAM, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' is rejected:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      ELSE IF( .NOT. CHR_SIMLR( PSPEC, PGPDEV ) .OR.
     :         AGINAM .NE. AGIDEV ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' gives ''',
     :            PSPEC( : CHR_LEN( PSPEC ) ), ''' and ''',
     :            AGINAM( : CHR_LEN( AGINAM ) ), ''', not ''', PGPDEV,
     :            ''' and ''', AGIDEV, ''''
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE BADNAM( NAME, TEXT1, TEXT2, NFAIL )

*  Check that a device name is rejected with a message that contains two
*  given texts.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'

      CHARACTER NAME*(*)
      CHARACTER TEXT1*(*)
      CHARACTER TEXT2*(*)
      INTEGER NFAIL

      INTEGER CHR_LEN

      CHARACTER AGINAM*(AGP__SZANM)
      CHARACTER PSPEC*(AGP__SZUSP)
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP1_TRANS( ' ', NAME, PSPEC, AGINAM, STATUS )
      CALL CHKERR( NAME, TEXT1, TEXT2, STATUS, NFAIL )
      IF( PSPEC .NE. ' ' .OR. AGINAM .NE. ' ' ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' gives ''',
     :            PSPEC( : CHR_LEN( PSPEC ) ), ''' and ''',
     :            AGINAM( : CHR_LEN( AGINAM ) ), ''''
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE OKACC( PGPDEV, NEWDEV, OLD, NEW, NFAIL )

*  Check the device and the two files that AGP1_EPSCH chooses for a
*  PGPLOT device. The files are blank if the device does not accumulate.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'
      INCLUDE 'agi_eps'

      CHARACTER PGPDEV*(*)
      CHARACTER NEWDEV*(*)
      CHARACTER OLD*(*)
      CHARACTER NEW*(*)
      INTEGER NFAIL

      INTEGER CHR_LEN

      CHARACTER DEVNAM*(AGP__SZUSP)
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      DEVNAM = PGPDEV
      CALL AGP1_EPSCH( DEVNAM, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', PGPDEV, ''' is rejected:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      ELSE IF( DEVNAM .NE. NEWDEV .OR. OLDEPS .NE. OLD .OR.
     :         NEWEPS .NE. NEW ) THEN
         PRINT *, 'FAIL: ''', PGPDEV, ''' gives ''',
     :            DEVNAM( : CHR_LEN( DEVNAM ) ), ''', ''',
     :            OLDEPS( : CHR_LEN( OLDEPS ) ), ''' and ''',
     :            NEWEPS( : CHR_LEN( NEWEPS ) ), ''''
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE BADACC( PGPDEV, TEXT, NFAIL )

*  Check that AGP1_EPSCH rejects a PGPLOT device with a message that
*  contains a given text.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'

      CHARACTER PGPDEV*(*)
      CHARACTER TEXT*(*)
      INTEGER NFAIL

      CHARACTER DEVNAM*(AGP__SZUSP)
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      DEVNAM = PGPDEV
      CALL AGP1_EPSCH( DEVNAM, STATUS )
      CALL CHKERR( PGPDEV, TEXT, TEXT, STATUS, NFAIL )
      CALL ERR_RLSE

      END


      SUBROUTINE CHKERR( NAME, TEXT1, TEXT2, STATUS, NFAIL )

*  Check that STATUS is SAI__ERROR and that one of the pending messages
*  contains both of the given texts, then annul the error.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'ERR_PAR'

      CHARACTER NAME*(*)
      CHARACTER TEXT1*(*)
      CHARACTER TEXT2*(*)
      INTEGER STATUS
      INTEGER NFAIL

      CHARACTER OPSTR*(ERR__SZMSG)
      CHARACTER PARAM*(ERR__SZPAR)
      INTEGER LSTAT
      INTEGER OPLEN
      INTEGER PARLEN
      LOGICAL FOUND

      IF( STATUS .NE. SAI__ERROR ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' gives status', STATUS
         NFAIL = NFAIL + 1
         IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
         RETURN
      END IF

      FOUND = .FALSE.
      LSTAT = STATUS
      DO WHILE( LSTAT .NE. SAI__OK )
         CALL ERR_LOAD( PARAM, PARLEN, OPSTR, OPLEN, LSTAT )
         IF( LSTAT .NE. SAI__OK ) THEN
            IF( INDEX( OPSTR, TEXT1 ) .GT. 0 .AND.
     :          INDEX( OPSTR, TEXT2 ) .GT. 0 ) THEN
               FOUND = .TRUE.
            ELSE
               PRINT *, '''', NAME, ''' gives the message: ',
     :                  OPSTR( : OPLEN )
            END IF
         END IF
      END DO

      IF( .NOT. FOUND ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' gives no message with ''',
     :            TEXT1, ''' and ''', TEXT2, ''''
         NFAIL = NFAIL + 1
      END IF
      STATUS = SAI__OK

      END
