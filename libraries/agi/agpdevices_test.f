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
*     uses, how they are merged, and what AGP_DEACT does if a plot cannot
*     be written.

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
      INCLUDE 'AGI_ERR'
      INCLUDE 'agp/AGP_CONST'

*  Local Constants:
      INTEGER NGONE              ! Number of devices without a driver
      PARAMETER ( NGONE = 20 )
      INTEGER NWIND              ! Number of windows
      PARAMETER ( NWIND = 9 )
      INTEGER NOPAGE             ! Lines before the page in MKEPS
      PARAMETER ( NOPAGE = 5 )
      INTEGER ALLPAG             ! All lines in MKEPS
      PARAMETER ( ALLPAG = 11 )

*  Local Variables:
      CHARACTER GONE( NGONE )*8  ! Devices without a driver
      CHARACTER LONG*(AGP__SZUSP)! A file name with directories
      CHARACTER WINDOW( NWIND )*13!Windows
      INTEGER DIFF               ! Exit status of a comparison
      INTEGER I                  ! Loop count
      INTEGER IOS                ! Fortran I/O status
      INTEGER NBYTE              ! Size of a file
      INTEGER NFAIL              ! Number of failures
      INTEGER STATUS             ! Global status

*  Local Data:
      DATA GONE / 'gif_l', 'gif_p', 'hpgl_l', 'hpgl_p', 'hpgl2',
     :            'xterm', 'wd_l', 'wd_p', 'tek_4010', 'tek_4107',
     :            '/GIF', '/VGIF', '/HPGL', '/VHPGL', '/HPGL2', '/WD',
     :            '/VWD', '/XTERM', '/TEK4010', '/TEK4100' /
      DATA WINDOW / 'xwindows', 'x2windows', 'x3windows', 'x4windows',
     :              'xserve', 'xwindows2/GWM', '/gwm', '/XSERVE',
     :              'x2windows_1' /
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

*  It has no windows either. The message says so, and what to use.
      DO I = 1, NWIND
         CALL BADNAM( WINDOW( I ), 'draws in files only. Use ''png''',
     :                '''pdf_l''', NFAIL )
      END DO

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
      CALL BADACC( 'sub/plots//APS', '''sub/plots/''', NFAIL )
      CALL BADACC( '"sub/plots/"/ACPS', '''sub/plots/''', NFAIL )

*  The temporary file is added to the real one and removed. If the real
*  one cannot be written, because it is a directory or is read only, the
*  temporary file is renamed, and later plots do not change it. A
*  privileged user can write a read-only file.
      CALL EXECUTE_COMMAND_LINE( 'rm -rf agpdevices.dir; '//
     :                           'mkdir -p agpdevices.dir/plots' )
      CALL OKMRG( 'agpdevices.dir/fig.ps',
     :            'agpdevices.dir/AGIPS_fig.ps', 0, NFAIL )
      CALL OKMRG( 'agpdevices.dir/fig.ps',
     :            'agpdevices.dir/AGIPS_fig.ps', 2, NFAIL )
      CALL BADMRG( 'agpdevices.dir/plots', 'agpdevices.dir/AGIPS_plots',
     :             NFAIL )
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'echo % First >> AGIPS1_plots; '//
     :                           'cp AGIPS1_plots first' )
      CALL BADMRG( 'agpdevices.dir/plots', 'agpdevices.dir/AGIPS_plots',
     :             NFAIL )
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; rmdir plots; '//
     :                           'cp AGIPS2_plots second' )
      CALL OKMRG( 'agpdevices.dir/plots', 'agpdevices.dir/AGIPS_plots',
     :            0, NFAIL )
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'cmp AGIPS1_plots first && '//
     :                           'cmp AGIPS2_plots second',
     :                           EXITSTAT = DIFF )
      IF( DIFF .NE. 0 ) THEN
         PRINT *, 'FAIL: a later plot changes the ones that are kept'
         NFAIL = NFAIL + 1
      END IF
      CALL EXECUTE_COMMAND_LINE( 'chmod 444 agpdevices.dir/fig.ps' )
      OPEN( UNIT = 10, FILE = 'agpdevices.dir/fig.ps', STATUS = 'OLD',
     :      ACTION = 'WRITE', IOSTAT = IOS )
      IF( IOS .EQ. 0 ) THEN
         CLOSE( 10 )
         PRINT *, 'A read-only file is not tested'
      ELSE
         CALL BADMRG( 'agpdevices.dir/fig.ps',
     :                'agpdevices.dir/AGIPS_fig.ps', NFAIL )
      END IF

*  If the new contents cannot be written completely, those that were there
*  stay, and there is no other file but the temporary one with its new
*  name. The limit is more than the size of the temporary file.
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; mkdir -p full; '//
     :                           'cat fig.ps > full/fig.ps' )
      DO I = 1, 2
         CALL LIMFIL( 600 )
         CALL BADMRG( 'agpdevices.dir/full/fig.ps',
     :                'agpdevices.dir/full/AGIPS_fig.ps', NFAIL )
         CALL LIMFIL( 0 )
      END DO
      CALL SHELL( 'cmp fig.ps full/fig.ps && '//
     :            'test "`echo full/*`" = "full/AGIPS1_fig.ps '//
     :            'full/AGIPS2_fig.ps full/fig.ps"',
     :            'a plot that cannot be written has an effect', NFAIL )

*  A file that is there keeps its mode, and is changed in its own place if
*  there are symbolic links to it. The mode is one that a new file does not
*  have with any usual umask.
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'mkdir -p links/a links/b; '//
     :                           'cat fig.ps > links/a/fig.ps; '//
     :                           'chmod 604 links/a/fig.ps; '//
     :                           'ln -s ../a/fig.ps links/b/one.ps; '//
     :                           'ln -s b/one.ps links/two.ps; '//
     :                           'ln -s new.ps links/a/none.ps' )
      CALL OKMRG( 'agpdevices.dir/links/two.ps',
     :            'agpdevices.dir/links/AGIPS_two.ps', 3, NFAIL )
      CALL OKMRG( 'agpdevices.dir/links/a/none.ps',
     :            'agpdevices.dir/links/a/AGIPS_none.ps', 0, NFAIL )
      CALL SHELL( 'cd links; test -h two.ps && test -h b/one.ps && '//
     :            'test -h a/none.ps && test -f a/new.ps && '//
     :            'test "`find . -type f -perm 604`" = ./a/fig.ps && '//
     :            'test "`echo * a/* b/*`" = '//
     :            '"a b two.ps a/fig.ps a/new.ps a/none.ps b/one.ps"',
     :            'a link or the mode of a file has changed', NFAIL )

*  A new file has the mode that other new files have.
      CALL SHELL( 'touch other; '//
     :            'test "`ls -l other | cut -c 1-10`" = '//
     :            '"`ls -l links/a/new.ps | cut -c 1-10`"',
     :            'a new file has another mode than usual', NFAIL )

*  Nothing changes if there is no temporary file, which is so if nothing
*  was drawn.
      CALL NONEW( 'agpdevices.dir/fig.ps',
     :            'agpdevices.dir/AGIPS_fig.ps', NFAIL )
      CALL NONEW( 'agpdevices.dir/none.ps',
     :            'agpdevices.dir/AGIPS_none.ps', NFAIL )

*  A temporary file with nothing in it is what is left of a plot that could
*  not be written.
      CALL LOST( 'agpdevices.dir/fig.ps',
     :           'agpdevices.dir/AGIPS_fig.ps', NFAIL )
      CALL LOST( 'agpdevices.dir/none.ps',
     :           'agpdevices.dir/AGIPS_none.ps', NFAIL )

*  An empty file, and a picture that ends before its first page, are
*  replaced. PGPLOT's own driver leaves the second if nothing is drawn.
      CALL MKEPS( 'agpdevices.dir/empty.ps', 0 )
      CALL OKMRG( 'agpdevices.dir/empty.ps',
     :            'agpdevices.dir/AGIPS_empty.ps', 0, NFAIL )
      CALL MKEPS( 'agpdevices.dir/nopage.ps', NOPAGE )
      CALL OKMRG( 'agpdevices.dir/nopage.ps',
     :            'agpdevices.dir/AGIPS_nopage.ps', 0, NFAIL )

*  A file that is not EPS, or that has been cut short, is not changed.
*  The temporary file is renamed. Giza writes nothing before its first
*  page, so "giza.ps" has been cut. "parts.ps" is cut in the first of its
*  parts, and "lastpart.ps" after the last.
      OPEN( UNIT = 10, FILE = 'agpdevices.dir/text.ps' )
      WRITE( 10, '(A)' ) 'Notes about a plot', 'that is not here'
      CLOSE( 10 )
      CALL DAMAGD( 'agpdevices.dir/text.ps',
     :             'agpdevices.dir/AGIPS_text.ps', NFAIL )
      OPEN( UNIT = 10, FILE = 'agpdevices.dir/header.ps' )
      WRITE( 10, '(A)' ) '%!PS-Adobe-'
      CLOSE( 10 )
      CALL DAMAGD( 'agpdevices.dir/header.ps',
     :             'agpdevices.dir/AGIPS_header.ps', NFAIL )
      CALL MKEPS( 'agpdevices.dir/cut.ps', NOPAGE + 2 )
      CALL DAMAGD( 'agpdevices.dir/cut.ps',
     :             'agpdevices.dir/AGIPS_cut.ps', NFAIL )
      CALL MKEPS( 'agpdevices.dir/tmp.ps', NOPAGE )
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'sed s/PGPLOT/cairo/ tmp.ps '//
     :                           '> giza.ps' )
      CALL DAMAGD( 'agpdevices.dir/giza.ps',
     :             'agpdevices.dir/AGIPS_giza.ps', NFAIL )
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'sed "\$d" fig.ps > lastpart.ps; '//
     :                           'sed "/^ENDAGIFILE/,\$d" fig.ps '//
     :                           '> parts.ps' )
      CALL DAMAGD( 'agpdevices.dir/lastpart.ps',
     :             'agpdevices.dir/AGIPS_lastpart.ps', NFAIL )
      CALL DAMAGD( 'agpdevices.dir/parts.ps',
     :             'agpdevices.dir/AGIPS_parts.ps', NFAIL )

*  The last line of a file may be without its newline.
      CALL MKEPS( 'agpdevices.dir/tmp.ps', ALLPAG )
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; printf "%s" '//
     :                           '"`cat tmp.ps`" > noeol.ps' )
      CALL OKMRG( 'agpdevices.dir/noeol.ps',
     :            'agpdevices.dir/AGIPS_noeol.ps', 2, NFAIL )

*  Lines may end with a carriage return and a line feed.
      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'awk ''{printf "%s\r\n", $0}'' '//
     :                           'fig.ps > crlf.ps' )
      CALL OKMRG( 'agpdevices.dir/crlf.ps',
     :            'agpdevices.dir/AGIPS_crlf.ps', 3, NFAIL )
      CALL OKMRG( 'agpdevices.dir/crlf.ps',
     :            'agpdevices.dir/AGIPS_crlf.ps', 4, NFAIL )

*  Closing a device gives an error if the plot could not be written. The old
*  plot of an accumulating device stays, and there is no other file. The
*  limit there is one that the plot reaches at its end, so that there is a
*  temporary file with most of it.
      CALL SHELL( 'mkdir plot', 'the directory is not made', NFAIL )
      CALL CLOSED( 'agpdevices.dir/plot/a.pdf/PDF', 0, SAI__OK, NFAIL )
      CALL CLOSED( 'agpdevices.dir/plot/b.pdf/PDF', 1000, SAI__OK,
     :             NFAIL )
      CALL CLOSED( 'agpdevices.dir/plot/a.ps/APS', 0, SAI__OK, NFAIL )
      CALL SHELL( 'cp plot/a.ps plot/copy',
     :            'an accumulating device gives no plot', NFAIL )
      INQUIRE( FILE = 'agpdevices.dir/plot/a.ps', SIZE = NBYTE )
      CALL CLOSED( 'agpdevices.dir/plot/a.ps/APS', NBYTE - 100,
     :             SAI__OK, NFAIL )
      CALL CLOSED( 'agpdevices.dir/plot/b.ps/APS', NBYTE - 100,
     :             SAI__OK, NFAIL )
      CALL SHELL( 'cmp plot/a.ps plot/copy && rm -f plot/b.pdf && '//
     :            'test "`echo plot/*`" = '//
     :            '"plot/a.pdf plot/a.ps plot/copy"',
     :            'a plot that is not written has an effect', NFAIL )

*  An error that there is already stays the only one.
      CALL CLOSED( 'agpdevices.dir/plot/a.ps/APS', NBYTE - 100,
     :             AGI__NOCUP, NFAIL )
      CALL SHELL( 'test "`echo plot/*`" = '//
     :            '"plot/a.pdf plot/a.ps plot/copy"',
     :            'part of a plot is left after an error', NFAIL )

*  The next plot is added to the old one.
      CALL CLOSED( 'agpdevices.dir/plot/a.ps/APS', 0, SAI__OK, NFAIL )
      CALL SHELL( 'test `grep -c ^BEGINAGIFILE plot/a.ps` = 2',
     :            'no plot is added after one that failed', NFAIL )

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


      SUBROUTINE SHELL( COMAND, TEXT, NFAIL )

*  Check that a command succeeds in the directory of the test files. TEXT
*  says what is wrong if it does not.

      IMPLICIT NONE

      CHARACTER COMAND*(*)
      CHARACTER TEXT*(*)
      INTEGER NFAIL

      INTEGER ISTAT

      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir && '//COMAND,
     :                           EXITSTAT = ISTAT )
      IF( ISTAT .NE. 0 ) THEN
         PRINT *, 'FAIL: ', TEXT
         NFAIL = NFAIL + 1
      END IF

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


      SUBROUTINE MKEPS( FILE, NLINE )

*  Write the first NLINE lines of an EPS file with one picture. It has
*  the structure of those that PGPLOT writes.

      IMPLICIT NONE

      CHARACTER FILE*(*)
      INTEGER NLINE

      CHARACTER LINES( 11 )*30
      INTEGER CHR_LEN
      INTEGER I

      DATA LINES / '%!PS-Adobe-3.0 EPSF-3.0',
     :             '%%Creator: PGPLOT',
     :             '%%BoundingBox: (atend)',
     :             '%%Orientation: Portrait',
     :             '%%EndComments',
     :             '%%Page: 1 1',
     :             '100 100 moveto 99 99 rlineto',
     :             'stroke showpage',
     :             '%%Trailer',
     :             '%%BoundingBox: 100 100 200 200',
     :             '%%EOF' /

      OPEN( UNIT = 10, FILE = FILE, STATUS = 'REPLACE' )
      DO I = 1, NLINE
         WRITE( 10, '(A)' ) LINES( I )( : CHR_LEN( LINES( I ) ) )
      END DO
      CLOSE( 10 )

      END


      SUBROUTINE OKMRG( OLD, NEW, NPIC, NFAIL )

*  Check that AGP1_MERGE adds the picture in one EPS file to another and
*  removes the first. NPIC is the number of pictures that are marked as
*  parts of the resulting file, which is zero if it has only one.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER OLD*(*)
      CHARACTER NEW*(*)
      INTEGER NPIC
      INTEGER NFAIL

      CHARACTER LINE*80
      INTEGER IOS
      INTEGER N
      INTEGER STATUS
      LOGICAL THERE

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL MKEPS( NEW, 11 )
      CALL AGP1_MERGE( OLD, NEW, .FALSE., STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', OLD, ''' is not written:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      INQUIRE( FILE = NEW, EXIST = THERE )
      IF( THERE ) THEN
         PRINT *, 'FAIL: ''', NEW, ''' is not removed'
         NFAIL = NFAIL + 1
      END IF

      N = 0
      OPEN( UNIT = 10, FILE = OLD, STATUS = 'OLD', IOSTAT = IOS )
      IF( IOS .NE. 0 ) N = -1
      DO WHILE( IOS .EQ. 0 )
         READ( 10, '(A)', IOSTAT = IOS ) LINE
         IF( IOS .EQ. 0 .AND. LINE .EQ. 'BEGINAGIFILE' ) N = N + 1
      END DO
      CLOSE( 10 )
      IF( N .NE. NPIC ) THEN
         PRINT *, 'FAIL: ''', OLD, ''' has ', N, ' parts, not ', NPIC
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE NONEW( OLD, NEW, NFAIL )

*  Check that AGP1_MERGE does not change any file, and makes none, if the
*  second file does not exist. The first may be missing too.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER OLD*(*)
      CHARACTER NEW*(*)
      INTEGER NFAIL

      INTEGER DIFF
      INTEGER STATUS

      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'cksum *.ps > sums' )
      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP1_MERGE( OLD, NEW, .FALSE., STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', NEW, ''' is missed:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      CALL EXECUTE_COMMAND_LINE( 'cd agpdevices.dir; '//
     :                           'cksum *.ps | cmp - sums',
     :                           EXITSTAT = DIFF )
      IF( DIFF .NE. 0 ) THEN
         PRINT *, 'FAIL: a file changes without ''', NEW, ''''
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE LOST( OLD, NEW, NFAIL )

*  Check that AGP1_MERGE gives messages that name both files if the second
*  is empty, that it removes the second, and that it does not change any
*  other file. The first may be missing.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER OLD*(*)
      CHARACTER NEW*(*)
      INTEGER NFAIL

      INTEGER STATUS

      CALL SHELL( 'cksum *.ps > sums', 'the files cannot be read',
     :            NFAIL )
      CALL MKEPS( NEW, 0 )
      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP1_MERGE( OLD, NEW, .FALSE., STATUS )
      CALL CHKERR( NEW, ''''//OLD//'''', ''''//NEW//'''', STATUS,
     :             NFAIL )
      CALL ERR_RLSE
      CALL SHELL( 'cksum *.ps | cmp - sums',
     :            'an empty '''//NEW//''' has an effect', NFAIL )

      END


      SUBROUTINE BADMRG( OLD, NEW, NFAIL )

*  Check that AGP1_MERGE gives messages that name both files if it cannot
*  write the first, and that it gives the second a name that was not in
*  use. That name has a number after "AGIPS".

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER OLD*(*)
      CHARACTER NEW*(*)
      INTEGER NFAIL

      INTEGER CHR_LEN

      CHARACTER KEPT*80
      INTEGER I
      INTEGER N
      INTEGER STATUS
      LOGICAL THERE

      I = INDEX( NEW, 'AGIPS_' )
      N = 0
      THERE = .TRUE.
      DO WHILE( THERE )
         N = N + 1
         WRITE( KEPT, '(A,I0,A)' ) NEW( : I + 4 ), N, NEW( I + 5 : )
         INQUIRE( FILE = KEPT, EXIST = THERE )
      END DO

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL MKEPS( NEW, 11 )
      CALL AGP1_MERGE( OLD, NEW, .FALSE., STATUS )
      CALL CHKERR( OLD, ''''//OLD//'''',
     :             ''''//KEPT( : CHR_LEN( KEPT ) )//'''', STATUS,
     :             NFAIL )
      CALL ERR_RLSE

      INQUIRE( FILE = NEW, EXIST = THERE )
      IF( THERE ) THEN
         PRINT *, 'FAIL: ''', NEW, ''' is not renamed'
         NFAIL = NFAIL + 1
      END IF
      INQUIRE( FILE = KEPT, EXIST = THERE )
      IF( .NOT. THERE ) THEN
         PRINT *, 'FAIL: ''', KEPT( : CHR_LEN( KEPT ) ), ''' is missing'
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE DAMAGD( OLD, NEW, NFAIL )

*  Check that AGP1_MERGE gives messages that name both files, and does
*  not change either of them, if the first cannot be read.

      IMPLICIT NONE

      CHARACTER OLD*(*)
      CHARACTER NEW*(*)
      INTEGER NFAIL

      INTEGER DIFF

      CALL EXECUTE_COMMAND_LINE( 'cp '//OLD//' '//OLD//'.copy' )
      CALL BADMRG( OLD, NEW, NFAIL )
      CALL EXECUTE_COMMAND_LINE( 'cmp '//OLD//' '//OLD//'.copy',
     :                           EXITSTAT = DIFF )
      IF( DIFF .NE. 0 ) THEN
         PRINT *, 'FAIL: ''', OLD, ''' is changed'
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE CLOSED( DEVICE, LIMIT, GIVEN, NFAIL )

*  Draw a plot of more than 1000 bytes, and call AGP_DEACT with the status
*  GIVEN and files limited to LIMIT bytes, or not limited if that is zero.
*  Check that it reports a plot that could not be written, if there was no
*  error before.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      INTEGER LIMIT
      INTEGER GIVEN
      INTEGER NFAIL

      INTEGER I
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP_ACTIV( STATUS )
      CALL AGP1_PGBEG( ' ', DEVICE, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not opened:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL PGMOVE( 0.0, 0.0 )
      DO I = 1, 1000
         CALL PGDRAW( MOD( I*0.377, 1.0 ), MOD( I*0.619, 1.0 ) )
      END DO

      STATUS = GIVEN
      IF( GIVEN .NE. SAI__OK ) CALL ERR_REP( ' ', 'An earlier error',
     :                                       STATUS )
      CALL LIMFIL( LIMIT )
      CALL AGP_DEACT( STATUS )
      CALL LIMFIL( 0 )

      IF( GIVEN .NE. SAI__OK ) THEN
         IF( STATUS .NE. GIVEN ) THEN
            PRINT *, 'FAIL: ''', DEVICE, ''' changes the status to',
     :               STATUS
            NFAIL = NFAIL + 1
         END IF
         STATUS = SAI__ERROR
         CALL CHKERR( DEVICE, 'An earlier error', 'An earlier error',
     :                STATUS, NFAIL )
      ELSE IF( LIMIT .GT. 0 ) THEN
         CALL CHKERR( DEVICE, 'The plot could not be written: agpdev',
     :                'File too large', STATUS, NFAIL )
      ELSE IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not closed:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE CHKERR( NAME, TEXT1, TEXT2, STATUS, NFAIL )

*  Check that STATUS is SAI__ERROR and that each of the given texts is in
*  one of the pending messages, then annul the error.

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
      LOGICAL FOUND1
      LOGICAL FOUND2

      IF( STATUS .NE. SAI__ERROR ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' gives status', STATUS
         NFAIL = NFAIL + 1
         IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
         RETURN
      END IF

      FOUND1 = .FALSE.
      FOUND2 = .FALSE.
      LSTAT = STATUS
      DO WHILE( LSTAT .NE. SAI__OK )
         CALL ERR_LOAD( PARAM, PARLEN, OPSTR, OPLEN, LSTAT )
         IF( LSTAT .NE. SAI__OK ) THEN
            IF( INDEX( OPSTR, TEXT1 ) .GT. 0 ) FOUND1 = .TRUE.
            IF( INDEX( OPSTR, TEXT2 ) .GT. 0 ) FOUND2 = .TRUE.
            IF( INDEX( OPSTR, TEXT1 ) .EQ. 0 .AND.
     :          INDEX( OPSTR, TEXT2 ) .EQ. 0 ) THEN
               PRINT *, '''', NAME, ''' gives the message: ',
     :                  OPSTR( : OPLEN )
            END IF
         END IF
      END DO

      IF( .NOT. FOUND1 .OR. .NOT. FOUND2 ) THEN
         PRINT *, 'FAIL: ''', NAME, ''' gives no message with ''',
     :            TEXT1, ''' or none with ''', TEXT2, ''''
         NFAIL = NFAIL + 1
      END IF
      STATUS = SAI__OK

      END
