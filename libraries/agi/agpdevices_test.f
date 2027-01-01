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
*     uses, how they are merged, which devices add plots to a PDF or SVG
*     file, when a device is closed, and what happens then if a plot
*     cannot be written. It gets the size in pixels of a page in a file
*     and in a window. The windows that it opens are not on a screen.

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
*     29-DEC-2026 (TIMJ):
*        Test windows.
*     31-DEC-2026 (TIMJ):
*        Test AGP_NPIX and the device null.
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
      INTEGER NOPAGE             ! Lines before the page in MKEPS
      PARAMETER ( NOPAGE = 5 )
      INTEGER ALLPAG             ! All lines in MKEPS
      PARAMETER ( ALLPAG = 11 )

*  Local Variables:
      CHARACTER GONE( NGONE )*8  ! Devices without a driver
      CHARACTER LONG*(AGP__SZUSP)! A file name with directories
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
      CALL OKNAME( 'apdf_l', '/APDF', 'AGI_APDF', NFAIL )
      CALL OKNAME( 'apdf_p', '/AVPDF', 'AGI_AVPDF', NFAIL )
      CALL OKNAME( 'asvg_l', '/ASVG', 'AGI_ASVG', NFAIL )
      CALL OKNAME( 'asvg_p', '/AVSVG', 'AGI_AVSVG', NFAIL )
      CALL OKNAME( 'ps_l', '/PS', 'AGI_2701_0', NFAIL )
      CALL OKNAME( 'epsfcol_p', '/VCPS', 'AGI_2722_0', NFAIL )
      CALL OKNAME( 'tpng', '/TPNG', 'AGI_TPNG', NFAIL )

*  The device that writes nothing.
      CALL OKNAME( 'null', '/NULL', 'AGI_NULL', NFAIL )
      CALL OKNAME( '/null', '/NULL', 'AGI_NULL', NFAIL )

*  The windows, and names that mean the same.
      CALL OKNAME( 'xwindows', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'x2windows', 'xwindows2/GWM', 'AGI_3801_2', NFAIL )
      CALL OKNAME( 'x3windows', 'xwindows3/GWM', 'AGI_3802_3', NFAIL )
      CALL OKNAME( 'x4windows', 'xwindows4/GWM', 'AGI_3803_4', NFAIL )
      CALL OKNAME( 'x5windows', 'xwindows5/GWM', 'AGI_GWM_5', NFAIL )
      CALL OKNAME( 'x9windows', 'xwindows9/GWM', 'AGI_GWM_9', NFAIL )
      CALL OKNAME( 'x9w', 'xwindows9/GWM', 'AGI_GWM_9', NFAIL )
      CALL OKNAME( 'xserve', '/XSERVE', 'AGI_XSERVE', NFAIL )
      CALL OKNAME( 'XWINDOWS', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'xwindow', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'XWindow', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'xw', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'XW', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'x2w', 'xwindows2/GWM', 'AGI_3801_2', NFAIL )
      CALL OKNAME( 'x2windows_1', 'xwindows2/GWM', 'AGI_3801_2', NFAIL )
      CALL OKNAME( 'xs', '/XSERVE', 'AGI_XSERVE', NFAIL )
      CALL OKNAME( '/gwm', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'xwindows/gwm', 'xwindows/GWM', 'AGI_3800_1', NFAIL )
      CALL OKNAME( 'xwindows2/GWM', 'xwindows2/GWM', 'AGI_3801_2',
     :             NFAIL )
      CALL OKNAME( '/xserve', '/XSERVE', 'AGI_XSERVE', NFAIL )

*  A window with a name of its own has an AGI name of its own. It depends
*  on the window and not on the way in which that is given.
      CALL OKNAME( 'map7/GWM', 'map7/GWM', 'AGI_W_MAP7', NFAIL )
      CALL OKNAME( 'map_7/gwm', 'map_7/GWM', 'AGI_W_MAP_7', NFAIL )
      CALL OKNAME( 'xw;map7', 'map7/GWM', 'AGI_W_MAP7', NFAIL )
      CALL OKNAME( 'x3windows;map7', 'map7/GWM', 'AGI_W_MAP7', NFAIL )
      CALL OKNAME( 'map7/xserve', 'map7/XSERVE', 'AGI_W_MAP7', NFAIL )
      CALL OKNAME( 'ninechars/GWM', 'ninechars/GWM', 'AGI_W_NINECHARS',
     :             NFAIL )
      CALL OKNAME( 'x2windows;xwindows3', 'xwindows3/GWM', 'AGI_3802_3',
     :             NFAIL )
      CALL OKNAME( 'xwindows2/xserve', 'xwindows2/XSERVE', 'AGI_3801_2',
     :             NFAIL )
      CALL OKNAME( 'xserve/gwm', 'xserve/GWM', 'AGI_XSERVE', NFAIL )

*  The AGI name is a code if it has no room for the name of the window, or
*  HDS could not tell it from another one.
      CALL OKNAME( 'Map7/GWM', 'Map7/GWM', 'AGI_W4EWDI0SRQ2', NFAIL )
      CALL OKNAME( 'map-7/GWM', 'map-7/GWM', 'AGI_W4C0IX0IVSE', NFAIL )
      CALL OKNAME( 'averylongname/GWM', 'averylongname/GWM',
     :             'AGI_W44OUL22ELY', NFAIL )

      CALL OKSPEC( 'AGI_3801_2', 'x2windows', 'xwindows2/GWM', NFAIL )
      CALL OKSPEC( 'AGI_GWM_5', 'x5windows', 'xwindows5/GWM', NFAIL )
      CALL OKSPEC( 'AGI_W_MAP7', 'xwindows;map7', 'map7/GWM', NFAIL )
      CALL OKSPEC( 'AGI_W4EWDI0SRQ2', ' ', ' ', NFAIL )
      CALL OKSPEC( 'AGI_WD', ' ', ' ', NFAIL )

      CALL BADNAM( 'x', 'Ambiguous graphics device', '''x''', NFAIL )
      CALL BADNAM( 'X', 'Ambiguous graphics device', '''X''', NFAIL )

*  PGPLOT also has a window that goes with its program, which is only for
*  those that call PGPLOT themselves.
      CALL BADNAM( '/xw', 'Unknown graphics device', '''xw''', NFAIL )
      CALL BADNAM( '/XWINDOW', 'Unknown graphics device', '''XWINDOW''',
     :             NFAIL )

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
      CALL OKNAME( 'apdf_l;fig.pdf', 'fig.pdf/APDF', 'AGI_APDF', NFAIL )
      CALL OKNAME( 'apdf_p;fig.pdf', 'fig.pdf/AVPDF', 'AGI_AVPDF',
     :             NFAIL )
      CALL OKNAME( 'asvg_l;fig.svg', 'fig.svg/ASVG', 'AGI_ASVG', NFAIL )
      CALL OKNAME( 'asvg_p;fig.svg', 'fig.svg/AVSVG', 'AGI_AVSVG',
     :             NFAIL )
      CALL OKNAME( 'fig.pdf/apdf', 'fig.pdf/APDF', 'AGI_APDF', NFAIL )
      CALL OKNAME( 'fig.pdf/avpdf', 'fig.pdf/AVPDF', 'AGI_AVPDF',
     :             NFAIL )
      CALL OKNAME( 'fig.svg/asvg', 'fig.svg/ASVG', 'AGI_ASVG', NFAIL )
      CALL OKNAME( 'fig.svg/avsvg', 'fig.svg/AVSVG', 'AGI_AVSVG',
     :             NFAIL )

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

*  A name can be abbreviated. An abbreviation that fits an accumulating
*  PDF or SVG device and one other means the other.
      CALL ABBREV( NFAIL )
      CALL OKNAME( '/ap', '/APS', 'AGI_2703_0', NFAIL )
      CALL OKNAME( '/avp', '/AVPS', 'AGI_2702_0', NFAIL )
      CALL OKNAME( '/apd', '/APDF', 'AGI_APDF', NFAIL )
      CALL OKNAME( '/avpd', '/AVPDF', 'AGI_AVPDF', NFAIL )
      CALL OKNAME( '/as', '/ASVG', 'AGI_ASVG', NFAIL )
      CALL OKNAME( '/avs', '/AVSVG', 'AGI_AVSVG', NFAIL )
      CALL BADNAM( 'apdf', 'Ambiguous graphics device', 'apdf', NFAIL )
      CALL BADNAM( 'as', 'Ambiguous graphics device', 'as', NFAIL )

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

*  PGPLOT itself adds to a PDF or SVG file, so there is no other file.
      CALL OKADD( 'fig.pdf/APDF', 'fig.pdf/PDF', .TRUE., NFAIL )
      CALL OKADD( 'fig.pdf/AVPDF', 'fig.pdf/VPDF', .TRUE., NFAIL )
      CALL OKADD( 'fig.svg/ASVG', 'fig.svg/SVG', .TRUE., NFAIL )
      CALL OKADD( 'fig.svg/AVSVG', 'fig.svg/VSVG', .TRUE., NFAIL )
      CALL OKADD( '/APDF', '/PDF', .TRUE., NFAIL )
      CALL OKADD( '/AVSVG', '/VSVG', .TRUE., NFAIL )
      CALL OKADD( '/a/b.c/fig;2.pdf/AVPDF', '/a/b.c/fig;2.pdf/VPDF',
     :            .TRUE., NFAIL )
      CALL OKADD( '"sub/fig.svg"/ASVG', '"sub/fig.svg"/SVG', .TRUE.,
     :            NFAIL )
      CALL OKADD( 'fig.pdf/PDF', 'fig.pdf/PDF', .FALSE., NFAIL )
      CALL OKADD( 'fig.pdf/VPDF', 'fig.pdf/VPDF', .FALSE., NFAIL )
      CALL OKADD( 'fig.svg/SVG', 'fig.svg/SVG', .FALSE., NFAIL )
      CALL OKADD( 'fig.svg/VSVG', 'fig.svg/VSVG', .FALSE., NFAIL )
      CALL OKADD( 'APDF/PNG', 'APDF/PNG', .FALSE., NFAIL )
      CALL OKADD( 'AGIPS_fig.ps/PS', 'AGIPS_fig.ps/PS', .FALSE., NFAIL )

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

*  AGP knows whether the open device adds plots, and which AGI name it
*  has, although PGPLOT gives the same type for "PDF" and "APDF".
      CALL SHELL( 'mkdir add', 'the directory is not made', NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.pdf/APDF', 'AGI_APDF',
     :             'AGI_PDF', .TRUE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.pdf/AVPDF', 'AGI_AVPDF',
     :             'AGI_VPDF', .TRUE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.svg/ASVG', 'AGI_ASVG',
     :             'AGI_SVG', .TRUE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.svg/AVSVG', 'AGI_AVSVG',
     :             'AGI_VSVG', .TRUE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.ps/ACPS', 'AGI_2723_0',
     :             'AGI_2722_0', .TRUE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.pdf/PDF', 'AGI_PDF',
     :             'AGI_APDF', .FALSE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.svg/VSVG', 'AGI_VSVG',
     :             'AGI_AVSVG', .FALSE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.ps/CPS', 'AGI_2721_0',
     :             'AGI_2720_0', .FALSE., NFAIL )
      CALL OPENED( 'agpdevices.dir/add/a.png/PNG', 'AGI_PNG',
     :             'AGI_TPNG', .FALSE., NFAIL )
      CALL SHELL( 'test "`ls add`" = ""',
     :            'a device without a plot leaves a file', NFAIL )

*  The device null writes no file, also if it has a plot and a file name.
      CALL OPENED( 'agpdevices.dir/add/a/NULL', 'AGI_NULL', 'AGI_PNG',
     :             .FALSE., NFAIL )
      CALL ADDLIN( 'agpdevices.dir/add/a/NULL', 0.2, NFAIL )
      CALL SHELL( 'test "`ls add`" = ""', 'the device null leaves a '//
     :            'file', NFAIL )

*  An accumulating SVG device adds the plot to the old one, and the
*  other replaces it. If the new plot cannot be written, the old one
*  stays.
*  Cairo writes "stroke-width" once for each line, in all its versions.
      CALL ADDLIN( 'agpdevices.dir/add/a.svg/SVG', 0.2, NFAIL )
      CALL ADDLIN( 'agpdevices.dir/add/a.svg/SVG', 0.4, NFAIL )
      CALL SHELL( 'test `grep -c stroke-width add/a.svg` = 1',
     :            'the old plot is not replaced', NFAIL )
      CALL SHELL( 'cp add/a.svg add/copy', 'there is no plot', NFAIL )
      INQUIRE( FILE = 'agpdevices.dir/add/a.svg', SIZE = NBYTE )
      CALL CLOSED( 'agpdevices.dir/add/a.svg/ASVG', NBYTE, SAI__OK,
     :             NFAIL )
      CALL SHELL( 'cmp add/a.svg add/copy && '//
     :            'test "`echo add/*`" = "add/a.svg add/copy"',
     :            'a plot that is not added has an effect', NFAIL )
      CALL ADDLIN( 'agpdevices.dir/add/a.svg/ASVG', 0.6, NFAIL )
      CALL SHELL( 'test `grep -c stroke-width add/a.svg` = 2',
     :            'the plot is not added', NFAIL )

*  A file of another program is not changed by an accumulating device.
      CALL SHELL( 'echo Notes > add/text.pdf; cp add/text.pdf add/old',
     :            'the file is not made', NFAIL )
      CALL NOOPEN( 'agpdevices.dir/add/text.pdf/APDF', NFAIL )
      CALL SHELL( 'cmp add/text.pdf add/old',
     :            'the file of another program is changed', NFAIL )

*  AGI_ANNUL closes a device that AGP has opened, since AGP_DEACT is not
*  used by an application that draws nothing. The next one in the same
*  process can use another file or device.
      CALL PSX_PUTENV( 'AGI_USER', 'agpdevices.dir', STATUS )
      CALL ANNULS( NFAIL )
      CALL LOOK( 'null', .FALSE., .FALSE., SAI__OK, NFAIL )
      CALL LOOK( 'null', .FALSE., .TRUE., SAI__OK, NFAIL )

*  AGI does not close a device that the program has opened itself.
      CALL OWNDVS( NFAIL )

*  A program can close the device of AGP itself. A plot that could not
*  be written is an error then too, and is not one of the next plot.
      CALL OWNCLS( 'aps_l', 'ps', NFAIL )
      CALL OWNCLS( 'apdf_l', 'pdf', NFAIL )
      CALL OWNCLS( 'svg_l', 'svg', NFAIL )
      CALL OWNCLS( 'png', 'png', NFAIL )

*  A device that cannot be opened has no effect on the next one.
      CALL SHELL( 'rm -rf life; mkdir life',
     :            'the directory is not made', NFAIL )
      CALL VIEWS( 'asvg_l;agpdevices.dir/life/a.svg', NFAIL )
      CALL NOFILE( 'asvg_l;agpdevices.dir/life/none/a.svg', NFAIL )
      CALL VIEWS( 'asvg_l;agpdevices.dir/life/b.svg', NFAIL )

*  Compare them without the numbers that Cairo gives to parts of a plot,
*  which it counts from the start of the process.
      CALL SHELL( 'cd life; for i in a b; do sed '//
     :            '"s/source-[0-9]*//g; s/checksum=.*//" '//
     :            '$i.svg > $i; done; cmp a b',
     :            'a device that is not opened changes the next plot',
     :            NFAIL )

*  AGP_NVIEW does not draw on a device that is not that of the picture.
      CALL SHELL( 'rm -rf life; mkdir life',
     :            'the directory is not made', NFAIL )
      CALL AGILIN( 'aps_l;agpdevices.dir/life/a.ps', 0.2, NFAIL )
      CALL AGILIN( 'apdf_l;agpdevices.dir/life/a.pdf', 0.2, NFAIL )
      CALL AGILIN( 'asvg_l;agpdevices.dir/life/a.svg', 0.2, NFAIL )
      CALL SHELL( 'cd life; for i in ps pdf svg; do '//
     :            'cp a.$i copy.$i; done', 'there is no plot', NFAIL )
      CALL MIXED( 'aps_l;agpdevices.dir/life/a.ps', NFAIL )
      CALL MIXED( 'apdf_l;agpdevices.dir/life/a.pdf', NFAIL )
      CALL MIXED( 'asvg_l;agpdevices.dir/life/a.svg', NFAIL )
      CALL SHELL( 'cmp life/a.ps life/copy.ps && '//
     :            'cmp life/a.pdf life/copy.pdf && '//
     :            'cmp life/a.svg life/copy.svg',
     :            'a picture is cleared on the wrong device', NFAIL )

      CALL WINDWS( NFAIL )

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


      SUBROUTINE OKSPEC( AGIDEV, GNSDEV, PGPDEV, NFAIL )

*  Check the GNS and PGPLOT names that an AGI workstation name stands for.
*  They are blank if it should be rejected.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'

      CHARACTER AGIDEV*(*)
      CHARACTER GNSDEV*(*)
      CHARACTER PGPDEV*(*)
      INTEGER NFAIL

      CHARACTER SPEC( 2 )*(AGP__SZUSP)
      INTEGER I
      INTEGER STATUS

      CALL ERR_MARK
      DO I = 1, 2
         STATUS = SAI__OK
         CALL AGP_ASPEC( AGIDEV, I .EQ. 1, SPEC( I ), STATUS )
         IF( STATUS .NE. SAI__OK ) THEN
            SPEC( I ) = ' '
            CALL ERR_ANNUL( STATUS )
         END IF
      END DO
      CALL ERR_RLSE
      IF( SPEC( 1 ) .NE. GNSDEV .OR. SPEC( 2 ) .NE. PGPDEV ) THEN
         PRINT *, 'FAIL: ''', AGIDEV, ''' gives ''', SPEC( 1 )( : 30 ),
     :            ''' and ''', SPEC( 2 )( : 30 ), ''''
         NFAIL = NFAIL + 1
      END IF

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


      SUBROUTINE ABBREV( NFAIL )

*  Check that every abbreviation of the name of a device that is not an
*  accumulating PDF or SVG device means what it does in a table without
*  those.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'
      INCLUDE 'agp/AGP_COM'

      INTEGER NFAIL

      EXTERNAL AGP1_INIT
      INTEGER CHR_LEN

      CHARACTER NAME*(AGP__SZGTY)
      INTEGER I
      INTEGER J
      INTEGER L
      INTEGER STATUS
      INTEGER TYPE
      INTEGER WANT
      LOGICAL GNS

      DO J = 1, 2
         GNS = J .EQ. 1
         DO I = 1, AGP__NDEV
            IF( GNS ) THEN
               NAME = AGP_GTY( I )
            ELSE
               NAME = AGP_PTY( I )
            END IF
            CALL PLAIN( NAME, GNS, WANT )
            IF( WANT .NE. 0 ) THEN
               DO L = 1, CHR_LEN( NAME )
                  CALL PLAIN( NAME( : L ), GNS, WANT )
                  STATUS = SAI__OK
                  CALL ERR_MARK
                  CALL AGP1_FNDTY( NAME( : L ), ' ', GNS, TYPE, STATUS )
                  IF( WANT .EQ. 0 ) THEN
                     CALL CHKERR( NAME( : L ), 'Ambiguous',
     :                            NAME( : L ), STATUS, NFAIL )
                  ELSE IF( STATUS .NE. SAI__OK ) THEN
                     PRINT *, 'FAIL: ''', NAME( : L ),
     :                        ''' is rejected:'
                     CALL ERR_FLUSH( STATUS )
                     NFAIL = NFAIL + 1
                  ELSE IF( TYPE .NE. WANT ) THEN
                     PRINT *, 'FAIL: ''', NAME( : L ), ''' means ',
     :                        AGP_GTY( TYPE ), ', not ', AGP_GTY( WANT )
                     NFAIL = NFAIL + 1
                  END IF
                  CALL ERR_RLSE
               END DO
            END IF
         END DO
      END DO

      END


      SUBROUTINE PLAIN( NAME, GNS, WANT )

*  Look for a name or an abbreviation in the table of devices, without
*  the accumulating PDF and SVG devices. WANT is the index of the first
*  device with this name, or else of the only one with a name that
*  starts with it, or else zero.

      IMPLICIT NONE
      INCLUDE 'agp/AGP_CONST'
      INCLUDE 'agp/AGP_COM'

      CHARACTER NAME*(*)
      LOGICAL GNS
      INTEGER WANT

      EXTERNAL AGP1_INIT

      CHARACTER ENTRY*(AGP__SZGTY)
      INTEGER I
      INTEGER N

      N = 0
      WANT = 0
      DO I = 1, AGP__NDEV
         IF( GNS ) THEN
            ENTRY = AGP_GTY( I )
         ELSE
            ENTRY = AGP_PTY( I )
         END IF
         IF( AGP_ANM( I ) .NE. 'AGI_APDF' .AND.
     :       AGP_ANM( I ) .NE. 'AGI_AVPDF' .AND.
     :       AGP_ANM( I ) .NE. 'AGI_ASVG' .AND.
     :       AGP_ANM( I ) .NE. 'AGI_AVSVG' ) THEN
            IF( ENTRY .EQ. NAME ) THEN
               WANT = I
               RETURN
            ELSE IF( INDEX( ENTRY, NAME ) .EQ. 1 ) THEN
               WANT = I
               N = N + 1
            END IF
         END IF
      END DO
      IF( N .GT. 1 ) WANT = 0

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


      SUBROUTINE OKADD( PGPDEV, NEWDEV, ADDS, NFAIL )

*  Check the device that AGP1_ACCUM gives for a PGPLOT device, and
*  whether it says that the device adds to a PDF or SVG file.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agp/AGP_CONST'
      INCLUDE 'agi_eps'

      CHARACTER PGPDEV*(*)
      CHARACTER NEWDEV*(*)
      LOGICAL ADDS
      INTEGER NFAIL

      INTEGER CHR_LEN

      CHARACTER DEVNAM*(AGP__SZUSP)
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      DEVNAM = PGPDEV
      ADDPLT = .NOT. ADDS
      CALL AGP1_ACCUM( DEVNAM, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', PGPDEV, ''' is rejected:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      ELSE IF( DEVNAM .NE. NEWDEV .OR. ( ADDPLT .NEQV. ADDS ) ) THEN
         PRINT *, 'FAIL: ''', PGPDEV, ''' gives ''',
     :            DEVNAM( : CHR_LEN( DEVNAM ) ), ''' and ', ADDPLT
         NFAIL = NFAIL + 1
      END IF
      ADDPLT = .FALSE.
      CALL ERR_RLSE

      END


      SUBROUTINE OPENED( DEVICE, AGINAM, OTHER, ADDS, NFAIL )

*  Open a device and close it, and check that AGP_ACCUM says in between
*  whether it adds plots, but says that it does not at any other time.
*  Check that AGP1_CHKDV accepts the AGI name of the device and rejects
*  another.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

      CHARACTER DEVICE*(*)
      CHARACTER AGINAM*(*)
      CHARACTER OTHER*(*)
      LOGICAL ADDS
      INTEGER NFAIL

      INTEGER STATUS
      LOGICAL AFTER
      LOGICAL BEFORE
      LOGICAL DURING

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP_ACCUM( BEFORE, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP1_PGBEG( ' ', DEVICE, STATUS )
      CALL AGP_ACCUM( DURING, STATUS )
      CALL AGP1_CHKDV( AGINAM, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not ''', AGINAM, ''':'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL AGP1_CHKDV( OTHER, STATUS )
      IF( STATUS .EQ. AGI__DIFDV ) THEN
         CALL ERR_ANNUL( STATUS )
      ELSE
         PRINT *, 'FAIL: ''', DEVICE, ''' passes for ''', OTHER, ''''
         NFAIL = NFAIL + 1
      END IF
      CALL AGP_DEACT( STATUS )
      CALL AGP_ACCUM( AFTER, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not closed:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      IF( BEFORE .OR. ( DURING .NEQV. ADDS ) .OR. AFTER ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' adds plots: ', BEFORE,
     :            DURING, AFTER
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE NOOPEN( DEVICE, NFAIL )

*  Check that a device cannot be opened, and that AGP does not say then
*  that plots are added.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'
      INCLUDE 'agi_eps'

      CHARACTER DEVICE*(*)
      INTEGER NFAIL

      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP1_PGBEG( ' ', DEVICE, STATUS )
      IF( STATUS .NE. AGI__WKNOP ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives status', STATUS
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      IF( ADDPLT ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' adds plots but is not open'
         NFAIL = NFAIL + 1
      END IF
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


      SUBROUTINE ADDLIN( DEVICE, X, NFAIL )

*  Open a device, draw a vertical line at the position X, from 0 to 1,
*  and close it.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      REAL X
      INTEGER NFAIL

      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP_ACTIV( STATUS )
      CALL AGP1_PGBEG( ' ', DEVICE, STATUS )
      CALL PGMOVE( X, 0.0 )
      CALL PGDRAW( X, 1.0 )
      CALL AGP_DEACT( STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' does not draw a line:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE AGILIN( DEVICE, X, NFAIL )

*  Draw a vertical line at the position X, from 0 to 1, in the current
*  AGI picture of a device, which is cleared first.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      REAL X
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      IF( STATUS .EQ. SAI__OK ) THEN
         CALL PGSWIN( 0.0, 1.0, 0.0, 1.0 )
         CALL PGMOVE( X, 0.0 )
         CALL PGDRAW( X, 1.0 )
      END IF
      CALL ERR_BEGIN( STATUS )
      CALL AGP_DEACT( STATUS )
      CALL ERR_END( STATUS )
      CALL AGI_ANNUL( ID, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' does not draw in a picture:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE ANNULS( NFAIL )

*  Check for every device in the table that draws in a file that AGI
*  closes it, with and without an error, and what is in the files then.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'
      INCLUDE 'agp/AGP_CONST'
      INCLUDE 'agp/AGP_COM'

      INTEGER NFAIL

      EXTERNAL AGP1_INIT
      INTEGER CHR_LEN
      LOGICAL AGP1_WINDW

      CHARACTER EXT*3
      CHARACTER TYPE*(AGP__SZGTY)
      INTEGER I
      INTEGER J
      INTEGER L
      INTEGER LE
      INTEGER GIVEN( 2 )
      LOGICAL ADDS

      DATA GIVEN / SAI__OK, AGI__NOCUP /

      DO I = 1, AGP__NDEV
         IF( .NOT. AGP1_WINDW( I ) .AND. AGP_PTY( I ) .NE. 'NULL' ) THEN
            TYPE = AGP_GTY( I )
            L = CHR_LEN( TYPE )

*  The types of the devices that add plots start with an "A", and the
*  type of each device ends with that of its file.
            ADDS = AGP_PTY( I )( 1 : 1 ) .EQ. 'A'
            EXT = 'ps'
            IF( INDEX( AGP_PTY( I ), 'PDF' ) .GT. 0 ) EXT = 'pdf'
            IF( INDEX( AGP_PTY( I ), 'SVG' ) .GT. 0 ) EXT = 'svg'
            IF( INDEX( AGP_PTY( I ), 'PNG' ) .GT. 0 ) EXT = 'png'
            LE = CHR_LEN( EXT )

            DO J = 1, 2
               CALL SHELL( 'rm -rf life; mkdir life',
     :                     'the directory is not made', NFAIL )
               CALL LIVES( TYPE( : L ), EXT( : LE ), ADDS, GIVEN( J ),
     :                     NFAIL )
            END DO
            CALL FAILED( TYPE( : L ), EXT( : LE ), ADDS, NFAIL )

*  A plot that cannot be written then is reported, but not twice and not
*  after another error. If plots are added, it has no effect on the
*  file.
            DO J = 1, 2
               CALL MERGED( TYPE( : L )//';agpdevices.dir/life/a.'//
     :                      EXT( : LE ), GIVEN( J ), NFAIL )
            END DO
            IF( ADDS ) THEN
               CALL SHELL( 'cd life && cmp a.'//EXT( : LE )//
     :                     ' copy && test "`echo *`" = "a.'//
     :                     EXT( : LE )//' copy"',
     :                     TYPE( : L )//' has an effect on the file '//
     :                     'if the plot cannot be written', NFAIL )
            END IF
         END IF
      END DO

      END


      SUBROUTINE LOOK( DEVICE, ADDS, SCOPE, GIVEN, NFAIL )

*  Open a device as GDSET does, with a call of AGI_OPEN and one of
*  AGI_ANNUL, which has the status GIVEN. If SCOPE is true, AGI_BEGIN
*  and AGI_END enclose this instead of the call of AGI_ANNUL. Check that
*  AGP says rightly whether the device adds plots, that it is closed at
*  the end, and that the status does not change.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      LOGICAL ADDS
      LOGICAL SCOPE
      INTEGER GIVEN
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS
      LOGICAL ACCUM

      STATUS = SAI__OK
      CALL ERR_MARK
      IF( SCOPE ) CALL AGI_BEGIN
      CALL AGI_OPEN( DEVICE, 'READ', ID, STATUS )
      CALL AGP_ACCUM( ACCUM, STATUS )
      IF( ACCUM .NEQV. ADDS ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' adds plots: ', ACCUM
         NFAIL = NFAIL + 1
      END IF
      IF( GIVEN .NE. SAI__OK ) THEN
         STATUS = GIVEN
         CALL ERR_REP( ' ', 'An earlier error', STATUS )
      END IF
      IF( SCOPE ) THEN
         CALL AGI_END( -1, STATUS )
      ELSE
         CALL AGI_ANNUL( ID, STATUS )
      END IF
      IF( STATUS .NE. GIVEN ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives status', STATUS
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      ELSE IF( STATUS .NE. SAI__OK ) THEN
         CALL ERR_ANNUL( STATUS )
      END IF
      CALL ERR_RLSE
      CALL CHKSTA( DEVICE, 'CLOSED', NFAIL )

      END


      SUBROUTINE CHKSTA( DEVICE, WANT, NFAIL )

*  Check that PGPLOT is in a given state, "OPEN" or "CLOSED", after AGI
*  has released the only picture of a device, and that AGP does not say
*  then that plots are added.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      CHARACTER WANT*(*)
      INTEGER NFAIL

      CHARACTER STATE*6
      INTEGER L
      INTEGER STATUS
      LOGICAL ACCUM

      STATUS = SAI__OK
      CALL PGQINF( 'STATE', STATE, L )
      CALL AGP_ACCUM( ACCUM, STATUS )
      IF( STATE( : L ) .NE. WANT .OR. ACCUM ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is ', STATE( : L ),
     :            ' after its picture, and adds plots: ', ACCUM
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE LIVES( TYPE, EXT, ADDS, GIVEN, NFAIL )

*  Draw on a device, open and close it again without a plot, and draw on
*  another file or another device. Check that the first file does not
*  change, and that the others have a plot. The status is GIVEN when the
*  device is closed without a plot.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER TYPE*(*)
      CHARACTER EXT*(*)
      LOGICAL ADDS
      INTEGER GIVEN
      INTEGER NFAIL

      CHARACTER*(*) DIR
      PARAMETER ( DIR = ';agpdevices.dir/life/' )

      CHARACTER OTHER*5
      INTEGER LO

      OTHER = 'png'
      LO = 3
      IF( EXT .EQ. 'png' ) THEN
         OTHER = 'svg_l'
         LO = 5
      END IF

      CALL AGILIN( TYPE//DIR//'a.'//EXT, 0.2, NFAIL )
      CALL SHELL( 'cp life/a.'//EXT//' life/copy',
     :            TYPE//' gives no plot', NFAIL )
      CALL LOOK( TYPE//DIR//'a.'//EXT, ADDS, .FALSE., GIVEN, NFAIL )
      CALL AGILIN( TYPE//DIR//'b.'//EXT, 0.4, NFAIL )
      CALL SHELL( 'cmp life/a.'//EXT//' life/copy',
     :            TYPE//' draws on the wrong file', NFAIL )
      CALL SHELL( 'test -s life/b.'//EXT//' && rm life/b.'//EXT,
     :            TYPE//' gives no plot in the second file', NFAIL )

      CALL SHELL( 'cp life/copy life/a.'//EXT, 'there is no file',
     :            NFAIL )
      CALL LOOK( TYPE//DIR//'a.'//EXT, ADDS, .TRUE., GIVEN, NFAIL )
      CALL AGILIN( OTHER( : LO )//DIR//'other', 0.6, NFAIL )
      CALL SHELL( 'cmp life/a.'//EXT//' life/copy',
     :            OTHER( : LO )//' draws on the file of '//TYPE, NFAIL )
      CALL SHELL( 'test -s life/other && rm life/other',
     :            OTHER( : LO )//' gives no plot after '//TYPE, NFAIL )

      END


      SUBROUTINE FAILED( TYPE, EXT, ADDS, NFAIL )

*  Check what follows a program that draws on a device, has an error, and
*  releases its picture without calling AGP_DEACT. LIVES has made the
*  file "a" and its copy.

      IMPLICIT NONE

      CHARACTER TYPE*(*)
      CHARACTER EXT*(*)
      LOGICAL ADDS
      INTEGER NFAIL

      CHARACTER*(*) DIR
      PARAMETER ( DIR = ';agpdevices.dir/life/' )

*  The next program in the process can draw, on the same device or on
*  another one.
      CALL BROKEN( TYPE//DIR//'a.'//EXT, .FALSE., NFAIL )
      CALL AGILIN( TYPE//DIR//'b.'//EXT, 0.4, NFAIL )
      CALL SHELL( 'test -s life/b.'//EXT//' && rm life/b.'//EXT,
     :            TYPE//' gives no plot after an error', NFAIL )
      CALL BROKEN( TYPE//DIR//'a.'//EXT, .FALSE., NFAIL )
      CALL AGILIN( 'png'//DIR//'other', 0.6, NFAIL )
      CALL SHELL( 'test -s life/other && rm life/other',
     :            'png gives no plot after an error with '//TYPE,
     :            NFAIL )

*  AGP_ACTIV still says that a device which is open is in use.
      CALL BROKEN( TYPE//DIR//'a.'//EXT, .FALSE., NFAIL )
      CALL TWICE( TYPE//DIR//'a.'//EXT, NFAIL )

*  The program can also call AGP_DEACT later.
      CALL SHELL( 'cp life/copy life/a.'//EXT, 'there is no file',
     :            NFAIL )
      CALL BROKEN( TYPE//DIR//'a.'//EXT, .TRUE., NFAIL )
      CALL BROKEN( TYPE//DIR//'b.'//EXT, .TRUE., NFAIL )

*  A PostScript file to which plots are added stays as it is, and there
*  is no temporary file.
      IF( ADDS .AND. EXT .EQ. 'ps' ) THEN
         CALL SHELL( 'cd life && cmp a.ps copy && '//
     :               'test "`echo *`" = "a.ps copy"',
     :               TYPE//' leaves a part of a plot', NFAIL )
      END IF
      CALL SHELL( 'cp life/copy life/a.'//EXT//' && rm -f life/b.*',
     :            'there is no file', NFAIL )

      END


      SUBROUTINE BROKEN( DEVICE, LATE, NFAIL )

*  Draw a line in the current AGI picture of a device, and release the
*  picture after an error. Check that the device is closed then. If LATE
*  is true, call AGP_DEACT after that, and check that it gives no error.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

      CHARACTER DEVICE*(*)
      LOGICAL LATE
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'UPDATE', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      IF( STATUS .EQ. SAI__OK ) THEN
         CALL PGMOVE( 0.1, 0.1 )
         CALL PGDRAW( 0.8, 0.8 )
         STATUS = AGI__NOCUP
         CALL ERR_REP( ' ', 'An earlier error', STATUS )
      END IF
      CALL AGI_ANNUL( ID, STATUS )
      IF( STATUS .NE. AGI__NOCUP ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives status', STATUS
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      CALL CHKSTA( DEVICE, 'CLOSED', NFAIL )
      IF( LATE ) CALL AGP_DEACT( STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives an error at the end:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE TWICE( DEVICE, NFAIL )

*  Check that AGP_ACTIV can be called once for a device, and gives an
*  error if it is called again while the device is open.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

      CHARACTER DEVICE*(*)
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'READ', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' cannot be used:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL AGP_ACTIV( STATUS )
      IF( STATUS .NE. AGI__GRPON ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not in use'
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( ID, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not closed:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE OWNDVS( NFAIL )

*  Check what AGI does with a device that the program opens itself, for
*  each order in which it can do so, a device of AGP that adds plots and
*  one that does not, each routine that releases a picture, and with and
*  without an error.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

      INTEGER NFAIL

      CHARACTER ORDER( 3 )*6
      CHARACTER ROUTE( 3 )*9
      INTEGER GIVEN( 2 )
      INTEGER I
      INTEGER J
      INTEGER K

      DATA ORDER / 'FIRST', 'PGBEG', 'PGOPEN' /
      DATA ROUTE / 'AGI_ANNUL', 'AGI_END', 'AGI_CANCL' /
      DATA GIVEN / SAI__OK, AGI__NOCUP /

      DO I = 1, 3
         DO J = 1, 3
            DO K = 1, 2
               CALL OWNDEV( ORDER( I ), 'aps_l', 'ps', ROUTE( J ),
     :                      GIVEN( K ), NFAIL )
               CALL OWNDEV( ORDER( I ), 'pdf_l', 'pdf', ROUTE( J ),
     :                      GIVEN( K ), NFAIL )
            END DO
         END DO
      END DO

      END


      SUBROUTINE OWNDEV( ORDER, TYPE, EXT, ROUTE, GIVEN, NFAIL )

*  Open a device without AGP, and draw on it before and after ROUTE, with
*  the status GIVEN, releases the only AGI picture. ORDER is one of
*     FIRST    the device is open before AGI is used, so AGP opens none
*     PGBEG    PGBEG opens it after AGP has opened one, and closes that
*     PGOPEN   PGOPEN opens it beside that of AGP
*  Check that the device stays open and selected and has the whole plot,
*  and that the file of AGP has what the program has drawn there.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'AGI_PAR'
      INCLUDE 'agi_pfree'

      CHARACTER ORDER*(*)
      CHARACTER TYPE*(*)
      CHARACTER EXT*(*)
      CHARACTER ROUTE*(*)
      INTEGER GIVEN
      INTEGER NFAIL

      INTEGER PGBEG
      INTEGER PGOPEN

      CHARACTER*(*) DIR
      PARAMETER ( DIR = 'agpdevices.dir/life/' )

      CHARACTER NAME*60
      INTEGER ID
      INTEGER ISTAT
      INTEGER L
      INTEGER NEWID
      INTEGER OWNID
      INTEGER STATUS

      NAME = TYPE//', '//ORDER//', '//ROUTE
      IF( GIVEN .NE. SAI__OK ) NAME = TYPE//', '//ORDER//', '//ROUTE//
     :                                ', error'
      L = LEN_TRIM( NAME )

*  Make an old file, and the plot that the program should get.
      CALL SHELL( 'rm -rf life; mkdir life',
     :            'the directory is not made', NFAIL )
      CALL AGILIN( TYPE//';'//DIR//'a.'//EXT, 0.2, NFAIL )
      CALL SHELL( 'cp life/a.'//EXT//' life/copy', 'there is no plot',
     :            NFAIL )
      ISTAT = PGBEG( 0, DIR//'want/PNG', 1, 1 )
      CALL LINE( 0.3 )
      CALL LINE( 0.7 )
      CALL PGEND

*  Open the devices.
      STATUS = SAI__OK
      CALL ERR_MARK
      IF( ORDER .EQ. 'FIRST' ) ISTAT = PGBEG( 0, DIR//'own/PNG', 1, 1 )
      IF( ROUTE .EQ. 'AGI_END' ) CALL AGI_BEGIN
      CALL AGI_OPEN( TYPE//';'//DIR//'a.'//EXT, 'UPDATE', ID, STATUS )
      IF( ORDER .NE. 'FIRST' ) THEN
         CALL AGP_ACTIV( STATUS )
         CALL AGP_NVIEW( .FALSE., STATUS )
         CALL LINE( 0.5 )
      END IF
      IF( ORDER .EQ. 'PGBEG' ) ISTAT = PGBEG( 0, DIR//'own/PNG', 1, 1 )
      IF( ORDER .EQ. 'PGOPEN' ) ISTAT = PGOPEN( DIR//'own/PNG' )
      IF( ISTAT .LE. 0 .OR. STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: the devices are not opened: ', NAME( : L )
         NFAIL = NFAIL + 1
      END IF

*  Draw on the own device before and after the picture is released.
*  AGI_CANCL releases the pictures of a parameter.
      CALL PGQID( OWNID )
      CALL LINE( 0.3 )
      IF( GIVEN .NE. SAI__OK ) THEN
         STATUS = GIVEN
         CALL ERR_REP( ' ', 'An earlier error', STATUS )
      END IF
      IF( ROUTE .EQ. 'AGI_ANNUL' ) THEN
         CALL AGI_ANNUL( ID, STATUS )
      ELSE IF( ROUTE .EQ. 'AGI_END' ) THEN
         CALL AGI_END( -1, STATUS )
      ELSE
         PTNAME( ID ) = 'DEVICE'
         CALL AGI_CANCL( 'DEVICE', STATUS )
      END IF
      IF( STATUS .NE. GIVEN ) THEN
         PRINT *, 'FAIL: status', STATUS, ' for ', NAME( : L )
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      CALL CHKSTA( NAME( : L ), 'OPEN', NFAIL )
      CALL PGQID( NEWID )
      IF( NEWID .NE. OWNID ) THEN
         PRINT *, 'FAIL: another device is selected: ', NAME( : L )
         NFAIL = NFAIL + 1
      END IF
      CALL LINE( 0.7 )
      CALL PGEND
      CALL SHELL( 'cmp life/own life/want',
     :            'the own plot is not complete: '//NAME( : L ), NFAIL )

*  AGP_DEACT gives no error at the end.
      IF( ORDER .NE. 'FIRST' ) CALL AGP_DEACT( STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: error at the end: ', NAME( : L )
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

*  Look at the file of AGP. AGI_END and AGI_CANCL add the plot to a
*  PostScript file after an error as well.
      IF( ORDER .EQ. 'FIRST' .OR. ( EXT .EQ. 'ps' .AND.
     :    ROUTE .EQ. 'AGI_ANNUL' .AND. GIVEN .NE. SAI__OK ) ) THEN
         CALL SHELL( 'cmp life/a.'//EXT//' life/copy',
     :               'the old file has changed: '//NAME( : L ), NFAIL )
      ELSE
         CALL SHELL( 'test -s life/a.'//EXT//' && '//
     :               '! cmp -s life/a.'//EXT//' life/copy',
     :               'the plot of AGP is missing: '//NAME( : L ),
     :               NFAIL )
      END IF
      CALL SHELL( 'cd life && test "`echo *`" = "a.'//EXT//
     :            ' copy own want"',
     :            'there is another file: '//NAME( : L ), NFAIL )

      END


      SUBROUTINE OWNCLS( TYPE, EXT, NFAIL )

*  Close the device of AGP without AGP, with and without room for the
*  plot, and after a plot that the program could not write without AGP.
*  Check that only a plot of AGP that could not be written is reported,
*  once, by AGP_DEACT or if that is not called by AGI_ANNUL.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER TYPE*(*)
      CHARACTER EXT*(*)
      INTEGER NFAIL

      INTEGER PGBEG

      CHARACTER*(*) DIR
      PARAMETER ( DIR = 'agpdevices.dir/life/' )

      CHARACTER NAME*60
      INTEGER I
      INTEGER ID
      INTEGER ISTAT
      INTEGER J
      INTEGER L
      INTEGER STATUS
      LOGICAL LOST

*  The odd numbers have no room for the plot, and AGP_DEACT is called
*  for the first four.
      CALL SHELL( 'rm -rf life; mkdir life',
     :            'the directory is not made', NFAIL )
      CALL AGILIN( TYPE//';'//DIR//'a.'//EXT, 0.2, NFAIL )
      CALL SHELL( 'cp life/a.'//EXT//' life/copy', 'there is no plot',
     :            NFAIL )
      DO I = 1, 8
         LOST = MOD( I, 2 ) .EQ. 1
         WRITE( NAME, '(2A,I2)' ) TYPE, ', closed by the program', I
         L = LEN_TRIM( NAME )
         IF( .NOT. LOST ) THEN
            ISTAT = PGBEG( 0, 'agpdevices.dir/own/PS', 1, 1 )
            CALL MANY( 0.377 )
            CALL LIMFIL( 1000 )
            CALL PGEND
            CALL LIMFIL( 0 )
            CALL SHELL( 'rm -f own', 'there is a file', NFAIL )
         END IF

         STATUS = SAI__OK
         CALL ERR_MARK
         CALL AGI_OPEN( TYPE//';'//DIR//'a.'//EXT, 'UPDATE', ID,
     :                  STATUS )
         CALL AGP_ACTIV( STATUS )
         CALL AGP_NVIEW( .FALSE., STATUS )
         CALL MANY( 0.377 + 0.01*REAL( I ) )
         IF( LOST ) CALL LIMFIL( 1000 )
         CALL PGCLOS
         CALL LIMFIL( 0 )

         DO J = 1, 2
            IF( J .EQ. 1 .AND. I .LE. 4 ) CALL AGP_DEACT( STATUS )
            IF( J .EQ. 2 ) CALL AGI_ANNUL( ID, STATUS )
            IF( LOST .AND. ( J .EQ. 2 .NEQV. I .LE. 4 ) ) THEN
               CALL CHKERR( NAME( : L ),
     :                      'The plot could not be written: ',
     :                      DIR, STATUS, NFAIL )
            ELSE IF( STATUS .NE. SAI__OK ) THEN
               PRINT *, 'FAIL: ''', NAME( : L ), ''' gives an error:'
               CALL ERR_FLUSH( STATUS )
               NFAIL = NFAIL + 1
            END IF
         END DO
         CALL ERR_RLSE

*  The old file of a device that adds plots stays, and the next plot is
*  added to it.
         IF( LOST .AND. TYPE( 1 : 1 ) .EQ. 'a' ) THEN
            CALL SHELL( 'cd life && cmp a.'//EXT//' copy && '//
     :                  'test "`echo *`" = "a.'//EXT//' copy"',
     :                  NAME( : L )//' and leaves a part of the plot',
     :                  NFAIL )
         ELSE IF( .NOT. LOST ) THEN
            CALL SHELL( 'cd life && test -s a.'//EXT//' && '//
     :                  '! cmp -s a.'//EXT//' copy && '//
     :                  'cp a.'//EXT//' copy',
     :                  NAME( : L )//' and gives no plot', NFAIL )
         END IF
      END DO

      END


      SUBROUTINE MANY( STEP )

*  Draw lines that take more than 1000 bytes in any file, and are others
*  for each STEP.

      IMPLICIT NONE

      REAL STEP

      INTEGER I

      CALL PGMOVE( 0.0, 0.0 )
      DO I = 1, 1000
         CALL PGDRAW( MOD( I*STEP, 1.0 ), MOD( I*0.619, 1.0 ) )
      END DO

      END


      SUBROUTINE NOFILE( DEVICE, NFAIL )

*  Check that a device that should be cleared cannot be opened, and
*  release its picture.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

      CHARACTER DEVICE*(*)
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_BEGIN
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      IF( STATUS .NE. AGI__WKNOP ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives status', STATUS
         NFAIL = NFAIL + 1
      END IF
      CALL AGI_END( -1, STATUS )
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      CALL ERR_RLSE

      END


      SUBROUTINE VIEWS( DEVICE, NFAIL )

*  Clear a device, and draw in its picture, which is selected again
*  between two lines.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      IF( STATUS .EQ. SAI__OK ) CALL LINE( 0.3 )
      CALL AGP_NVIEW( .FALSE., STATUS )
      IF( STATUS .EQ. SAI__OK ) CALL LINE( 0.7 )
      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( ID, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' cannot be used:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE LINE( X )

*  Draw a vertical line at the position X, from 0 to 1, on the whole page
*  of the selected device.

      IMPLICIT NONE

      REAL X

      CALL PGSVP( 0.0, 1.0, 0.0, 1.0 )
      CALL PGSWIN( 0.0, 1.0, 0.0, 1.0 )
      CALL PGMOVE( X, 0.0 )
      CALL PGDRAW( X, 1.0 )

      END


      SUBROUTINE MERGED( DEVICE, GIVEN, NFAIL )

*  Draw a plot of more than 1000 bytes on a device, and call AGP1_CLOSE,
*  as AGI_ANNUL does, with the status GIVEN and files limited to that
*  size. Check that it reports a plot that could not be written, if
*  there was no error before, and that AGP_DEACT does not report it
*  again.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'ERR_PAR'

      CHARACTER DEVICE*(*)
      INTEGER GIVEN
      INTEGER NFAIL

      CHARACTER OPSTR*(ERR__SZMSG)
      CHARACTER PARAM*(ERR__SZPAR)
      INTEGER I
      INTEGER L
      INTEGER N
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
      CALL LIMFIL( 1000 )
      CALL AGP1_CLOSE( STATUS )
      CALL LIMFIL( 0 )
      IF( GIVEN .EQ. SAI__OK ) THEN
         CALL CHKERR( DEVICE, 'The plot could not be written: ',
     :                'agpdevices.dir/life', STATUS, NFAIL )
      ELSE
         IF( STATUS .NE. GIVEN ) THEN
            PRINT *, 'FAIL: ''', DEVICE, ''' changes the status to',
     :               STATUS
            NFAIL = NFAIL + 1
         END IF
         N = 0
         DO WHILE( STATUS .NE. SAI__OK )
            CALL ERR_LOAD( PARAM, L, OPSTR, L, STATUS )
            IF( STATUS .NE. SAI__OK ) N = N + 1
         END DO
         IF( N .NE. 1 ) THEN
            PRINT *, 'FAIL: ''', DEVICE, ''' adds to an earlier error'
            NFAIL = NFAIL + 1
         END IF
      END IF

      STATUS = SAI__OK
      CALL AGP_DEACT( STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives an error twice:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE MIXED( DEVICE, NFAIL )

*  Open a device, and then another without closing the first. Check that
*  AGP_NVIEW gives an error for a picture of the second.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'

      CHARACTER DEVICE*(*)
      INTEGER NFAIL

      INTEGER ID1
      INTEGER ID2
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'READ', ID1, STATUS )
      CALL AGI_OPEN( 'png;agpdevices.dir/life/c.png', 'WRITE', ID2,
     :               STATUS )
      CALL AGP_ACTIV( STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' and png are not opened:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL PGSWIN( 0.0, 7.0, 0.0, 7.0 )
      CALL AGP_NVIEW( .FALSE., STATUS )
      IF( STATUS .NE. AGI__DIFDV ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' passes for png'
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      CALL CHKWIN( DEVICE, 7.0, NFAIL )

      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( ID2, STATUS )
      CALL AGI_ANNUL( ID1, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' and png are not closed:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE CHKWIN( DEVICE, SIZE, NFAIL )

*  Check that the window of the open device still goes from 0 to SIZE in
*  both directions.

      IMPLICIT NONE

      CHARACTER DEVICE*(*)
      REAL SIZE
      INTEGER NFAIL

      REAL X1
      REAL X2
      REAL Y1
      REAL Y2

      CALL PGQWIN( X1, X2, Y1, Y2 )
      IF( X1 .NE. 0.0 .OR. X2 .NE. SIZE .OR.
     :    Y1 .NE. 0.0 .OR. Y2 .NE. SIZE ) THEN
         PRINT *, 'FAIL: the window of ''', DEVICE, ''' has changed'
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE WINDWS( NFAIL )

*  Check the devices that are windows. SDL's dummy driver shows them on no
*  screen, and no display is named. The window program is one for this
*  test only, as it is found through a directory of its own, whose path
*  has to be short. That is its home directory too, as it takes the size
*  of a new window from the X defaults file there.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      INTEGER NFAIL

      INTEGER CHR_LEN

      CHARACTER DIR*80
      INTEGER IOS
      INTEGER STATUS

      STATUS = SAI__OK
      DIR = ' '
      CALL SHELL( 'mktemp -d > windows.txt',
     :            'there is no directory for windows', NFAIL )
      OPEN( UNIT = 10, FILE = 'agpdevices.dir/windows.txt' )
      READ( 10, '(A)', IOSTAT = IOS ) DIR
      CLOSE( 10 )

*  Without it the window program would be that of the user. With a socket
*  it would be the one of the machine that the user has logged in from.
      IF( IOS .NE. 0 .OR. DIR .EQ. ' ' ) RETURN
      CALL PSX_PUTENV( 'DISPLAY', ' ', STATUS )
      CALL PSX_PUTENV( 'WAYLAND_DISPLAY', ' ', STATUS )
      CALL PSX_PUTENV( 'GIZA_WINDOW_SOCKET', ' ', STATUS )
      CALL PSX_PUTENV( 'SDL_VIDEO_DRIVER', 'dummy', STATUS )
      CALL PSX_PUTENV( 'GIZA_WINDOW_DIR', DIR( : CHR_LEN( DIR ) ),
     :                 STATUS )
      CALL PSX_PUTENV( 'HOME', DIR( : CHR_LEN( DIR ) ), STATUS )

*  A window that cannot be opened. The message for another device does
*  not say what to use.
      CALL PSX_PUTENV( 'GIZA_WINDOW_PROGRAM', '/none', STATUS )
      CALL NOWIND( 'xwindows', .TRUE., NFAIL )
      CALL NOWIND( 'x4windows', .TRUE., NFAIL )
      CALL NOWIND( '/xserve', .TRUE., NFAIL )
      CALL NOWIND( 'png;agpdevices.dir/none/a.png', .FALSE., NFAIL )
      CALL PSX_PUTENV( 'GIZA_WINDOW_PROGRAM', ' ', STATUS )

*  Each of them is a window of its own, with the size that GWM or
*  PGPLOT's window server gives it.
      CALL OKWIND( 'xwindows', 'AGI_3800_1', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'x2windows', 'AGI_3801_2', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'x3windows', 'AGI_3802_3', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'x4windows', 'AGI_3803_4', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'x5windows', 'AGI_GWM_5', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'xserve', 'AGI_XSERVE', 867.0, 669.0, NFAIL )
      CALL OKWIND( 'map7/GWM', 'AGI_W_MAP7', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'Map7/GWM', 'AGI_W4EWDI0SRQ2', 780.0, 512.0, NFAIL )
      CALL OKWIND( 'xwindows2/xserve', 'AGI_3801_2', 780.0, 512.0,
     :             NFAIL )
      CALL SHELL( 'giza-window list > list.txt && '//
     :            'test "`echo \`LC_ALL=C sort list.txt\``" = "Map7 '//
     :            'map7 xserve xwindows xwindows2 xwindows3 '//
     :            'xwindows4 xwindows5"',
     :            'the windows are others', NFAIL )

*  The size in pixels of a file, and of a window that has the size with
*  which it was made, is that of the page.
      CALL OKPIX( 'png;agpdevices.dir/pixels.png', 850.0, 680.0, NFAIL )
      CALL OKPIX( 'x4windows', 780.0, 512.0, NFAIL )

*  A new page of another size can have a base picture of that size. The
*  other windows keep theirs.
      CALL NEWBAS( 'x2windows', 'AGI_3801_2', NFAIL )
      CALL OKWIND( 'x3windows', 'AGI_3802_3', 780.0, 512.0, NFAIL )

*  A window that cannot be opened leaves the current picture as it was.
*  There is no window program that could open it once this one has ended.
      CALL SHELL( 'giza-window stop',
     :            'the window program does not stop', NFAIL )
      CALL PSX_PUTENV( 'GIZA_WINDOW_PROGRAM', '/none', STATUS )
      CALL NOPICT( 'xwindows', 'AGI_3800_1', NFAIL )
      CALL PSX_PUTENV( 'GIZA_WINDOW_PROGRAM', ' ', STATUS )
      CALL OKWIND( 'xwindows', 'AGI_3800_1', 780.0, 512.0, NFAIL )

      CALL SHELL( 'giza-window stop && rm -r "$GIZA_WINDOW_DIR"',
     :            'the window program does not stop', NFAIL )
      IF( STATUS .NE. SAI__OK ) THEN
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE OKWIND( DEVICE, AGIDEV, WIDTH, HEIGHT, NFAIL )

*  Draw in a window, and check the AGI name of the device that is open
*  then, and the size in pixels of its base picture.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'AGI_PAR'

      CHARACTER DEVICE*(*)
      CHARACTER AGIDEV*(*)
      REAL WIDTH
      REAL HEIGHT
      INTEGER NFAIL

      CHARACTER AGINAM*(DAT__SZNAM)
      CHARACTER COMENT*(AGI__CMAX)
      CHARACTER PICNAM*(AGI__SZNAM)
      INTEGER ID
      INTEGER MEMID
      INTEGER STATUS
      LOGICAL FOUND
      REAL NDC( 4 )
      REAL SIZE( 4 )
      REAL WORLD( 4 )

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      IF( STATUS .EQ. SAI__OK ) CALL LINE( 0.5 )
      CALL AGP_CURAG( AGINAM, STATUS )
      IF( STATUS .EQ. SAI__OK ) THEN
         CALL AGI_1RPIC( AGIDEV, 1, PICNAM, COMENT, SIZE, NDC, WORLD,
     :                   MEMID, FOUND, STATUS )
      END IF
      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( ID, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' cannot be used:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      ELSE IF( AGINAM .NE. AGIDEV ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is ''', AGINAM, ''', not ''',
     :            AGIDEV, ''''
         NFAIL = NFAIL + 1
      ELSE IF( .NOT. FOUND .OR. PICNAM .NE. 'BASE' ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' has no base picture'
         NFAIL = NFAIL + 1
      ELSE IF( SIZE( 1 ) .NE. 0.0 .OR. SIZE( 2 ) .NE. WIDTH .OR.
     :         SIZE( 3 ) .NE. 0.0 .OR. SIZE( 4 ) .NE. HEIGHT ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' has the size ', SIZE
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE OKPIX( DEVICE, WIDTH, HEIGHT, NFAIL )

*  Check the size in pixels of the whole page of a device, and that of a
*  viewport whose bounds are not whole numbers of them.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      REAL WIDTH
      REAL HEIGHT
      INTEGER NFAIL

      INTEGER ID
      INTEGER STATUS
      REAL X1, X2, Y1, Y2
      REAL XP, YP
      REAL XV, YV

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      CALL PGSVP( 0.123, 0.789, 0.234, 0.654 )
      CALL PGQVP( 3, X1, X2, Y1, Y2 )
      CALL AGP_NPIX( .TRUE., XP, YP, STATUS )
      CALL AGP_NPIX( .FALSE., XV, YV, STATUS )
      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( ID, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' has no size in pixels:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      ELSE IF( XP .NE. WIDTH .OR. YP .NE. HEIGHT .OR.
     :         XV .NE. X2 - X1 .OR. YV .NE. Y2 - Y1 ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' has ', XP, ' by ', YP,
     :            ' pixels, and the viewport ', XV, ' by ', YV
         NFAIL = NFAIL + 1
      END IF

*  Nothing is asked after an error.
      STATUS = SAI__ERROR
      CALL AGP_NPIX( .TRUE., XP, YP, STATUS )
      IF( STATUS .NE. SAI__ERROR .OR. XP .NE. 0.0 .OR.
     :    YP .NE. 0.0 ) THEN
         PRINT *, 'FAIL: there is a size in pixels after an error'
         NFAIL = NFAIL + 1
      END IF
      STATUS = SAI__OK
      CALL ERR_RLSE

      END


      SUBROUTINE NEWBAS( DEVICE, AGIDEV, NFAIL )

*  Give a device a page of another size, and check that AGI_NBASE leaves
*  only a base picture of that size, which the next program finds. It does
*  nothing if another picture is the current one, and AGI_PDEL keeps the
*  size.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'AGI_PAR'
      INCLUDE 'AGI_ERR'
      INCLUDE 'agi_pfree'

      CHARACTER DEVICE*(*)
      CHARACTER AGIDEV*(*)
      INTEGER NFAIL

      INTEGER ID
      INTEGER ID2
      INTEGER ID3
      INTEGER IDB
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK

*  There is no picture to be replaced.
      CALL AGI_NBASE( STATUS )
      IF( STATUS .NE. AGI__NOCUP ) THEN
         PRINT *, 'FAIL: there is a base picture without a device'
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )

*  Two pictures, the second of which is in the first and has a label.
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL AGP_NVIEW( .FALSE., STATUS )
      CALL PGSVP( 0.0, 0.5, 0.0, 0.5 )
      CALL AGP_SVIEW( 'FRAME', 'Test', ID2, STATUS )
      CALL PGSVP( 0.1, 0.4, 0.1, 0.4 )
      CALL AGP_SVIEW( 'DATA', 'Test', ID3, STATUS )
      CALL AGI_SLAB( ID3, 'LABEL', STATUS )
      CALL CHKPIC( AGIDEV, 3, 780.0, 512.0, STATUS, NFAIL )

*  The current picture is not the base picture.
      CALL AGI_NBASE( STATUS )
      CALL CHKPIC( AGIDEV, 3, 780.0, 512.0, STATUS, NFAIL )

*  The device adds to its page until this has been cleared.
      CALL PGASK( .FALSE. )
      CALL PGPAGE
      CALL PGPAGE
      CALL PGPAP( 10.0, 0.5 )
      CALL PGPAGE
      CALL AGI_IBASE( IDB, STATUS )
      CALL AGI_SELP( IDB, STATUS )
      CALL AGI_NBASE( STATUS )
      CALL CHKPIC( AGIDEV, 1, 850.0, 425.0, STATUS, NFAIL )

*  Only the identifier of the current picture is left.
      CALL AGI_ICURP( ID, STATUS )
      IF( ID .NE. IDB ) THEN
         PRINT *, 'FAIL: the current picture is ', ID, ' and not ', IDB
         NFAIL = NFAIL + 1
      END IF
      IF( CNUMID .NE. 1 ) THEN
         PRINT *, 'FAIL: there are ', CNUMID, ' picture identifiers'
         NFAIL = NFAIL + 1
      END IF

*  Pictures can be drawn in it, with the coordinates of the new page.
      CALL AGP_NVIEW( .FALSE., STATUS )
      CALL PGSVP( 0.0, 0.5, 0.0, 1.0 )
      CALL AGP_SVIEW( 'FRAME', 'Test', ID2, STATUS )
      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( ID2, STATUS )
      CALL AGI_ANNUL( IDB, STATUS )
      CALL CHKPIC( AGIDEV, 2, 850.0, 425.0, STATUS, NFAIL )

*  The next program finds a device that has not changed its size.
      CALL AGI_OPEN( DEVICE, 'READ', ID, STATUS )
      CALL AGP_ACTIV( STATUS )
      CALL CHKPIC( AGIDEV, 2, 850.0, 425.0, STATUS, NFAIL )

*  All pictures are deleted on a page that has its size already.
      CALL AGI_IBASE( IDB, STATUS )
      CALL AGI_SELP( IDB, STATUS )
      CALL AGI_NBASE( STATUS )
      CALL CHKPIC( AGIDEV, 1, 850.0, 425.0, STATUS, NFAIL )
      CALL AGI_PDEL( STATUS )
      CALL CHKPIC( AGIDEV, 1, 850.0, 425.0, STATUS, NFAIL )
      CALL AGP_DEACT( STATUS )
      CALL AGI_ANNUL( IDB, STATUS )

*  Nothing is deleted after an error.
      STATUS = SAI__ERROR
      CALL AGI_NBASE( STATUS )
      IF( STATUS .NE. SAI__ERROR ) NFAIL = NFAIL + 1
      STATUS = SAI__OK
      CALL ERR_RLSE

      END


      SUBROUTINE CHKPIC( AGIDEV, N, WIDTH, HEIGHT, STATUS, NFAIL )

*  Check the number of the pictures of a device in the database, and the
*  size of its base picture in pixels and in the coordinates of AGI.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'DAT_PAR'
      INCLUDE 'AGI_PAR'

      CHARACTER AGIDEV*(*)
      INTEGER N
      REAL WIDTH
      REAL HEIGHT
      INTEGER STATUS
      INTEGER NFAIL

      CHARACTER COMENT*(AGI__CMAX)
      CHARACTER PICNAM*(AGI__SZNAM)
      INTEGER I
      INTEGER MEMID
      LOGICAL FOUND
      REAL NDC( 4 )
      REAL SIZE( 4 )
      REAL WORLD( 4 )

      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: the pictures of ', AGIDEV, ' are not found:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
         RETURN
      END IF

      FOUND = .TRUE.
      I = 0
      DO WHILE( FOUND .AND. STATUS .EQ. SAI__OK )
         I = I + 1
         CALL AGI_1RPIC( AGIDEV, I, PICNAM, COMENT, SIZE, NDC, WORLD,
     :                   MEMID, FOUND, STATUS )
      END DO
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )
      IF( I .NE. N + 1 ) THEN
         PRINT *, 'FAIL: ', AGIDEV, ' has ', I - 1, ' pictures, not ', N
         NFAIL = NFAIL + 1
      END IF

      CALL AGI_1RPIC( AGIDEV, 1, PICNAM, COMENT, SIZE, NDC, WORLD,
     :                MEMID, FOUND, STATUS )
      IF( .NOT. FOUND .OR. PICNAM .NE. 'BASE' .OR.
     :    SIZE( 2 ) .NE. WIDTH .OR. SIZE( 4 ) .NE. HEIGHT .OR.
     :    NDC( 2 ) .NE. 1.0 .OR.
     :    ABS( NDC( 4 ) - HEIGHT/WIDTH ) .GT. 1.0E-5 .OR.
     :    ABS( WORLD( 2 ) - WIDTH/HEIGHT ) .GT. 1.0E-5 .OR.
     :    WORLD( 4 ) .NE. 1.0 ) THEN
         PRINT *, 'FAIL: the base picture of ', AGIDEV, ' is ', PICNAM,
     :            SIZE, NDC, WORLD
         NFAIL = NFAIL + 1
      END IF

      END


      SUBROUTINE NOPICT( DEVICE, AGIDEV, NFAIL )

*  Check that a device that cannot be opened has no current picture, and
*  end the scope of its identifier as an application does.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'

      CHARACTER DEVICE*(*)
      CHARACTER AGIDEV*(*)
      INTEGER NFAIL

      INTEGER ID
      INTEGER PICNUM
      INTEGER STATUS

      STATUS = SAI__OK
      CALL ERR_MARK
      PICNUM = 77
      CALL AGI_1FETCU( DEVICE, AGIDEV, PICNUM, STATUS )
      IF( STATUS .EQ. SAI__OK .OR. PICNUM .NE. 0 ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' has the picture', PICNUM
         NFAIL = NFAIL + 1
      END IF
      IF( STATUS .NE. SAI__OK ) CALL ERR_ANNUL( STATUS )

      CALL AGI_BEGIN
      CALL AGI_OPEN( DEVICE, 'WRITE', ID, STATUS )
      CALL AGI_BEGIN
      IF( STATUS .EQ. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is opened'
         NFAIL = NFAIL + 1
      ELSE
         CALL ERR_ANNUL( STATUS )
      END IF
      CALL AGI_END( -1, STATUS )
      CALL AGI_END( -1, STATUS )
      IF( STATUS .NE. SAI__OK ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' is not released:'
         CALL ERR_FLUSH( STATUS )
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE NOWIND( DEVICE, WINDOW, NFAIL )

*  Check that a device cannot be opened. If it is a window, a second
*  message names devices that need none, and otherwise there is none.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'AGI_ERR'
      INCLUDE 'ERR_PAR'

      CHARACTER DEVICE*(*)
      LOGICAL WINDOW
      INTEGER NFAIL

      CHARACTER OPSTR*(ERR__SZMSG)
      CHARACTER PARAM*(ERR__SZPAR)
      INTEGER L
      INTEGER N
      INTEGER STATUS
      INTEGER WANT
      LOGICAL RIGHT

      WANT = 1
      IF( WINDOW ) WANT = 2

      STATUS = SAI__OK
      CALL ERR_MARK
      CALL AGP1_PGBEG( ' ', DEVICE, STATUS )
      RIGHT = STATUS .EQ. AGI__WKNOP
      N = 0
      DO WHILE( STATUS .NE. SAI__OK )
         CALL ERR_LOAD( PARAM, L, OPSTR, L, STATUS )
         IF( STATUS .NE. SAI__OK ) THEN
            N = N + 1
            IF( N .EQ. 1 ) THEN
               IF( OPSTR .NE. 'Problems opening workstation' )
     :            RIGHT = .FALSE.
            ELSE
               IF( INDEX( OPSTR, 'window' ) .EQ. 0 .OR.
     :             INDEX( OPSTR, '''png''' ) .EQ. 0 .OR.
     :             INDEX( OPSTR, '''pdf_l''' ) .EQ. 0 ) RIGHT = .FALSE.
            END IF
         END IF
      END DO
      IF( N .NE. WANT .OR. .NOT. RIGHT ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' gives other messages: ', N
         NFAIL = NFAIL + 1
      END IF
      CALL ERR_RLSE

      END


      SUBROUTINE CLOSED( DEVICE, LIMIT, GIVEN, NFAIL )

*  Draw a plot of more than 1000 bytes, and call AGP_DEACT with the status
*  GIVEN and files limited to LIMIT bytes, or not limited if that is zero.
*  Check that it reports a plot that could not be written, if there was no
*  error before, and that no device adds plots after it.

      IMPLICIT NONE
      INCLUDE 'SAE_PAR'
      INCLUDE 'agi_eps'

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
      IF( ADDPLT ) THEN
         PRINT *, 'FAIL: ''', DEVICE, ''' adds plots but is closed'
         NFAIL = NFAIL + 1
      END IF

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


*  AGI_CANCL is in the libraries for ADAM tasks, and this is not one.
      INCLUDE 'agi_cancl.f'


      SUBROUTINE PAR_CANCL( PARAM, STATUS )

*  Stands for the routine that cancels an ADAM parameter.

      IMPLICIT NONE

      CHARACTER PARAM*(*)
      INTEGER STATUS

      END
