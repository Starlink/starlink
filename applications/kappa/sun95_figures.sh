#!/bin/sh
#+
#  Name:
#     sun95_figures

#  Purpose:
#     Draws the plots that are figures of the KAPPA manual, SUN/95.

#  Language:
#     Bourne shell

#  Type of Module:
#     Bourne shell script

#  Description:
#     This procedure writes a PDF file for each figure of SUN/95 that shows
#     a plot. It follows the commands of the text, in the same order and
#     with the same data, and has the options that give each plot the look
#     of its figure. LISTSHOW and PICDEF MODE=XY take the place of
#     CURSOR and PICDEF MODE=CURSOR, which need a mouse, at the positions
#     that the text prints. The ends of the lines that join the two images
#     are computed from the corners that they meet, as the text prints none
#     for the window and rounded ones for the PostScript file. Nothing is
#     drawn on the screen.
#
#     These are the sections and the files:
#
#     "The Graphics Database in Action"
#        sun95_gd1.pdf    The IRAS image of M31
#        sun95_gd2.pdf    The optical image of M31 at the left
#        sun95_gd3.pdf    A box around a part of it
#        sun95_gd4.pdf    That part, enlarged at the upper right
#        sun95_gd5.pdf    IRAS contours on the enlarged part
#        sun95_gd6.pdf    A profile through the optical image
#        sun95_gd7.pdf    A profile through both images
#        sun95_gd8.pdf    Lines between the box and the enlarged part
#     "Working With PostScript Files", "An Example"
#        sun95_gd9.pdf    The same plot from a PostScript device
#     "Masking, Bad Values, and Quality", "Doing it the ARD Way"
#        sun95_ardwork.pdf    Regions, and the image that they mask
#
#     The first eight show a window as this command makes it:
#
#        xmake xwindows -height 500 -width 850 -fg black -bg grey50
#
#     They are drawn on an accumulating PDF device, whose page has the shape
#     of the window. Nothing is drawn there for the background, and so a
#     page in its color is put behind the plot.

#  Usage:
#     sun95_figures.sh directory

#  Arguments:
#     directory
#        The directory for the files. Files with the same names are
#        replaced.

#  Prior Requirements:
#     -  The environment variable KAPPA_DIR has to give the directory of
#     KAPPA, as it does after the Starlink login.
#     -  pdflatex, with the packages graphicx and color, and Ghostscript.

#  Notes:
#     -  Text stays text, and images keep the pixels of the data.
#     -  The fonts are those that the machine has for Helvetica and Times,
#     and the characters that a figure uses are copied into its file. So
#     the figures look a little different if another machine draws them.
#     -  For the last figure the text gives only ARDMASK, and DISPLAY with
#     BADCOL. This procedure chooses the scaling between the percentiles 5
#     and 90, and ARDPLOT for the outlines.
#     -  The manual is built from the files in its own directory. Look at
#     new ones before they take the place of those.

#  Exit Status:
#     Zero if all files are written, and 1 otherwise.

#  Copyright:
#     Copyright (C) 2026 Science & Technology Facilities Council.
#     All Rights Reserved.

#  Licence:
#     This program is free software; you can redistribute it and/or
#     modify it under the terms of the GNU General Public License as
#     published by the Free Software Foundation; either Version 2 of
#     the License, or (at your option) any later version.
#
#     This program is distributed in the hope that it will be
#     useful, but WITHOUT ANY WARRANTY; without even the implied
#     warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
#     PURPOSE. See the GNU General Public License for more details.
#
#     You should have received a copy of the GNU General Public License
#     along with this program; if not, write to the Free Software
#     Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
#     02110-1301, USA.

#  Authors:
#     TIMJ: Tim Jenness
#     {enter_new_authors_here}

#  History:
#     31-DEC-2026 (TIMJ):
#        Original version.
#     {enter_further_changes_here}

#-

#  The gray of the window: the color "grey50" of X11 has the level 127 of 255.
grey=0.498039

fail() {
   echo "sun95_figures: $1" >&2
   exit 1
}

#  Run a command, and show what it prints only if it fails.
run() {
   "$@" >"$work/log" 2>&1 </dev/null || {
      cat "$work/log" >&2
      fail "This command failed: $*"
   }
}

#  Run a KAPPA application.
kappa() {
   application=$1
   shift
   run "$KAPPA_DIR/$application" "$@"
}

#  Start the plots of a section in a directory of its own, with the state
#  that Starlink keeps for a user.
begin_section() {
   mkdir "$work/$1" "$work/$1/adam" || fail "Cannot make a directory in $work"
   cd "$work/$1" || fail "Cannot use $work/$1"
   ADAM_USER=$PWD/adam
   AGI_USER=$PWD/adam
   HDS_SCRATCH=$PWD
   export ADAM_USER AGI_USER HDS_SCRATCH
}

#  Set the width and height of the page, in thousandths of an inch. Lines
#  are 1/200 inch wide in a print file, whatever the size of the page, and a
#  pixel wide in a window. So 5 of these units stand for a pixel.
set_page() {
   PGPLOT_PS_WIDTH=$1
   PGPLOT_PS_HEIGHT=$2
   export PGPLOT_PS_WIDTH PGPLOT_PS_HEIGHT
}

#  Write a positions list from positions in a Frame of the NDF m31, or in
#  another Frame: make_list name parameters position...
make_list() {
   list=$1
   frame=$2
   shift 2
   printf '%s\n' "$@" >"$list.txt"
   # The parameters of a Frame are several words.
   kappa listmake $frame outcat="$list" mode=file file="$list.txt"
}

#  Set x1, x2, y1 and y2 to the BASEPIC coordinates of the two positions
#  in a list, which are those of the last data in the current picture.
find_corners() {
   kappa listshow "$1" plot=blank frame=basepic
   kappa parget posns listshow
   read -r x1 x2 y1 y2 <"$work/log"
   test -n "$y2" || fail "LISTSHOW gives no positions for $1"
}

#  Stop if a PDF file does not have the title of the contours, with its
#  Greek letter, as text. Ghostscript lists the characters in the order in
#  which they are drawn, each in a line. The letter has two codes in Unicode.
check_title() {
   run gs -q -dSAFER -dBATCH -dNOPAUSE -sDEVICE=txtwrite -dTextFormat=0 \
      -sOutputFile=title.txt "$1"
   sed -n 's,.* c="\(.*\)"/>$,\1,p' title.txt | tr -d ' \n' |
      grep -E 'IRAS12&#x(3bc|b5);mcontours' >/dev/null ||
      fail "The text of Figure 9 does not have the title of the contours, with \
its Greek letter. The font that this machine has for Times may be the reason"
}

#  Write a figure from a PDF file:
#  write_figure plot name [grey [options [check]]].
#  With a gray level there is a page of that color behind the plot. Options
#  are those of \includegraphics. What is drawn stays as it is. A check is a
#  function that gets the finished file and stops if it is wrong.
write_figure() {
   background=
   test -z "$3" ||
      background="\\rlap{\\textcolor[gray]{$3}{\\rule{\\wd0}{\\ht0}}}"
   cat >figure.tex <<END
\\pdfminorversion=7
\\pdfinfoomitdate=1
\\pdfsuppressptexinfo=-1
\\pdftrailerid{}
\\documentclass{minimal}
\\usepackage{graphicx,color}
\\begin{document}
\\setbox0=\\hbox{\\includegraphics[$4]{$1}}
\\pdfpagewidth=\\wd0
\\pdfpageheight=\\ht0
\\hoffset=-1in
\\voffset=-1in
\\shipout\\hbox{$background\\box0}
\\end{document}
END
   run pdflatex -interaction=nonstopmode -halt-on-error figure.tex
   test -z "$5" || "$5" figure.pdf
   cp figure.pdf "$output/$2.pdf" || fail "Cannot write $output/$2.pdf"
   echo "$output/$2.pdf"
}

test $# -eq 1 || {
   echo "Usage: sun95_figures.sh directory" >&2
   exit 1
}
test -n "$KAPPA_DIR" ||
   fail "KAPPA_DIR is not set. Run the Starlink login first"
for file in display ardmask m31.sdf iras.sdf ccdframec.sdf; do
   test -r "$KAPPA_DIR/$file" || fail "There is no $file in $KAPPA_DIR"
done
for program in pdflatex gs; do
   command -v $program >/dev/null 2>&1 || fail "The program $program is missing"
done
unset CDPATH
output=`cd "$1" 2>/dev/null && pwd` || fail "There is no directory $1"
test -w "$output" || fail "Cannot write in $1"

#  A user's own settings must not change the plots.
for variable in `env | LC_ALL=C sed -n 's/^\([A-Za-z_][A-Za-z_0-9]*\)=.*/\1/p'`; do
   case $variable in
      KAPPA_DIR | PGPLOT_DIR) ;;
      GIZA_* | KAPPA_* | PGPLOT_*) unset "$variable";;
   esac
done

#  In a path with "//" TeX would search all directories below that place.
work=${TMPDIR:-/tmp}
work=`mktemp -d "${work%/}/sun95.XXXXXX"` ||
   fail "Cannot make a temporary directory"
trap 'cd /; rm -rf "$work"' EXIT
trap 'exit 1' HUP INT TERM

HOME=$work
LC_ALL=C
ADAM_NOPROMPT=1
ADAM_EXIT=1
export HOME LC_ALL ADAM_NOPROMPT ADAM_EXIT


#  "The Graphics Database in Action"
#  =================================

begin_section window
cp "$KAPPA_DIR/m31.sdf" "$KAPPA_DIR/iras.sdf" . || fail "Cannot copy the data"
set_page 4250 2500

#  Figure 1
kappa gdset apdf_p
kappa gdclear
kappa lutable mapping=linear coltab=grey
kappa display iras noaxes mode=perc percentiles='[10,99]'
write_figure pgplot.pdf sun95_gd1 $grey

#  Figure 2
kappa gdclear
kappa picdef mode=cl fraction='[0.6,1.0]' outline=no
kappa display m31 axes mode=perc percentiles='[99,30]' style='colour=black'
write_figure pgplot.pdf sun95_gd2 $grey

#  Figure 3
make_list boxpos ndf=m31 '0:41:33.5 40:33:01' '0:39:25.0 40:54:17'
kappa listshow boxpos plot=box
write_figure pgplot.pdf sun95_gd3 $grey

#  The lines of Figure 8 start at two corners of this box.
find_corners boxpos
left=$x1 bottom=$y1 right=$x2 top=$y2

#  Figure 4
kappa picdef mode=xy lbound='[0.9155139,0.5470942]' \
   ubound='[1.683106,0.9799599]' nooutline
kappa display 'm31(173:213,79:114)' border noaxes mode=scale \
   high=3889.016 low=10854.78
write_figure pgplot.pdf sun95_gd4 $grey

#  They end at two corners of this image, whose pixel coordinates are its
#  pixel indices, less 1 for the lower ones.
make_list magpos 'frame=pixel dim=2' '172.0 78.0' '213.0 114.0'
find_corners magpos

#  Figure 5
kappa contour noclear noaxes nokey iras mode=perc percentiles='[55,75,95]' \
   style='colour=black'
make_list ttlpos frame=basepic '1.308796 0.9839679'
kappa listshow ttlpos plot=text name=base strings='"IRAS 12 \gmm contours"'
write_figure pgplot.pdf sun95_gd5 $grey

#  Figure 6
make_list zz ndf=m31 '0:41:22.7 40:35:12' '0:39:56.5 40:50:27'
kappa listshow zz plot=chain marker=3 style='colour=white'
kappa profile m31 incat=zz out=m31_prof
kappa profile iras incat=zz out=iras_prof
kappa picdef mode=xy lbound='[0.93,0.03]' ubound='[1.67,0.54]' nooutline
kappa linplot m31_prof style='"tickall=0,colour(curve)=black,
drawtitle=0,label(2)=DSS data value (black)"'
write_figure pgplot.pdf sun95_gd6 $grey

#  Figure 7
kappa linplot iras_prof noclear noalign style='"edge(2)=r,tickall=0,
colour(curve)=white,drawtitle=0,label(2)=IRAS data value (white)"'
write_figure pgplot.pdf sun95_gd7 $grey

#  Figure 8
kappa piclist picnum=1
make_list war1pos frame=basepic "$left $top" "$x1 $y2"
kappa listshow war1pos plot=poly style='colour=black' name=base
make_list war2pos frame=basepic "$right $bottom" "$x2 $y1"
kappa listshow war2pos plot=poly name=base
write_figure pgplot.pdf sun95_gd8 $grey


#  "An Example" of "Working With PostScript Files"
#  ===============================================

begin_section postscript
cp "$KAPPA_DIR/m31.sdf" "$KAPPA_DIR/iras.sdf" . || fail "Cannot copy the data"
unset PGPLOT_PS_WIDTH PGPLOT_PS_HEIGHT
PGPLOT_PS_FONT=Times
export PGPLOT_PS_FONT

cat >style1 <<'END'
tickall=0
colour=black
gap(2)=1000
drawtitle=0
label(2)=DSS data value (solid)
textlabgap(1)=0.02
labelunits=0
END

cat >style2 <<'END'
edge(2)=r
gap(2)=0.2
tickall=0
colour=black
style(curve)=4
drawtitle=0
numlab(1)=0
textlab(1)=0
label(2)=IRAS data value (dotted)
textlabgap(1)=0.02
labelunits=0
END

#  Figure 9
kappa gdset aps_p
kappa gdclear
kappa picdef mode=xy lbound='[0.0,0.0]' ubound='[0.6,0.6]' outline=no
kappa piclabel main
kappa display m31 axes mode=perc percentiles='[99,30]' \
   style="'colour=black,size=0.6'" margin='[0.12,0.02]'
make_list boxpos ndf=m31 '0:41:33.5 40:33:01' '0:39:25.0 40:54:17'
kappa listshow boxpos plot=box style='colour=black'

kappa picdef mode=xy lbound='[0.6,0.3]' ubound='[1.0,0.6]' outline=no
kappa display 'm31(173:213,79:114)' border noaxes mode=scale \
   low=10854.78 high=3889 margin=! borstyle='width=2'
kappa piclist name=data picnum=last
kappa piclabel mag
kappa contour noclear noaxes nokey iras mode=perc percentiles='[55,75,95]'
make_list ttlpos frame=basepic '0.8 0.6'
kappa listshow ttlpos plot=text strings='"IRAS 12 \gmm contours"' just=bc
make_list prfpos ndf=m31 '0:41:22.7 40:35:12' '0:39:56.5 40:50:27'
kappa listshow prfpos plot=chain marker=3 style="'colour=white,width=3'"

kappa profile m31 incat=prfpos out=m31_prof
kappa profile iras incat=prfpos out=iras_prof
kappa picdef mode=xy lbound='[0.6,0.0]' ubound='[1.0,0.3]' outline=no
kappa linplot m31_prof style=^style1 keystyle='size=0.7'
kappa linplot iras_prof noclear noalign style=^style2

kappa picsel main
find_corners boxpos
left=$x1 bottom=$y1 right=$x2 top=$y2
make_list magpos 'frame=pixel dim=2' '172.0 78.0' '213.0 114.0'
kappa picsel mag
find_corners magpos
make_list war1pos frame=basepic "$left $top" "$x1 $y2"
kappa listshow war1pos plot=poly style='colour=black' name=base
make_list war2pos frame=basepic "$right $bottom" "$x2 $y1"
kappa listshow war2pos plot=poly name=base

#  The Greek letter is in a font of its own. If the fonts are TrueType (type
#  42), it has the same name as the font of the other letters. Ghostscript
#  would put the two together, and then make a bitmap of the letter. So give
#  each TrueType font another name. The text does not use that name, but it
#  selects fonts of type 1 by theirs, and so those have to stay.
awk '/^\/FontType / {type = $2}
     /^\/FontName / && type == 42 {$2 = $2 "-" NR; type = 0}
     {print}' pgplot.ps >figure.ps

#  Keep the pixels of the images, which Ghostscript would otherwise reduce
#  in number and store with losses.
run gs -q -dSAFER -dBATCH -dNOPAUSE -sDEVICE=pdfwrite \
   -dAutoRotatePages=/None -dEmbedAllFonts=true \
   -dDownsampleGrayImages=false -dDownsampleColorImages=false \
   -dDownsampleMonoImages=false \
   -dAutoFilterGrayImages=false -dGrayImageFilter=/FlateEncode \
   -dAutoFilterColorImages=false -dColorImageFilter=/FlateEncode \
   -sOutputFile=pgplot.pdf figure.ps

#  The figure is the part of the page in which something is drawn, with a
#  margin of 2 points.
run gs -q -dSAFER -dBATCH -dNOPAUSE -sDEVICE=bbox pgplot.pdf
box=`awk '/^%%HiResBoundingBox:/ {print $2 - 2, $3 - 2, $4 + 2, $5 + 2}' \
   "$work/log"`
test -n "$box" || fail "Ghostscript finds nothing on the page of Figure 9"
write_figure pgplot.pdf sun95_gd9 '' "viewport=$box,clip" check_title
unset PGPLOT_PS_FONT


#  "Doing it the ARD Way"
#  ======================

begin_section regions

#  Two images of 270 by 360 pixels, with a space of 2 pixels between them
set_page 2710 1800

#  The regions that the text lists first
cat >regions.txt <<'END'
ELLIPSE( 174.1, 234.4, 82.2, -43.5, 65.64783 )
ELLIPSE( 168.1, 209.1, 29.4, -19.7, 9.441798 )
ELLIPSE( 42.2, 244.1, 13, -10.3, 111.8452 )
ROTBOX( 40.5, 219.2, 63.8, 38.3, 37.24281 )
RECT( 141.5, 1.4, 143.9, 358.8 )
POLYGON( 229.8, 247.7, 233.4, 247.7, 233.4, 258.6, 231, 267, 229.8, 265.8, 228.6, 256.2 )
END

#  Those that it has after they are combined
cat >demo.ard <<'END'
COFRAME(PIXEL)
RECT( 141.5, 1.4, 143.9, 358.8 )
POLYGON( 229.8, 247.7,
         233.4, 247.7,
         233.4, 258.6,
         231, 267,
         229.8, 265.8,
         228.6, 256.2 )
( ELLIPSE( 174.1, 234.4, 82.2, -43.5, 65.64783 )
  .AND.
  ( .NOT. ELLIPSE( 168.1, 209.1, 29.4, -19.7, 9.441798 ) ) )
( ELLIPSE( 42.2, 244.1, 13, -10.3, 111.8452 )
  .XOR.
  ROTBOX( 40.5, 219.2, 63.8, 38.3, 37.24281 ) )
END

kappa ardmask "$KAPPA_DIR/ccdframec" demo.ard ardccdmask
kappa gdset apdf_p
kappa gdclear
kappa lutable mapping=linear coltab=grey

#  ARDPLOT draws the outline of all regions of a file together, so each of
#  them has a file of its own. With the tolerance of the default style, the
#  narrow rectangle would have gaps at two corners.
kappa picdef mode=cl fraction='[0.49815,1.0]' outline=no
kappa display "$KAPPA_DIR/ccdframec(:270,:360)" noaxes mode=perc \
   percentiles='[5,90]'
while read -r region; do
   printf 'COFRAME(PIXEL)\n%s\n' "$region" >region.ard
   kappa ardplot region.ard style='tol=0.0001'
done <regions.txt

kappa picdef mode=cr fraction='[0.49815,1.0]' outline=no
kappa display 'ardccdmask(:270,:360)' noaxes mode=perc \
   percentiles='[5,90]' badcol=red
write_figure pgplot.pdf sun95_ardwork
