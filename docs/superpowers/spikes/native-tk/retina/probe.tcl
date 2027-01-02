# Show the retinaprobe test picture in three areas and print where they are.
#
#   wish probe.tcl ?-lib PATH? ?-shot FILE.png?
#
# -lib   the retinaprobe shared library (default: next to this script).
# -shot  write a PNG of the canvas (captured with tkimg's window format,
#        written with Tk's own PNG writer, which does not interlace), print
#        "shot FILE X Y" (the screen position of its top left corner), and
#        exit.  Without it the window stays open for screencapture.
#
# Prints "area NAME X Y W H" in points, in screen coordinates, for each
# area that this Tk can show, then "scale S", the backing scale.

set here [file dirname [file normalize [info script]]]
set lib [file join $here retinaprobe[info sharedlibextension]]
set shot ""
foreach {opt value} $argv {
    switch -- $opt {
        -lib {set lib $value}
        -shot {set shot $value}
        default {error "unknown option $opt"}
    }
}
load $lib Retinaprobe

set size 200
set gap 30
set top 30
wm title . "retinaprobe"
canvas .c -width [expr {3 * $size + 4 * $gap}] -height [expr {$size + 2 * $top}] \
    -background grey70 -highlightthickness 0 -borderwidth 0
pack .c

set areas {}
set x $gap

# Area a: Tk photo filled with Tk_PhotoPutBlock.
image create photo probe_a -width $size -height $size
retinaprobe::photo probe_a
.c create image $x $top -anchor nw -image probe_a
.c create text $x [expr {$top - 4}] -anchor sw -text "a: photo"
lappend areas a $x
incr x [expr {$size + $gap}]

# Area b: canvas item drawn with XPutImage.
.c create ximage $x $top
.c create text $x [expr {$top - 4}] -anchor sw -text "b: XPutImage"
lappend areas b $x
incr x [expr {$size + $gap}]

# Area c: CGImage at the backing scale (macOS only).
if {[llength [info commands retinaprobe::cgview]]} {
    retinaprobe::cgview .c.cg
    .c create window $x $top -anchor nw -window .c.cg
    .c create text $x [expr {$top - 4}] -anchor sw -text "c: CGImage"
    lappend areas c $x
}

proc report {} {
    global areas top size shot
    update
    set rx [winfo rootx .c]
    set ry [winfo rooty .c]
    foreach {name x} $areas {
        puts "area $name [expr {$rx + $x}] [expr {$ry + $top}] $size $size"
    }
    puts "scale [retinaprobe::scale]"
    flush stdout
    if {$shot ne ""} {
        package require img::window
        set img [image create photo -format window -data .c]
        $img write $shot -format png
        puts "shot $shot $rx $ry"
        flush stdout
        exit
    }
}
after 500 report
