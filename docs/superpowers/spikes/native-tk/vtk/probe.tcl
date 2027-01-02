# Show the vtkprobe scene in VTK's Tk render widget.
#
#   wish probe.tcl -vtk VTK_LIBDIR -lib VTKPROBE_LIBRARY ?-test?
#
# -vtk   the directory holding libvtkRenderingTk-9.7 (OUTDIR/install/lib64
#        on Linux, OUTDIR/install/lib on macOS)
# -lib   the vtkprobe library built from CMakeLists.txt
# -test  run the checks, print PASS or "FAIL: REASON", and exit
#
# Without -test the window stays open: drag with button 1 to rotate, and
# use the wheel to zoom.

set vtkdir ""
set lib ""
set test 0
for {set i 0} {$i < [llength $argv]} {incr i} {
    switch -- [lindex $argv $i] {
        -vtk {set vtkdir [lindex $argv [incr i]]}
        -lib {set lib [lindex $argv [incr i]]}
        -test {set test 1}
        default {error "unknown option [lindex $argv $i]"}
    }
}

load [file join $vtkdir libvtkRenderingTk-9.7[info sharedlibextension]] Vtktkrenderwidget
load $lib Vtkprobe

wm title . vtkprobe
vtkTkRenderWidget .r -width 600 -height 500 -rw [vtkprobe::create]
pack .r -fill both -expand 1

bind .r <Expose> {%W Render}
bind .r <ButtonPress-1> {vtkprobe::event press1 %x %y}
bind .r <Motion> {vtkprobe::event motion %x %y}
bind .r <ButtonRelease-1> {vtkprobe::event release1 %x %y}
bind .r <Button-4> {vtkprobe::event wheelup %x %y}
bind .r <Button-5> {vtkprobe::event wheeldown %x %y}
bind .r <MouseWheel> {
    vtkprobe::event [expr {%D > 0 ? "wheelup" : "wheeldown"}] %x %y
}

# Background of the scene, as 0-255 values.
set background {26 26 51}

proc settle {} {
    update
    after 300
    update
}

# Export the scene and return {width height fraction}, where fraction is the
# part of a sample of the pixels that differs from the background.
proc exported {} {
    global background
    set path [file join [expr {[info exists ::env(TMPDIR)] ? $::env(TMPDIR) : "/tmp"}] \
                  vtkprobe-[pid].png]
    vtkprobe::export $path
    set img [image create photo -file $path]
    file delete $path
    set w [image width $img]
    set h [image height $img]
    set differ 0
    set total 0
    for {set y 0} {$y < $h} {incr y 5} {
        for {set x 0} {$x < $w} {incr x 5} {
            incr total
            foreach v [$img get $x $y] b $background {
                if {abs($v - $b) > 10} {
                    incr differ
                    break
                }
            }
        }
    }
    image delete $img
    return [list $w $h [expr {double($differ) / $total}]]
}

proc check {} {
    settle

    # 1. The backend.
    set want [expr {[tk windowingsystem] eq "aqua" ? "vtkCocoaRenderWindow" : "vtkXOpenGLRenderWindow"}]
    set got [vtkprobe::backend]
    if {$got ne $want} {
        return "backend is $got, not $want"
    }

    # 2. The picture is drawn at the widget's size.
    lassign [exported] w h fraction
    if {$w != 600 || $h != 500} {
        return "export is ${w}x$h, not 600x500"
    }
    if {$fraction <= 0.05} {
        return "only [format %.3f $fraction] of the picture differs from the background"
    }

    # 3. Resizing the window resizes the picture.
    wm geometry . 800x600
    settle
    lassign [exported] w h fraction
    if {$w != 800 || $h != 600} {
        return "export after resizing is ${w}x$h, not 800x600"
    }

    # 4. Dragging with button 1 turns the camera.  The drag is along the top
    # of the window, clear of the image plane widget, which takes button 1
    # presses on the plane for itself.
    set before [vtkprobe::camera]
    event generate .r <ButtonPress-1> -x 30 -y 30
    for {set i 1} {$i <= 10} {incr i} {
        event generate .r <Motion> -x [expr {30 + 20 * $i}] -y 30 -state 0x100
        update
    }
    event generate .r <ButtonRelease-1> -x 230 -y 30 -state 0x100
    update
    set after [vtkprobe::camera]
    set moved 0
    foreach a $before b $after {
        if {abs($a - $b) > 1e-6} {
            set moved 1
        }
    }
    if {!$moved} {
        return "the camera did not move: $before"
    }
    return ""
}

if {$test} {
    after 200 {
        if {[catch {check} reason]} {
            set reason "error: $reason"
        }
        if {$reason eq ""} {
            puts PASS
        } else {
            puts "FAIL: $reason"
        }
        flush stdout
        exit [expr {$reason eq "" ? 0 : 1}]
    }
}
