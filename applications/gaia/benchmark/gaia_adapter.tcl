# The benchmark operations of bench.tcl for GAIA.
#
# Sourced into a running GAIA through its remote-control socket.  The
# operations go through the same objects as GAIA's menus: the image
# control widget for zooming, the canvas for panning, the rtdimage for
# cuts and color maps, and the cube toolbox for planes.
#
# BENCH_CANVAS ("WIDTHxHEIGHT", default 1200x1000) is the size of the
# image area in screen pixels.

namespace eval ::bench::app {
    variable ctrl [lindex [::skycat::SkyCat::get_skycat_images] 0]
    variable image [$ctrl get_image]
    variable gaia [winfo parent $ctrl]
    variable canvas [$ctrl get_canvas]
    variable path ""
    variable planes 1
    variable maps {grey ramp.lasc heat heat.lasc}

    variable size 1200x1000
    if {[::info exists ::env(BENCH_CANVAS)]} {
        set size $::env(BENCH_CANVAS)
    }
    lassign [split $size x] width height
    $ctrl configure -canvaswidth $width -canvasheight $height
    $canvas configure -xscrollincrement 1 -yscrollincrement 1
    update

    # Load a file and show it at zoom 1 with a linear scale, the p01 to
    # p99 cuts of its statistics, and the grey color map.
    proc open {p} {
        variable gaia
        variable ctrl
        variable image
        variable path
        variable planes
        set path $p
        set stats [::bench::read_stats "[file rootname $p].json"]
        set shape [dict get $stats shape]
        set planes [expr {[llength $shape] > 2 ? [lindex $shape 2] : 1}]
        $gaia open $p
        $ctrl scale 1 1
        $image colorscale linear
        $image itt file ramp.iasc
        $image cmap file ramp.lasc
        $image cut [dict get $stats p01] [dict get $stats p99]
    }

    # FACTOR below 1 is a shrink, which RTD asks for as a negative scale.
    proc zoom {factor} {
        variable ctrl
        if {$factor >= 1} {
            set n [expr {int($factor)}]
        } else {
            set n [expr {-int(round(1.0 / $factor))}]
        }
        $ctrl scale $n $n
    }

    proc pan {dx dy} {
        variable canvas
        if {$dx} {
            $canvas xview scroll $dx units
        }
        if {$dy} {
            $canvas yview scroll $dy units
        }
    }

    proc cut {low high} {
        variable image
        $image cut $low $high
    }

    proc cmap {name} {
        variable image
        variable maps
        $image cmap file [dict get $maps $name]
    }

    proc nplanes {} {
        variable planes
        return $planes
    }

    proc plane {n} {
        variable gaia
        set cube [$gaia get_gaia_cube]
        if {$cube eq ""} {
            error "GAIA has no cube toolbox open"
        }
        $cube set_display_plane $n
    }

    proc sync {} {
        update idletasks
        update
    }

    proc info {} {
        variable canvas
        variable ctrl
        return [dict create \
                    app gaia \
                    app_version $::gaia_version \
                    canvas_width [winfo width $canvas] \
                    canvas_height [winfo height $canvas] \
                    shm [$ctrl cget -usexshm]]
    }
}
