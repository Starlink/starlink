# The benchmark operations of bench.tcl for SAOImage DS9.
#
# Sourced by DS9's -source option.  Every operation goes through CommSet,
# the procedure that DS9's XPA and SAMP "set" commands call, so the work
# is what those commands do, with no time spent between processes.
#
# BENCH_CANVAS ("WIDTHxHEIGHT", default 1200x1000) is the size of the
# image area in screen pixels.

namespace eval ::bench::app {
    variable path ""
    variable planes 1

    # Run one DS9 command as its XPA server does: with the messages of the
    # command collected in ds9(msg) rather than shown in a dialog, and an
    # error raised if the command reported one.
    proc ds9 {args} {
        ::InitError bench
        ::CommSet {} $args
        set level $::ds9(msg,level)
        set msg $::ds9(msg)
        ::InitError tcl
        if {$level eq "error"} {
            error "ds9 $args: $msg"
        }
    }

    variable size 1200x1000
    if {[::info exists ::env(BENCH_CANVAS)]} {
        set size $::env(BENCH_CANVAS)
    }
    lassign [split $size x] width height
    ds9 width $width
    ds9 height $height
    update

    # Load a file and show it at zoom 1 with a linear scale, the p01 to
    # p99 cuts of its statistics, and the grey color map.
    proc open {p} {
        variable path
        variable planes
        set path $p
        set stats [::bench::read_stats "[file rootname $p].json"]
        set shape [dict get $stats shape]
        set planes [expr {[llength $shape] > 2 ? [lindex $shape 2] : 1}]
        ds9 file $p
        ds9 zoom to 1
        ds9 scale linear
        ds9 cmap grey
        ds9 scale limits [dict get $stats p01] [dict get $stats p99]
    }

    proc zoom {factor} {
        ds9 zoom to $factor
    }

    proc pan {dx dy} {
        ds9 pan $dx $dy image
    }

    proc cut {low high} {
        ds9 scale limits $low $high
    }

    proc cmap {name} {
        ds9 cmap $name
    }

    proc nplanes {} {
        variable planes
        return $planes
    }

    proc plane {n} {
        ds9 cube $n
    }

    proc sync {} {
        update idletasks
        update
    }

    proc info {} {
        return [dict create \
                    app ds9 \
                    app_version [lindex $::ds9(version) 0] \
                    canvas_width [winfo width $::ds9(canvas)] \
                    canvas_height [winfo height $::ds9(canvas)]]
    }
}
