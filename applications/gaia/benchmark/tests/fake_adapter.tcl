# An adapter for bench.tcl whose operations take known times.
#
# zoom defers its "paint" by 30 ms and sync waits for it, so a sync that
# does not wait shows up as a zoom faster than 30 ms.
#
# FAKE_FAIL names an operation that raises an error, or never returns if
# FAKE_HANG is set instead.  FAKE_PROGRESS_COPY is a file that cut appends
# the contents of BENCH_PROGRESS to.  FAKE_IPC is a Python interpreter with
# which open leaves a System V shared memory segment behind.

namespace eval ::bench::app {
    variable painted 1
    variable path ""

    proc maybe_fail {op} {
        if {[::info exists ::env(FAKE_FAIL)] && $::env(FAKE_FAIL) eq $op} {
            error "fake failure in $op"
        }
        if {[::info exists ::env(FAKE_HANG)] && $::env(FAKE_HANG) eq $op} {
            vwait ::bench::app::forever
        }
    }

    proc paint_later {ms} {
        variable painted
        set painted 0
        after $ms {set ::bench::app::painted 1}
    }

    proc open {p} {
        variable path
        maybe_fail open
        if {[::info exists ::env(FAKE_IPC)]} {
            # Leave a System V shared memory segment behind, as a crashed
            # application would.
            exec $::env(FAKE_IPC) -c \
                "import ctypes; ctypes.CDLL(None).shmget(0, 4096, 0o1600)"
        }
        set path $p
        after 10
    }

    proc zoom {factor} {
        maybe_fail zoom
        paint_later 30
    }

    proc pan {dx dy} {
        maybe_fail pan
    }

    proc cut {low high} {
        maybe_fail cut
        if {[::info exists ::env(FAKE_PROGRESS_COPY)]} {
            set in [::open $::env(BENCH_PROGRESS) r]
            set text [read $in]
            close $in
            set out [::open $::env(FAKE_PROGRESS_COPY) a]
            puts $out [string trim $text]
            close $out
        }
    }

    proc cmap {name} {
        maybe_fail cmap
    }

    proc nplanes {} {
        variable path
        return [expr {[string match *cube* $path] ? 4 : 1}]
    }

    proc plane {n} {
        maybe_fail plane
    }

    proc sync {} {
        variable painted
        if {!$painted} {
            vwait ::bench::app::painted
        }
    }

    proc info {} {
        return [dict create app fake app_version 1.0 \
                    canvas_width 1200 canvas_height 1000]
    }
}
