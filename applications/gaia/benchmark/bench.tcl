# Timed display operations shared by the GAIA and DS9 benchmarks.
#
# An adapter defines the procedures of namespace ::bench::app (open, zoom,
# pan, cut, cmap, nplanes, plane, sync, info; see README.md), and
# bench::main then runs every operation on every data set named by the
# environment and appends one JSON object per operation to a file.
#
# Environment:
#   BENCH_DATA      space-separated FITS paths, each with its JSON beside it
#   BENCH_OUT       JSON-lines file to append to
#   BENCH_DONE      file that receives "ok" or "error: MESSAGE" at the end
#   BENCH_LABEL     label of the display, such as x11-local or aqua
#   BENCH_QUICK     1 to run every operation once, without a warm-up
#   BENCH_PROGRESS  file that holds "DATASET OP" while OP runs

namespace eval ::bench {
    variable quick 0
    variable dataset ""
    variable stats {}
    variable common {}

    # Repetitions of each operation, and the steps of the multi-step ones.
    variable reps {
        load 3 zoom 5 pan_half 10 cut_drag 3 cmap_change 10
        plane_step 3 animate 1
    }
    variable drag_steps 50
    variable plane_steps 50
}

# Return a JSON string literal for a Tcl string.
proc ::bench::json_string {text} {
    set out "\""
    foreach char [split $text ""] {
        scan $char %c code
        switch -- $char {
            "\"" {append out "\\\""}
            "\\" {append out "\\\\"}
            "\n" {append out "\\n"}
            "\r" {append out "\\r"}
            "\t" {append out "\\t"}
            default {
                if {$code < 0x20} {
                    append out [format "\\u%04x" $code]
                } else {
                    append out $char
                }
            }
        }
    }
    return "$out\""
}

# Return a JSON number for a Tcl number.
proc ::bench::json_number {value} {
    if {[string is entier -strict $value]} {
        return $value
    }
    return [format %.6g $value]
}

# Return a JSON array of numbers.
proc ::bench::json_numbers {values} {
    set parts {}
    foreach value $values {
        lappend parts [json_number $value]
    }
    return "\[[join $parts ,]\]"
}

# Return a JSON object from a dict whose values are already JSON text.
proc ::bench::json_object {fields} {
    set parts {}
    dict for {key value} $fields {
        lappend parts "[json_string $key]:$value"
    }
    return "\{[join $parts ,]\}"
}

# Return the flat fields of the JSON object written by make_data.py, as a
# dict.  Strings and numbers become their values and arrays become lists.
proc ::bench::read_stats {path} {
    set in [open $path r]
    set text [read $in]
    close $in
    set fields {}
    set pattern {"([A-Za-z0-9_]+)"\s*:\s*("(?:[^"\\]|\\.)*"|\[[^\]\[]*\]|[-+0-9.eE]+)}
    foreach {- key value} [regexp -all -inline $pattern $text] {
        switch -- [string index $value 0] {
            "\"" {set value [string range $value 1 end-1]}
            "\[" {set value [string map {, " "} [string range $value 1 end-1]]}
        }
        dict set fields $key $value
    }
    foreach key {name min max p01 p99} {
        if {![dict exists $fields $key]} {
            error "$path has no \"$key\""
        }
    }
    return $fields
}

proc ::bench::first_line_number {text} {
    if {[regexp {[-+]?[0-9]+(?:\.[0-9]+)?} $text number]} {
        return $number
    }
    return 0
}

proc ::bench::loadavg {} {
    if {![catch {open /proc/loadavg r} in]} {
        set text [read $in]
        close $in
        return [first_line_number $text]
    }
    if {![catch {exec sysctl -n vm.loadavg} text]} {
        return [first_line_number $text]
    }
    return 0
}

proc ::bench::cpus {} {
    foreach command {{nproc} {sysctl -n hw.ncpu}} {
        if {![catch {exec {*}$command} text] && [string is entier -strict $text]} {
            return $text
        }
    }
    return 0
}

proc ::bench::median {values} {
    set sorted [lsort -real $values]
    set n [llength $sorted]
    if {$n % 2} {
        return [lindex $sorted [expr {$n / 2}]]
    }
    return [expr {([lindex $sorted [expr {$n / 2 - 1}]] +
                   [lindex $sorted [expr {$n / 2}]]) / 2.0}]
}

proc ::bench::set_progress {op} {
    variable dataset
    if {[info exists ::env(BENCH_PROGRESS)]} {
        set out [open $::env(BENCH_PROGRESS) w]
        puts $out "$dataset $op"
        close $out
    }
}

# Wait until the application has drawn everything and the display has done
# it: the adapter's sync runs the application's pending redraws, then a round
# trip to the X server (XQueryPointer, through winfo pointerxy) returns only
# after the server has handled every request sent before it, including image
# transfers such as MIT-SHM puts that return to the client at once.  Without
# Tk (the tests' tclsh) there is no server and no round trip.
proc ::bench::sync {} {
    ::bench::app::sync
    if {[llength [info commands winfo]]} {
        winfo pointerxy .
    }
}

# Run a script and return its wall time in milliseconds.
proc ::bench::time_ms {script} {
    set start [clock microseconds]
    uplevel 1 $script
    return [expr {([clock microseconds] - $start) / 1000.0}]
}

# Time an operation.  "before" is run untimed before every run, "body" is
# timed and receives the run number (0 for the warm-up) in variable "run".
proc ::bench::measure {op reps steps before body} {
    variable quick
    variable dataset
    variable common
    set_progress $op
    if {$quick} {
        set reps 1
        set runs {1}
    } else {
        set runs [list 0]
        for {set i 1} {$i <= $reps} {incr i} {
            lappend runs $i
        }
    }
    set load_before [loadavg]
    set times {}
    foreach run $runs {
        uplevel 1 [list set run $run]
        uplevel 1 $before
        set ms [uplevel 1 [list ::bench::time_ms $body]]
        if {$run > 0} {
            lappend times $ms
        }
    }
    set record $common
    dict set record date [json_string [clock format [clock seconds] \
                                           -gmt 1 -format %Y-%m-%dT%H:%M:%SZ]]
    dict set record loadavg_before [json_number $load_before]
    dict set record loadavg [json_number [loadavg]]
    dict set record dataset [json_string $dataset]
    dict set record op [json_string $op]
    dict set record reps $reps
    dict set record ms [json_numbers $times]
    dict set record median_ms [json_number [median $times]]
    # Not tcl::mathfunc::min: TclX, which GAIA loads, replaces it with a
    # function of exactly two arguments.
    dict set record min_ms [json_number [lindex [lsort -real $times] 0]]
    dict set record steps $steps
    write_line [json_object $record]
}

proc ::bench::write_line {line} {
    set out [open $::env(BENCH_OUT) a]
    puts $out $line
    close $out
}

# Fields shared by every record of a run.
proc ::bench::common_fields {} {
    set info [::bench::app::info]
    if {[catch {tk windowingsystem} windowing]} {
        set windowing none
    }
    set fields [dict create \
        app [json_string [dict get $info app]] \
        app_version [json_string [dict get $info app_version]] \
        tk_version [json_string [info patchlevel]] \
        windowing [json_string $windowing] \
        label [json_string $::env(BENCH_LABEL)] \
        host [json_string [info hostname]] \
        cpus [cpus] \
        canvas [json_numbers [list [dict get $info canvas_width] \
                                  [dict get $info canvas_height]]]]
    dict for {key value} $info {
        if {$key ni {app app_version canvas_width canvas_height}} {
            if {[string is double -strict $value]} {
                dict set fields $key [json_number $value]
            } else {
                dict set fields $key [json_string $value]
            }
        }
    }
    return $fields
}

proc ::bench::reps_of {op} {
    variable reps
    if {[string match zoom_* $op]} {
        return [dict get $reps zoom]
    }
    return [dict get $reps $op]
}

# Run every operation on one data set.
proc ::bench::run_dataset {path} {
    variable dataset
    variable stats
    variable common
    variable drag_steps
    variable plane_steps
    set stats [read_stats "[file rootname $path].json"]
    set dataset [dict get $stats name]
    set p01 [dict get $stats p01]
    set p99 [dict get $stats p99]
    set max [dict get $stats max]

    set common [common_fields]
    measure load [reps_of load] 1 {} {
        ::bench::app::open $path
        ::bench::sync
    }
    set common [common_fields]
    set width [dict get [::bench::app::info] canvas_width]

    foreach factor {2 0.5 0.125} {
        measure zoom_$factor [reps_of zoom] 1 {
            ::bench::app::zoom 1
            ::bench::sync
        } {
            ::bench::app::zoom $factor
            ::bench::sync
        }
    }
    ::bench::app::zoom 1
    ::bench::sync

    set half [expr {$width / 2}]
    measure pan_half [reps_of pan_half] 1 {} {
        ::bench::app::pan [expr {$run % 2 ? $half : -$half}] 0
        ::bench::sync
    }

    measure cut_drag [reps_of cut_drag] $drag_steps {} {
        for {set k 1} {$k <= $drag_steps} {incr k} {
            ::bench::app::cut $p01 [expr {$p99 + $k * ($max - $p99) / double($drag_steps)}]
            ::bench::sync
        }
    }
    ::bench::app::cut $p01 $p99
    ::bench::sync

    measure cmap_change [reps_of cmap_change] 1 {} {
        ::bench::app::cmap [expr {$run % 2 ? "heat" : "grey"}]
        ::bench::sync
    }
    ::bench::app::cmap grey
    ::bench::sync

    set nplanes [::bench::app::nplanes]
    if {$nplanes > 1} {
        measure plane_step [reps_of plane_step] $plane_steps {} {
            for {set k 0} {$k < $plane_steps} {incr k} {
                ::bench::app::plane [expr {$k % $nplanes + 1}]
                ::bench::sync
            }
        }
        measure animate [reps_of animate] $nplanes {} {
            for {set n 1} {$n <= $nplanes} {incr n} {
                ::bench::app::plane $n
                ::bench::sync
            }
        }
    }
}

proc ::bench::write_done {text} {
    set out [open $::env(BENCH_DONE) w]
    puts $out $text
    close $out
}

# Run the benchmark as the environment describes, and write the done file.
proc ::bench::main {} {
    variable quick
    variable dataset
    set quick [expr {[info exists ::env(BENCH_QUICK)] && $::env(BENCH_QUICK) eq "1"}]
    if {[catch {
        foreach path $::env(BENCH_DATA) {
            set dataset [file rootname [file tail $path]]
            run_dataset $path
        }
    } message]} {
        set op ""
        if {[info exists ::env(BENCH_PROGRESS)] &&
            ![catch {open $::env(BENCH_PROGRESS) r} in]} {
            set op [string trim [read $in]]
            close $in
        }
        write_done "error: in $op: $message"
        return
    }
    write_done ok
}
