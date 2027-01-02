# The Tcl side of check_stack.py.
#
# Usage: INTERPRETER checks.tcl NAME ?ARG ...?
#
# Runs the check NAME and prints one line, "@@check " followed by a JSON
# object with the fields:
#   ok          true if the check's own test passed
#   detail      a short description of the result or the error
#   loaded_from the Tcl library, the interpreter, the loaded shared
#               libraries and the files of every loaded package, so that
#               the caller can see which installation was used
#   versions    (check "versions" only) every known version of each package
# When the environment variable CHECK_REPORT is set, the line is written to
# that file instead of standard output.

namespace eval ::check {
    variable name [lindex $::argv 0]
    variable args [lrange $::argv 1 end]
    variable errors {}
}

proc ::check::json_string {s} {
    set map {\\ \\\\ \" \\\" \n \\n \r \\r \t \\t}
    set out [string map $map $s]
    regsub -all {[\x00-\x1f]} $out {} out
    return "\"$out\""
}

proc ::check::json_list {items} {
    set parts {}
    foreach item $items {
        lappend parts [json_string $item]
    }
    return "\[[join $parts ,]\]"
}

# The absolute paths named in a package's "package ifneeded" script.
proc ::check::script_paths {script} {
    set paths {}
    foreach word [regexp -all -inline {/[^\s\"\{\}\]\[;]+} $script] {
        if {[file exists $word]} {
            lappend paths $word
        }
    }
    return $paths
}

proc ::check::loaded_from {} {
    set paths [list [info library] [info nameofexecutable]]
    if {[info exists ::tk_library]} {
        lappend paths $::tk_library
    }
    foreach loaded [info loaded] {
        set file [lindex $loaded 0]
        if {$file ne ""} {
            lappend paths $file
        }
    }
    foreach pkg [package names] {
        set version [package provide $pkg]
        if {$version eq ""} {
            continue
        }
        foreach path [script_paths [package ifneeded $pkg $version]] {
            lappend paths $path
        }
    }
    return [lsort -unique $paths]
}

proc ::check::report {ok detail {extra {}}} {
    variable errors
    if {$ok && [llength $errors]} {
        set ok 0
        set detail "background error: [lindex $errors 0]"
    }
    set fields [list \
        "\"ok\": [expr {$ok ? "true" : "false"}]" \
        "\"detail\": [json_string $detail]" \
        "\"loaded_from\": [json_list [loaded_from]]"]
    foreach {key value} $extra {
        lappend fields "[json_string $key]: $value"
    }
    set line "@@check \{[join $fields {, }]\}"
    if {[info exists ::env(CHECK_REPORT)]} {
        set f [open $::env(CHECK_REPORT) w]
        puts $f $line
        close $f
    } else {
        puts $line
    }
    flush stdout
    exit 0
}

proc ::check::fail {detail} {
    report 0 $detail
}

# Runs BODY and reports its result as the detail, or the error it raised.
proc ::check::run {body} {
    if {[catch {uplevel #0 $body} result]} {
        fail $result
    }
    report 1 $result
}

proc ::check::require {cond message} {
    if {![uplevel 1 [list expr $cond]]} {
        error $message
    }
}

proc ::check::mapped {args} {
    update
    foreach w $args {
        if {![winfo ismapped $w]} {
            error "$w is not mapped"
        }
    }
}

# The mapped toplevels, other than ".", that have child widgets, and "."
# itself if it has any mapped children.
proc ::check::main_toplevels {} {
    set found {}
    foreach w [wm stackorder .] {
        lappend found $w
    }
    foreach w [winfo children .] {
        if {[winfo toplevel $w] eq $w && [winfo ismapped $w]
                && [llength [winfo children $w]] && [lsearch $found $w] < 0} {
            lappend found $w
        }
    }
    set mapped_children 0
    foreach w [winfo children .] {
        if {[winfo toplevel $w] ne $w && [winfo ismapped $w]} {
            set mapped_children 1
        }
    }
    if {!$mapped_children} {
        set found [lsearch -all -inline -not -exact $found .]
    }
    return $found
}

# The text shown by the label and message widgets inside W.
proc ::check::texts {w} {
    set out {}
    foreach child [winfo children $w] {
        if {[winfo class $child] in {Label Message TLabel}} {
            set text [string trim [$child cget -text]]
            if {$text ne ""} {
                lappend out $text
            }
        }
        lappend out {*}[texts $child]
    }
    return $out
}

# A description of each toplevel other than ".": its title and its texts.
proc ::check::describe {tops} {
    set out {}
    foreach w $tops {
        if {$w ne "."} {
            set text [string map {\n { }} [join [texts $w] { / }]]
            if {[string length $text] > 160} {
                set text "[string range $text 0 156]..."
            }
            lappend out "$w \"[wm title $w]\": $text"
        }
    }
    return [join $out {; }]
}

proc ::check::versions {packages} {
    catch {package require check-no-such-package}
    set parts {}
    foreach pkg $packages {
        if {[catch {package require $pkg} version]} {
            fail "package require $pkg: $version"
        }
        lappend parts "[json_string $pkg]: [json_list [package versions $pkg]]"
    }
    report 1 [info patchlevel] [list versions "\{[join $parts {, }]\}"]
}

proc ::check::adam {kappa_mon out} {
    package require Tclx
    adamtask.init
    adamtask kappa $kappa_mon
    set deadline [expr {[clock seconds] + 30}]
    while {[kappa path] == 0} {
        if {[clock seconds] > $deadline} {
            error "kappa_mon did not start in 30 s"
        }
        after 100
    }
    set ::check::adam_status ""
    set timer [after 60000 {set ::check::adam_status timeout}]
    kappa obey creframe \
        "mode=fl mean=1 lbound=\[1,1\] ubound=\[8,8\] out=$out" \
        -endmsg {set ::check::adam_status %S} \
        -paramreq {set ::check::adam_status "prompted for %n"}
    vwait ::check::adam_status
    after cancel $timer
    set status $::check::adam_status
    catch {kappa kill}
    require {[file exists $out.sdf]} "creframe ended with $status and made no $out.sdf"
    return "creframe: $status"
}

# Sources SCRIPT as the main program with ARGS as its argv, and after WAIT
# seconds reports its main toplevels.  It fails on a background error, and on
# a dialog (a transient toplevel or one of class Dialog), which a program that starts cleanly does
# not show.
proc ::check::program {script wait args} {
    proc ::bgerror {message} {
        lappend ::check::errors $message
    }
    set ::argv0 $script
    set ::argv $args
    set ::argc [llength $args]
    after [expr {$wait * 1000}] {
        set tops [::check::main_toplevels]
        set dialogs {}
        foreach w $tops {
            if {$w ne "." && ([wm transient $w] ne "" || [winfo class $w] eq "Dialog")} {
                lappend dialogs $w
            }
        }
        if {[llength $dialogs]} {
            ::check::fail "dialog at startup: [::check::describe $dialogs]"
        }
        if {[llength $tops]} {
            ::check::report 1 "toplevels: $tops [::check::describe $tops]"
        }
        ::check::fail "no main toplevel after the wait"
    }
    if {[catch {uplevel #0 [list source $script]} message]} {
        lappend ::check::errors $message
        ::check::fail "error: $message"
    }
    # The program returned without entering the event loop itself.
    vwait ::check::forever
}

switch -- $::check::name {
    versions {
        ::check::versions $::check::args
    }
    tcl {
        ::check::run {
            ::check::require {[clock format 0 -gmt 1 -format %Y] eq "1970"} "clock format"
            ::check::require {[string length [encoding convertto utf-8 \u00e9]] == 2} \
                "encoding convertto utf-8"
            set data [string repeat "starlink " 100]
            ::check::require {[zlib decompress [zlib compress $data]] eq $data} "zlib"
            info patchlevel
        }
    }
    tk {
        ::check::run {
            package require img::window
            wm geometry . +0+0
            canvas .c -width 200 -height 100 -background white -highlightthickness 0
            pack .c
            image create photo check_red -width 20 -height 20
            check_red put red -to 0 0 20 20
            .c create line 10 90 190 90 -width 3 -fill blue
            .c create text 100 20 -text "Starlink"
            .c create image 150 50 -image check_red
            tkwait visibility .c
            update
            set shot [image create photo -format window -data .c]
            ::check::require {[image width $shot] == 200 && [image height $shot] == 100} \
                "window image is [image width $shot]x[image height $shot]"
            set red [$shot get 150 50]
            ::check::require {$red eq {255 0 0}} "image item pixel is $red"
            set blue [$shot get 100 90]
            ::check::require {$blue eq {0 0 255}} "line pixel is $blue"
            info patchlevel
        }
    }
    itcl {
        ::check::run {
            package require Itk
            itcl::class ::CheckGreeter {
                method hello {} { return hello }
            }
            ::check::require {[[::CheckGreeter #auto] hello] eq "hello"} "itcl method"
            itcl::class ::CheckWidget {
                inherit itk::Widget
                constructor {args} {
                    itk_component add button {
                        button $itk_interior.button -text check
                    }
                    pack $itk_component(button)
                    eval itk_initialize $args
                }
            }
            ::CheckWidget .w
            pack .w
            ::check::mapped .w .w.button
            list Itcl [package provide Itcl] Itk [package provide Itk]
        }
    }
    iwidgets {
        ::check::run {
            package require Iwidgets
            iwidgets::entryfield .e -labeltext Name
            iwidgets::combobox .cb
            .cb insert list end one two
            pack .e .cb
            ::check::mapped .e .cb
            .e insert 0 text
            ::check::require {[.e get] eq "text"} "entryfield get"
            package provide Iwidgets
        }
    }
    tclx {
        ::check::run {
            package require Tclx
            keylset k a.b 1
            ::check::require {[keylget k a.b] == 1} "keylget"
            lassign {1 2} x y
            ::check::require {$x == 1 && $y == 2} "lassign"
            set user [id user]
            ::check::require {$user ne ""} "id user"
            package provide Tclx
        }
    }
    tdom {
        ::check::run {
            package require tdom
            set doc [dom parse {<a><b n="1"/><b n="2"/></a>}]
            set n [$doc selectNodes {count(//b)}]
            ::check::require {$n == 2} "XPath count is $n"
            $doc delete
            package provide tdom
        }
    }
    tkimg {
        ::check::run {
            package require Img
            set dir [lindex $::check::args 0]
            set p [image create photo -width 16 -height 8]
            $p put {#ff0000 #00ff00} -to 0 0 16 8
            foreach format {png jpeg gif} {
                set file [file join $dir check.$format]
                $p write $file -format $format
                set q [image create photo -file $file -format $format]
                ::check::require {[image width $q] == 16 && [image height $q] == 8} \
                    "$format read back as [image width $q]x[image height $q]"
            }
            package provide Img
        }
    }
    blt {
        ::check::run {
            blt::vector create ::checkx
            ::checkx set {1 2 3 4}
            blt::graph .g
            .g element create e -xdata ::checkx -ydata ::checkx
            pack .g
            ::check::mapped .g
            ::check::require {[.g element names] eq "e"} "graph elements"
            set blt_version
        }
    }
    adam {
        ::check::run {
            ::check::adam {*}$::check::args
        }
    }
    program {
        ::check::program {*}$::check::args
    }
    gaia3d {
        ::check::run {
            # gaia3d draws in a vtkTkRenderWidget, VTK's Tk widget, which
            # reaches into Tk's internals; render into one and read it back.
            package require vtk
            package require vtkinteraction
            vtkTkRenderWidget .rw -width 64 -height 48
            pack .rw
            ::check::mapped .rw
            set window [.rw GetRenderWindow]
            vtkRenderer ::check_renderer
            ::check_renderer SetBackground 1 0 0
            $window AddRenderer ::check_renderer
            $window Render
            vtkWindowToImageFilter ::check_grab
            ::check_grab SetInput $window
            ::check_grab ReadFrontBufferOff
            ::check_grab Update
            set scalars [[[::check_grab GetOutput] GetPointData] GetScalars]
            set red [lindex [$scalars GetRange 0] 0]
            set green [lindex [$scalars GetRange 1] 1]
            ::check::require {$red == 255 && $green == 0} \
                "rendered red background (red from $red, green up to $green)"
            package provide vtk
        }
    }
    default {
        ::check::fail "unknown check $::check::name"
    }
}
