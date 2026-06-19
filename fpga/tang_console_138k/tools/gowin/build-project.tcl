if {$argc < 1} {
    puts "usage: build-project.tcl <project.gprj> ?step?"
    exit 2
}

set project_file [lindex $argv 0]
set project_name [file rootname [file tail $project_file]]
set step [expr {$argc >= 2 ? [lindex $argv 1] : "all"}]

open_project $project_file
set_option -output_base_name $project_name
set_option -use_ready_as_gpio 1
set_option -use_done_as_gpio 1
run $step
run close
