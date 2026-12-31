#!/bin/sh
#+
#  Name:
#     fiotest.sh

#  Purpose:
#     Automake test script for FIO.

#  Description:
#     Runs fiotest, which prompts twice for a file name after it has
#     cancelled a parameter. Each prompt is answered with an empty
#     line, which accepts the suggested default, so the test runs
#     without a terminal.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

printf '\n\n' | ./fiotest
