#!/bin/sh
#+
#  Name:
#     getalinetest.sh

#  Purpose:
#     Automake test script for get_aline.

#  Description:
#     Runs the C and Fortran sample programs with two lines of input
#     and checks that each program reads and reports both lines, then
#     with no input and checks that each reports the end of file.

#  Exit Value:
#     Zero for success, non-zero for failure.
#-

status=0
for prog in csample fsample; do
   out=`printf 'first reply\nsecond reply\n' | ./$prog 2>&1`
   if test $? -ne 0; then
      echo "$prog failed"
      status=1
   fi
   echo "$out"
   for reply in "first reply" "second reply"; do
      case "$out" in
         *"$reply"*) ;;
         *) echo "$prog did not report \"$reply\""; status=1 ;;
      esac
   done
   out=`./$prog < /dev/null 2>&1`
   echo "$out"
   case "$out" in
      *"Nobody home"*) ;;
      *) echo "$prog did not report the end of file"; status=1 ;;
   esac
done
exit $status
