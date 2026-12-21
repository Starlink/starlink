#!/bin/sh
#+
#  Name:
#     shl_tests.sh

#  Purpose:
#     Automake test script for SHL.

#  Description:
#     Runs the SHL test programs, which read from standard input.
#     testhelp (an ADAM task) and ctesthelp run interactive help
#     sessions on the demonstration library, and are given a session
#     that asks for one topic and then leaves; each must exit
#     successfully and show the text of that topic. test_pager writes
#     paged text, and is given no input, which ends any paging prompt.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

work=shl_tests.dir
rm -rf $work
mkdir $work || exit 1
ADAM_USER=`pwd`/$work
export ADAM_USER

status=0
for prog in testhelp ctesthelp; do
   printf 'towels\n\n\n\n' | ./$prog > $work/$prog.log 2>&1
   result=$?
   if test $result -ne 0; then
      cat $work/$prog.log
      echo "shl_tests.sh: $prog failed with status $result" >&2
      status=1
   elif grep 'most massively useful' $work/$prog.log > /dev/null; then
      echo "PASS: $prog"
   else
      cat $work/$prog.log
      echo "shl_tests.sh: $prog did not show the requested topic" >&2
      status=1
   fi
done

./test_pager < /dev/null > $work/test_pager.log 2>&1
result=$?
if test $result -ne 0; then
   cat $work/test_pager.log
   echo "shl_tests.sh: test_pager failed with status $result" >&2
   status=1
else
   echo "PASS: test_pager"
fi
exit $status
