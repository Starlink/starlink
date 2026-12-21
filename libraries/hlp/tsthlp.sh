#!/bin/sh
#+
#  Name:
#     tsthlp.sh

#  Purpose:
#     Automake test script for HLP.

#  Description:
#     Runs tsthlp, which reads help requests from standard input, on
#     the demonstration library. The session asks for one topic and
#     for a subtopic of another, returns to the command prompt with
#     empty lines, and ends with a period. The test checks that tsthlp
#     exits successfully and that the text of both topics was shown.

#  Exit Value:
#     Zero for success, otherwise failure.
#-

out=tsthlp.out
printf 'towels\n\nford_prefect description\n\n\n.\n' \
   | ./tsthlp demo.shl > $out 2>&1 || {
   cat $out
   echo "tsthlp failed" >&2
   exit 1
}

for text in 'most massively useful' 'not conspicuously tall'; do
   if grep "$text" $out > /dev/null; then
      :
   else
      cat $out
      echo "tsthlp did not show the text \"$text\"" >&2
      exit 1
   fi
done
exit 0
