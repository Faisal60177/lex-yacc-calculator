#!/bin/bash
# Runs every line of tests.txt through ./calc and compares with expected.txt
cd "$(dirname "$0")"
[ -x ./calc ] || { echo "Build first: make"; exit 1; }
./calc < tests.txt > actual.txt
exec 3<tests.txt 4<expected.txt 5<actual.txt
n=0; pass=0
while IFS= read -r input <&3 && IFS= read -r want <&4; do
    IFS= read -r got <&5
    n=$((n+1))
    if [ "$got" == "$want" ]; then pass=$((pass+1));
    else echo "FAIL  [$input]  got: [$got]  expected: [$want]"; fi
done
echo "$pass / $n tests passed"
[ "$pass" -eq "$n" ]
