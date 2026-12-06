#!/bin/bash
# Lists boost headers included by each src/*.cpp (g++ -E -H) and flags those
# resolved from the system boost instead of BH. Adjust L and PATH as needed.
L="C:/Users/dwollsch/AppData/Local/R/win-library/4.6"
export PATH="/c/rtools45/x86_64-w64-mingw32.static.posix/bin:/c/rtools45/usr/bin:$PATH"
out=../inst/unused/boostscan; mkdir -p "$out"
cd "$(dirname "$0")/../../../src"
for f in *.cpp; do
 g++ -std=gnu++17 -E -H -P -DCGAL_HEADER_ONLY=1 -I"C:/Program Files/R/R-4.6.1/include" -I"$L/Rcpp/include" -I"$L/RcppEigen/include" -I"$L/BH/include" -I"$L/RcppCGAL/include" $f -o /dev/null 2> "../inst/unused/boostscan/${f%.cpp}.H.txt" &
done
wait
# analysis: for each file, rtools-only boost headers with parent/ancestor
cd ../inst/unused/boostscan
for f in *.H.txt; do awk -f ../scripts/an.awk $f 2>/dev/null | sed "s|$|\t${f%.H.txt}|"; done > ../scripts/all.tsv
cut -f1 ../scripts/all.tsv | sort -u > ../scripts/missing.txt
