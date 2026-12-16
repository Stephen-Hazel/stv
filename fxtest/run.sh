#!/bin/sh
# run.sh - build n run the synfx.h test harnesses in the KDE SDK
#          (host has no g++)   ./run.sh  or  ./run.sh xt
#  pt,pt2 plate decay/cpu   ct chorus   ft svf vs old lpf
#  dt delay echo times      xt FxProc routing
#  et eq, room/hall, gate, exciter, dist, insert chains, speed
#  st stereo in:  L stays L, R stays R, wipe, long silence
#  dec.py decodes DPM V3 factory sysex:  python3 dec.py Pgm0.sx
cd "$(dirname "$0")" && D="$(dirname "$PWD")"
T="${*:-pt pt2 ct ft dt xt et st}"
flatpak run --filesystem="$D" --command=sh org.kde.Sdk//6.11 -c "cd $PWD;
for t in $T; do
   echo \"== \$t\"
   g++ -O2 -o /tmp/fx_\$t \$t.cpp && /tmp/fx_\$t
done"
