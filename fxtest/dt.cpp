#include <math.h>
#include <string.h>
#include <stdio.h>
typedef char WStr [32];
typedef unsigned char ubyte; typedef unsigned int ubyt4; typedef double real;
typedef float smp;
#define MemSet memset
#define MemCp  memcpy
#include "../synfx.h"
void run (ubyt4 frq, ubyte tl, ubyte tr, ubyte fb, ubyte wet, ubyt4 secs)
{ const ubyt4 nFr = 64;
  static Delay d;  d.Init (frq);  d.Time (0, tl); d.Time (1, tr); d.FdBk (fb); d.Wet (wet);
  smp in [nFr], L [nFr], R [nFr];
  bool bad = false; double pkL = 0, last = 0, fbk = 0;  int nEcho = 0;
  printf ("%u Hz  timeL=%u (%u ms) timeR=%u fb=%u wet=%u\n", frq, tl, tl*15, tr, fb, wet);
  for (ubyt4 b = 0, n = 0; b < frq*secs/nFr; b++) {
    memset (in, 0, sizeof in); memset (L, 0, sizeof L); memset (R, 0, sizeof R);
    if (b == 0) in [0] = 1.f;
    d.Mix (in, in, L, R, nFr);
    for (ubyt4 i = 0; i < nFr; i++, n++) {
      if (!isfinite (L[i]) || !isfinite (R[i]) || !isfinite (in[i])) bad = true;
      if (fabs (L[i]) > 1e-4 && nEcho < 4 && n > last + 10) {     // echo onsets L
        // energy of this echo = sum of next 200 smps would be nicer; peak ok
        printf ("  L echo at %7.1f ms  peak %.3f\n", n*1000./frq, fabs (L[i]));
        last = n; nEcho++; }
      if (n > frq*(secs-1) && fabs (L[i]) > pkL) pkL = fabs (L[i]);
      fbk += fabs (in[i]);
    }
  }
  printf ("  finite=%s  last-sec peak L=%.1e  sent-to-plate sum=%.2f\n", bad?"NO":"yes", pkL, fbk);
}
int main () {
  run (48000, 20, 30, 40, 127, 5);
  run (44100, 20, 30, 40, 127, 5);
  run (48000, 127, 127, 127, 127, 60);
  run (48000, 0, 0, 127, 127, 5);      // 1 smp delay, max fb: flutter, must stay stable
}
