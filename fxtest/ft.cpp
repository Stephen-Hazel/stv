#include <math.h>
#include <string.h>
#include <stdio.h>
typedef char WStr [32];
typedef unsigned char ubyte; typedef unsigned int ubyt4; typedef double real;
typedef float smp;
#define MemSet memset
#define MemCp  memcpy
#include "../synfx.h"
const ubyt4 FRQ = 48000, NFR = 64;
struct Old {                             // old LPF math, copied (Hz, not cents)
  smp res, gain, a1, a2, b1, b2, h1, h2;
  void Set (smp cut, smp r) {
    smp x = r/10.; if (x<0) x=0; if (x>96) x=96; x -= 3.01;
    res = pow (10., x/20.); gain = 1./sqrt (res);
    smp om = 2*M_PI*cut/FRQ, s = sin (om), c = cos (om), al = s/(2*res),
        i0 = 1/(1+al);
    a1 = -2*c*i0; a2 = (1-al)*i0; b1 = (1-c)*i0*gain; b2 = b1*.5;
  }
  smp Mix (smp s) { smp cn = s - a1*h1 - a2*h2, x = b1*h1 + b2*(cn+h2);
                    h2 = h1; h1 = cn; return x; }
};
double magOld (smp fc, smp r, smp f) { Old o; memset (&o,0,sizeof o); o.Set (fc, r);
  double pk=0; for (ubyt4 n=0;n<FRQ;n++){ smp y=o.Mix(sin(2*M_PI*f*n/FRQ)); if(n>FRQ/2&&fabs(y)>pk)pk=fabs(y);} return 20*log10(pk); }
double magNew (smp fc, smp r, smp f) { SVF v; v.Init ();
  v.Set (fc, pow (10., (96.*r/960. - 3.01)/20.), FRQ);
  double pk=0; for (ubyt4 n=0;n<FRQ;n++){ smp y=v.Mix(sin(2*M_PI*f*n/FRQ)); if(n>FRQ/2&&fabs(y)>pk)pk=fabs(y);} return 20*log10(pk); }
int main () {
  smp fc = 1000;  smp fs [] = {100, 500, 1000, 2000, 4000, 10000};
  smp rs [] = {0, 96, 192, 288};      // cB: CC17 0, ~13, ~25, ~38
  printf ("cutoff 1 kHz, level in dB at test freq:  old / new\n");
  for (smp r : rs) { printf ("res %3.0fcB:", r);
    for (smp f : fs) printf ("  %5.0fHz %6.1f/%6.1f", f, magOld (fc,r,f), magNew (fc,r,f));
    printf ("\n"); }
  // sweep: cutoff jumps every 64 smps 50 Hz <-> 20 kHz, max Q, noise in
  SVF v; v.Init (); double pk = 0; bool bad = false; unsigned rnd = 1;
  for (ubyt4 b = 0; b < FRQ*5/NFR; b++) {
    v.Set ((b & 1) ? 20000 : 50, 40, FRQ);
    for (ubyt4 i = 0; i < NFR; i++) { rnd = rnd*1103515245+12345;
      smp y = v.Mix ((smp)((rnd>>16)&0x7FFF)/16384. - 1.);
      if (!isfinite (y)) bad = true; if (fabs (y) > pk) pk = fabs (y); } }
  printf ("jump sweep max Q: finite=%s peak=%.2f\n", bad ? "NO" : "yes", pk);
}
