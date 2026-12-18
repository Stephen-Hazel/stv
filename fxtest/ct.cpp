#include <math.h>
#include <string.h>
#include <stdio.h>
#include <time.h>
typedef char WStr [32];
typedef unsigned char ubyte; typedef unsigned int ubyt4; typedef double real;
typedef float smp;
#define MemSet memset
#define MemCp  memcpy
#include "../synfx.h"
void run (ubyt4 frq, ubyte dly, ubyte rate, ubyte dep, ubyte fb, const char *nm)
{ const ubyt4 nFr = 64, secs = 10;
  static Chorus c;  c.Init (frq);
  c.Dly (dly); c.Rate (rate); c.Depth (dep); c.FdBk (fb);
  smp in [nFr], L [nFr], R [nFr];
  double pk = 0, pkTail = 0, sumLR = 0, sumL2 = 0, sumR2 = 0; bool bad = false;
  ubyt4 n = 0;  clock_t c0 = clock ();
  for (ubyt4 b = 0; b < frq*secs/nFr; b++) {
    memset (L, 0, sizeof L); memset (R, 0, sizeof R);
    for (ubyt4 i = 0; i < nFr; i++)       // 440 Hz for 5 sec, then silence
      in [i] = (n+i < frq*5) ? 0.5 * sin (2*M_PI*440*(n+i)/frq) : 0;
    c.Mix (in, in, L, R, nFr);
    for (ubyt4 i = 0; i < nFr; i++, n++) {
      if (!isfinite (L[i]) || !isfinite (R[i])) bad = true;
      double a = fabs (L[i]) > fabs (R[i]) ? fabs (L[i]) : fabs (R[i]);
      if (n < frq*5) { if (a > pk) pk = a;
                       double dL=in[i]+L[i], dR=in[i]+R[i]; sumLR += dL*dR; sumL2 += dL*dL; sumR2 += dR*dR; }
      else if (n > frq*6 && a > pkTail) pkTail = a;
    }
  }
  double cpu = (double)(clock () - c0) / CLOCKS_PER_SEC;
  printf ("%-22s %5u Hz finite=%s peak=%.2f tail1s+=%.1e L/R corr=%.2f cpu=%.2f%%\n",
          nm, frq, bad ? "NO" : "yes", pk, pkTail,
          sumLR / sqrt (sumL2*sumR2), cpu/secs*100);
  c.Quit ();
}
int main () {
  run (48000, 35,   9,  25,   0, "defaults");
  run (44100, 35,   9,  25,   0, "defaults");
  run (48000,   0, 127, 127, 127, "min dly, max all");
  run (48000, 127, 127, 127, 127, "max everything");
  run (44100, 127, 127, 127, 127, "max everything");
}
