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

double Tone (double hz)                // tail rms after 1 s of a sine
{ const ubyt4 frq = 48000, nFr = 64;
  static Plate p;
  smp   in [nFr], L [nFr], R [nFr];
  double sum = 0, ph = 0;
  ubyt4 n = 0, b, i;
   p.Init (frq);
   for (b = 0;  b < frq*2/nFr;  b++) {
      memset (L, 0, sizeof L);   memset (R, 0, sizeof R);
      for (i = 0;  i < nFr;  i++, n++) {
         in [i] = (n < frq) ? 0.5 * sin (ph) : 0.;
         ph += 2. * M_PI * hz / frq;
      }
      p.Mix (in, in, L, R, nFr);
      for (i = 0;  i < nFr;  i++)      // tail .2 - .7 s after tone stops
         if ((n-nFr+i >= frq*12/10) && (n-nFr+i < frq*17/10))
            sum += L [i]*L [i] + R [i]*R [i];
   }
   p.Quit ();
   return 10*log10 (sum / (frq/2*2) + 1e-30);
}

int main () {
  const ubyt4 frq = 48000, nFr = 64, secs = 8;
  static Plate p;  p.Init (frq);
  smp in [nFr], L [nFr], R [nFr];
  FILE *f = fopen ("plate.raw", "wb");
  double pk [secs] = {0}, dc = 0; bool bad = false; ubyt4 n = 0;
  clock_t c0 = clock ();
  for (ubyt4 b = 0; b < frq*secs/nFr; b++) {
    memset (in, 0, sizeof in); memset (L, 0, sizeof L); memset (R, 0, sizeof R);
    if (b == 0) in [0] = 1.f;
    p.Mix (in, in, L, R, nFr);
    for (ubyt4 i = 0; i < nFr; i++, n++) {
      if (!isfinite (L[i]) || !isfinite (R[i])) bad = true;
      double a = fabs (L[i]) > fabs (R[i]) ? fabs (L[i]) : fabs (R[i]);
      if (a > pk [n/frq]) pk [n/frq] = a;
      if (n > frq*7) dc += L[i];
      short o [2] = {(short)(L[i]*20000), (short)(R[i]*20000)};
      fwrite (o, 2, 2, f);
    }
  }
  double cpu = (double)(clock () - c0) / CLOCKS_PER_SEC;
  fclose (f);
  printf ("finite=%s  cpu=%.3fs for %us audio (%.2f%% of realtime)\n",
          bad ? "NO" : "yes", cpu, secs, cpu/secs*100);
  for (ubyt4 s = 0; s < secs; s++) printf ("sec %u peak %.2e (%.0f dB)\n", s, pk[s], 20*log10 (pk[s]+1e-30));
  printf ("last sec mean %.2e\n", dc/frq);
  p.Quit ();
  double hz [] = {50, 150, 1000, 7000, 12000}, r = Tone (1000);
  printf ("tail level vs 1 kHz:");
  for (double h : hz)  printf ("  %gHz %+.1f dB", h, Tone (h) - r);
  printf ("\n");
}
