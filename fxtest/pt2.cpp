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
int main () {
  const ubyt4 frq = 48000, nFr = 64, secs = 30;
  static Plate p;  p.Init (frq);  p.Decay (127);  p.Damp (0);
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
}
