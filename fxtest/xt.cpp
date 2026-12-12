#include <math.h>
#include <string.h>
#include <stdio.h>
typedef unsigned char ubyte; typedef unsigned int ubyt4; typedef double real;
typedef float smp; typedef char WStr [32];
#define MemSet memset
#include "../synfx.h"
const ubyt4 FRQ = 48000, NFR = 64;
// run impulse for secs, return energy of L,R in window [t0,t1) ms
struct Res { double eL, eR, eLwin, eRwin; bool ok; };
Res go (FxProc &f, double t0, double t1, ubyt4 secs = 3)
{ smp in [NFR], L [NFR], R [NFR];  Res r = {0,0,0,0,true};
  for (ubyt4 b = 0, n = 0; b < FRQ*secs/NFR; b++) {
    memset (in,0,sizeof in); memset (L,0,sizeof L); memset (R,0,sizeof R);
    if (b == 0) in [0] = 1;
    f.Mix (in, L, R);
    for (ubyt4 i = 0; i < NFR; i++, n++) {
      if (!isfinite (L[i]) || !isfinite (R[i])) r.ok = false;
      r.eL += L[i]*L[i]; r.eR += R[i]*R[i];
      double ms = n*1000./FRQ;
      if (ms >= t0 && ms < t1) { r.eLwin += L[i]*L[i]; r.eRwin += R[i]*R[i]; } } }
  return r;
}
int main () {
  static FxProc f; f.Init (FRQ, NFR);
  static Plate p;  p.Init (FRQ);
  // 1. ser plate only == bare Plate
  f.Pick (FX_PLT, FX_NONE, 0);
  { smp in [NFR], L1 [NFR], R1 [NFR], L2 [NFR], R2 [NFR]; double d = 0;
    for (ubyt4 b = 0; b < FRQ*2/NFR; b++) {
      memset (in,0,sizeof in); memset (L1,0,sizeof L1); memset (R1,0,sizeof R1);
      memset (L2,0,sizeof L2); memset (R2,0,sizeof R2);
      if (b == 0) in [0] = 1;
      f.Mix (in, L1, R1); p.Mix (in, L2, R2, NFR);
      for (ubyt4 i = 0; i < NFR; i++) d += fabs (L1[i]-L2[i]) + fabs (R1[i]-R2[i]); }
    printf ("1 ser plate-only vs bare Plate: total diff %.3g\n", d); }
  // 2. dual: A = delay (300 ms), B = none -> echo only in L
  f.Pick (FX_DLY, FX_NONE, 2);
  { Res r = go (f, 290, 320); printf ("2 dual dly|none: L win %.3f R win %.3f (R must be 0) ok=%d\n", r.eLwin, r.eRwin, r.ok); }
  f.Pick (FX_NONE, FX_DLY, 2);
  { Res r = go (f, 290, 320); printf ("  dual none|dly: L win %.3f R win %.3f (L must be 0) ok=%d\n", r.eLwin, r.eRwin, r.ok); }
  // 3. ser dly>plate: reverb energy after the echo (window 320-600ms) vs par
  f.Set (FX_DFB, 0);
  f.Pick (FX_DLY, FX_PLT, 0); Res s = go (f, 400, 700);
  f.Pick (FX_DLY, FX_PLT, 1); Res q = go (f, 400, 700);
  printf ("3 window 400-700ms energy: ser %.4f  par %.4f  (ser > par: echo got reverb) ok=%d%d\n",
          s.eLwin + s.eRwin, q.eLwin + q.eRwin, s.ok, q.ok);
  // 4. levels: fx1Lvl 0 -> silent
  f.Set (FX_LVL1, 0); Res z = go (f, 0, 3000);
  printf ("4 level 0 energy %.3g\n", z.eL + z.eR);
  f.Set (FX_LVL1, 127);
  // 5. preset load w all fx, route via Set, none/none skip
  FxPre pr = {"t", FX_CHO, FX_PLT, 1, 3, {FX_CRATE, FX_TIME, FX_RTE1}, {20, 100, 127}};
  f.Load (&pr); Res c = go (f, 0, 3000);
  printf ("5 preset cho+plate then rte cc 127 -> route %s ok=%d energy %.3f\n",
          "dual", c.ok, c.eL + c.eR);
  f.Pick (FX_NONE, FX_NONE, 0); Res n = go (f, 0, 1000);
  printf ("6 none/none energy %.3g\n", n.eL + n.eR);
  f.Quit (); p.Quit ();
}
