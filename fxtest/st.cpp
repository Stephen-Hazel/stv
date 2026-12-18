// st.cpp - stereo in tests:  hard L in => L heavy out (n mirror fer R),
//          Wipe clears both sides, long silence stays finite n tiny
#include <math.h>
#include <string.h>
#include <stdio.h>
typedef unsigned char ubyte; typedef unsigned int ubyt4; typedef double real;
typedef float smp; typedef char WStr [32];
#define MemSet memset
#define MemCp  memcpy
#include "../synfx.h"
const ubyt4 FRQ = 48000, NFR = 64;
smp z [NFR], x [NFR], L [NFR], R [NFR];

// impulse (or 220 Hz burst fer inserts) into L or R only.
// energy of L,R out over the first ms milliseconds
void go (FxProc &f, bool right, bool tone, double ms, double *eL, double *eR,
         bool *ok)
{ ubyt4 n = 0;  *eL = *eR = 0;  *ok = true;
  for (ubyt4 b = 0; b < FRQ*ms/1000/NFR; b++) {
    memset (x,0,sizeof x); memset (L,0,sizeof L); memset (R,0,sizeof R);
    for (ubyt4 i = 0; i < NFR; i++)
      x [i] = tone ? ((n+i < FRQ/10) ? .3*sin (2*M_PI*220.*(n+i)/FRQ) : 0)
                   : ((n+i == 0) ? 1 : 0);
    if (right) f.Mix (z, x, L, R);  else f.Mix (x, z, L, R);
    for (ubyt4 i = 0; i < NFR; i++, n++) {
      if (!isfinite (L[i]) || !isfinite (R[i])) *ok = false;
      *eL += L[i]*L[i];  *eR += R[i]*R[i]; } }
}

int main () {
  struct {const char *nm; ubyte fx, rt; double ms; bool ins;} t [] = {
    {"plate",   FX_PLT, 0, 50, 0}, {"room",    FX_PLT, 1, 50, 0},
    {"hall",    FX_PLT, 2, 150, 0}, {"gate1",   FX_PLT, 3, 50, 0},
    {"gate2",   FX_PLT, 4, 50, 0}, {"gate3",   FX_PLT, 5, 50, 0},
    {"chorus",  FX_CHO, 0, 50, 0}, {"delay",   FX_DLY, 0, 500, 0},
    {"eq",      FX_EQ,  0, 200, 1}, {"exciter", FX_XC,  0, 200, 1},
    {"dist",    FX_DS,  0, 200, 1}
  };
  static FxProc f;  f.Init (FRQ, NFR);
  int bad = 0;
  for (auto &e : t) {
    double lL, lR, rL, rR;  bool ok1, ok2;
    f.Pick (e.fx, FX_NONE, 0);  f.Set (FP_RTYP, e.rt);
    f.Pick (FX_NONE, FX_NONE, 0);  f.Pick (e.fx, FX_NONE, 0);   // wipe
    go (f, false, e.ins, e.ms, &lL, &lR, &ok1);
    f.Pick (FX_NONE, FX_NONE, 0);  f.Pick (e.fx, FX_NONE, 0);
    go (f, true,  e.ins, e.ms, &rL, &rR, &ok2);
    double dl = 10*log10 ((lL+1e-30)/(lR+1e-30)),
           dr = 10*log10 ((rR+1e-30)/(rL+1e-30));
    // inserts, chorus, delay: other side silent.  reverbs: lean > 3 dB
    bool pass = ok1 && ok2 && (e.ins || e.fx == FX_CHO || e.fx == FX_DLY
                               ? (dl > 60 && dr > 60) : (dl > 3 && dr > 3));
    if (! pass) bad++;
    printf ("%-8s first %3.0f ms:  L in => L %+6.1f dB over R   "
            "R in => R %+6.1f dB over L  %s\n",
            e.nm, e.ms, dl, dr, pass ? "ok" : "FAIL");
  }
  // series chains keep sides apart too
  { double lL, lR, rL, rR;  bool ok1, ok2;
    f.Pick (FX_DS, FX_DLY, 0);  f.Set (FP_DTIML, 10);  f.Set (FP_DTIMR, 10);
    go (f, false, true, 500, &lL, &lR, &ok1);
    f.Pick (FX_NONE, FX_NONE, 0);  f.Pick (FX_DS, FX_DLY, 0);
    go (f, true, true, 500, &rL, &rR, &ok2);
    bool pass = ok1 && ok2 && lR < lL * 1e-6 && rL < rR * 1e-6;
    if (! pass) bad++;
    printf ("Dist>Dly L in: R energy %.2g of %.2g   R in: L %.2g of %.2g  %s\n",
            lR, lL, rL, rR, pass ? "ok" : "FAIL"); }
  // Wipe clears both sides:  ring a hall, re-pick, silence must be silent
  { double eL, eR;  bool ok;
    f.Pick (FX_PLT, FX_NONE, 0);  f.Set (FP_RTYP, 2);  f.Set (FP_TIME, 127);
    go (f, false, false, 300, &eL, &eR, &ok);
    go (f, true,  false, 300, &eL, &eR, &ok);
    f.Pick (FX_NONE, FX_NONE, 0);  f.Pick (FX_PLT, FX_NONE, 0);
    ubyt4 n = 0;  eL = eR = 0;
    for (ubyt4 b = 0; b < FRQ/NFR; b++, n++) {
      memset (L,0,sizeof L); memset (R,0,sizeof R);  f.Mix (z, z, L, R);
      for (ubyt4 i = 0; i < NFR; i++) {eL += L[i]*L[i]; eR += R[i]*R[i];} }
    bool pass = eL < 1e-20 && eR < 1e-20;
    if (! pass) bad++;
    printf ("wipe:  energy after re-pick L %.2g R %.2g  %s\n", eL, eR,
            pass ? "ok" : "FAIL"); }
  // 60 s silence after a hit on each side, every reverb:  finite n tiny
  { double eL, eR;  bool ok, okAll = true;  double last = 0;
    for (ubyte rt = 0; rt < 6; rt++) {
      f.Pick (FX_NONE, FX_NONE, 0);  f.Pick (FX_PLT, FX_CHO, 1);
      f.Set (FP_RTYP, rt);  f.Set (FP_TIME, 90);
      go (f, false, false, 1, &eL, &eR, &ok);   okAll &= ok;
      go (f, true,  false, 1, &eL, &eR, &ok);   okAll &= ok;
      for (ubyt4 b = 0; b < FRQ*60/NFR; b++) {
        memset (L,0,sizeof L); memset (R,0,sizeof R);  f.Mix (z, z, L, R);
        for (ubyt4 i = 0; i < NFR; i++)
          if (!isfinite (L[i]) || !isfinite (R[i])) okAll = false;
        if (b == FRQ*60/NFR - 1)
          for (ubyt4 i = 0; i < NFR; i++)
            if (fabs (L[i]) + fabs (R[i]) > last)
              last = fabs (L[i]) + fabs (R[i]); } }
    bool pass = okAll && last < 1e-6;
    if (! pass) bad++;
    printf ("60 s silence, all reverbs + chorus:  finite=%d  last %.2g  %s\n",
            okAll, last, pass ? "ok" : "FAIL"); }
  printf ("%s\n", bad ? "SOME FAILED" : "all ok");
  f.Quit ();
}
