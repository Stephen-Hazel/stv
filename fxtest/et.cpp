// et.cpp - tests fer the newer engines:  eq, room/hall, gate, exciter,
//          dist, insert chains in FxProc
#include <math.h>
#include <string.h>
#include <stdio.h>
#include <time.h>
typedef unsigned char ubyte; typedef unsigned int ubyt4; typedef double real;
typedef float smp; typedef char WStr [32];
#define MemSet memset
#define MemCp  memcpy
#include "../synfx.h"
const ubyt4 FRQ = 48000, NFR = 64;
smp in [NFR], L [NFR], R [NFR];

template <class F> double sine (F &f, double hz, double amp, double secs,
                                double *outRms = 0)
{ double ei = 0, eo = 0;  ubyt4 n = 0;  bool ok = true;
  for (ubyt4 b = 0; b < FRQ*secs/NFR; b++) {
    memset (L,0,sizeof L); memset (R,0,sizeof R);
    for (ubyt4 i = 0; i < NFR; i++, n++) in [i] = amp * sin (2*M_PI*hz*n/FRQ);
    f.Mix (in, in, L, R, NFR);
    if (b > FRQ*secs/NFR/2)           // 2nd half - past the attack
      for (ubyt4 i = 0; i < NFR; i++) {
        if (!isfinite (L[i]) || !isfinite (R[i])) ok = false;
        ei += in[i]*in[i];  eo += L[i]*L[i]; } }
  if (outRms) *outRms = ok ? sqrt (eo / (FRQ*secs/2)) : -1;
  return ok ? 10*log10 (eo/ei) : 999;
}

template <class F> void imp (F &f, double secs, double *e, ubyt4 nw,
                             double wms, bool *ok)
{ ubyt4 n = 0;  *ok = true;  memset (e, 0, nw * sizeof (double));
  for (ubyt4 b = 0; b < FRQ*secs/NFR; b++) {
    memset (in,0,sizeof in); memset (L,0,sizeof L); memset (R,0,sizeof R);
    if (b == 0) in [0] = 1;
    f.Mix (in, in, L, R, NFR);
    for (ubyt4 i = 0; i < NFR; i++, n++) {
      if (!isfinite (L[i]) || !isfinite (R[i])) *ok = false;
      ubyt4 w = (ubyt4)(n * 1000. / FRQ / wms);
      if (w < nw) e [w] += L[i]*L[i] + R[i]*R[i]; } }
}

double t60 (double *e, ubyt4 nw, double wms)  // ms where energy is -60 dB
{ double mx = 0; ubyt4 w, pk = 0;
  for (w = 0; w < nw; w++) if (e[w] > mx) {mx = e[w]; pk = w;}
  for (w = pk; w < nw; w++) if (e[w] < mx * 1e-6) return w * wms;
  return -1;
}

double goertzel (smp *x, ubyt4 n, double hz)
{ double k = 2*cos (2*M_PI*hz/FRQ), s1 = 0, s2 = 0, s;
  for (ubyt4 i = 0; i < n; i++) {s = x[i] + k*s1 - s2; s2 = s1; s1 = s;}
  return (s1*s1 + s2*s2 - k*s1*s2) / (n*n/4.);
}

int main () {
  // ---- EQ
  { static EQ q; q.Init (FRQ);
    printf ("eq flat  100Hz %+.4f dB  8k %+.4f dB  (both 0)\n",
            sine (q, 100, .5, .5), sine (q, 8000, .5, .5));
    q.LoF (127); q.LoG (127);
    printf ("eq lo 1k +12:  100Hz %+.2f dB (~+12)  8k %+.2f dB (~0)\n",
            sine (q, 100, .5, .5), sine (q, 8000, .5, .5));
    q.LoG (64); q.HiF (0); q.HiG (0);
    printf ("eq hi 1k -12:  100Hz %+.2f dB (~0)  8k %+.2f dB (~-12)\n",
            sine (q, 100, .5, .5), sine (q, 8000, .5, .5));
    q.HiF (127); q.HiG (0); q.Wet (64);
    printf ("eq hi 16k -12 lvl 64: 1k %+.2f dB (~-6)\n", sine (q, 1000, .5, .5)); }

  // ---- room / hall
  { static FDN r; r.Init (FRQ); double e [400]; bool ok; ubyt4 bad = 0;
    for (ubyte h = 0; h < 2; h++) for (ubyte v = 0; v < 128; v += 32) {
      r.Hall (h); r.Decay (v); r.Wipe ();
      imp (r, 14, e, 400, 50, &ok);
      printf ("%s decay %3d: rt60 %6.0f ms  set %5.0f  ok=%d\n", h?"hall":"room",
              v, t60 (e, 400, 50), (0.15 + (v/127.)*(v/127.)*11.85)*1000, ok); }
    r.Decay (127); r.Damp (0);
    for (ubyte z = 0; z < 128; z += 63) {r.Size (z); r.Wipe ();
      imp (r, 2, e, 40, 50, &ok); if (!ok) bad++;}
    printf ("room/hall all sizes w max decay, no damp: finite=%d\n", bad == 0); }

  // ---- gate
  { static GateRv g; g.Init (FRQ); double e [40]; bool ok;
    g.Decay (40); g.Wipe ();        // 30 + 160 = 190 ms
    for (ubyte sh = 0; sh < 3; sh++) {
      g.Shape (sh); g.Wipe (); imp (g, 1, e, 40, 25, &ok);
      double in_ = 0, out = 0;
      for (int w = 0; w < 8; w++) in_ += e[w];
      for (int w = 10; w < 40; w++) out += e[w];
      printf ("gate%d 0-200ms %.3f  after 250ms %.3g (must be ~0)  early %.3f late %.3f ok=%d\n",
              sh+1, in_, out, e[1], e[6], ok); } }

  // ---- exciter
  { static Exciter x; x.Init (FRQ);
    printf ("exciter 200Hz %+.3f dB (~0)  ", sine (x, 200, .5, .5));
    x.Amt (127);
    printf ("8k amt 127 %+.2f dB (> 0)\n", sine (x, 8000, .5, .5)); }

  // ---- dist
  { static Dist d; d.Init (FRQ); double rms;
    for (ubyte v = 0; v < 128; v += 42) {
      d.Amt (v); d.Wipe ();
      double g = sine (d, 220, .3, 1, &rms);
      printf ("dist amt %3d: 220Hz gain %+.1f dB  out rms %.3f\n", v, g, rms); }
    // aliasing: 3.1k sine at high drive.  energy NOT at harmonics
    d.Amt (127); d.ToneV (127); d.Wipe ();
    static smp out [FRQ];  ubyt4 n = 0;
    for (ubyt4 b = 0; b < FRQ*2/NFR; b++) {
      memset (L,0,sizeof L); memset (R,0,sizeof R);
      for (ubyt4 i = 0; i < NFR; i++) in [i] = .3 * sin (2*M_PI*3100.*(n+i)/FRQ);
      d.Mix (in, in, L, R, NFR);
      for (ubyt4 i = 0; i < NFR; i++, n++)  if (n >= FRQ) out [n-FRQ] = L [i]; }
    double tot = 0, har = 0;
    for (ubyt4 i = 0; i < FRQ; i++) tot += out[i]*out[i] / FRQ * 2;
    har += goertzel (out, FRQ, 0.) / 2;
    for (int k = 1; k * 3100 < 24000; k++) har += goertzel (out, FRQ, k*3100.);
    printf ("dist 3.1k max drive: non-harmonic (alias) energy %.1f dB below total\n",
            10*log10 (tot / fabs (tot - har + 1e-30)));
    d.Amt (60); d.Wipe ();
    printf ("dist silence in: ");
    double e [4]; bool ok; imp (d, 0.5, e, 4, 100, &ok);
    printf ("finite=%d  energy after the click %.3g\n", ok, e[2]+e[3]); }

  // ---- FxProc insert chains
  { static FxProc f, g; static Plate p; f.Init (FRQ, NFR); p.Init (FRQ);
    f.Pick (FX_PLT, FX_EQ, 0);        // plate > flat eq == bare plate
    double d = 0; smp L2 [NFR], R2 [NFR];
    for (ubyt4 b = 0; b < FRQ*2/NFR; b++) {
      memset (in,0,sizeof in); memset (L,0,sizeof L); memset (R,0,sizeof R);
      memset (L2,0,sizeof L2); memset (R2,0,sizeof R2);
      if (b == 0) in [0] = 1;
      f.Mix (in, in, L, R); p.Mix (in, in, L2, R2, NFR);
      for (ubyt4 i = 0; i < NFR; i++) d += fabs (L[i]-L2[i]) + fabs (R[i]-R2[i]); }
    printf ("Plate>flat EQ vs bare Plate: total diff %.3g (tiny)\n", d);
    // dist>delay keeps the dist:  first 100 ms (b4 any echo) same as dist
    { static FxProc h, k;  h.Init (FRQ, NFR);  k.Init (FRQ, NFR);
      h.Pick (FX_DS, FX_DLY, 0);  k.Pick (FX_DS, FX_NONE, 0);
      h.Set (FP_DTIML, 20); h.Set (FP_DTIMR, 20);   // 300 ms echo
      double dd = 0, ee = 0;  ubyt4 n = 0;
      for (ubyt4 b = 0; b < FRQ/10/NFR; b++) {
        smp L2 [NFR], R2 [NFR];
        memset (L,0,sizeof L); memset (R,0,sizeof R);
        memset (L2,0,sizeof L2); memset (R2,0,sizeof R2);
        for (ubyt4 i = 0; i < NFR; i++, n++) in [i] = .3*sin (2*M_PI*220.*n/FRQ);
        h.Mix (in, in, L, R);  k.Mix (in, in, L2, R2);
        for (ubyt4 i = 0; i < NFR; i++) {dd += fabs (L[i]-L2[i]); ee += fabs (L2[i]);} }
      printf ("Dist>Dly first 100ms vs Dist alone: diff %.3g of %.3g\n", dd, ee); }
    // speed: each engine, x realtime
    ubyte fx [] = {FX_PLT, FX_CHO, FX_DLY, FX_EQ, FX_XC, FX_DS};
    const char *nm [] = {"plate", "chorus", "delay", "eq", "exciter", "dist"};
    g.Init (FRQ, NFR);
    for (int k = 0; k < 8; k++) {
      ubyte t = (k < 6) ? fx [k] : FX_PLT;
      g.Pick (t, FX_NONE, 0);
      if (k == 6) g.Set (FP_RTYP, 2); if (k == 7) g.Set (FP_RTYP, 3);
      clock_t c0 = clock ();
      for (ubyt4 b = 0; b < FRQ*10/NFR; b++) {
        for (ubyt4 i = 0; i < NFR; i++) in [i] = (b & 1) ? .1 : -.1;
        memset (L,0,sizeof L); memset (R,0,sizeof R); g.Mix (in, in, L, R); }
      double s = (double)(clock () - c0) / CLOCKS_PER_SEC;
      printf ("speed %-8s %6.0fx realtime\n", k == 6 ? "hall" : k == 7 ? "gate" : nm[k], 10 / s);
      if (k == 7) g.Set (FP_RTYP, 0); }
  }

  // ---- FxChn insert chains (in place on the channel buf)
  { static FxChn a, b, c;  a.Init (FRQ, NFR);  b.Init (FRQ, NFR);
    c.Init (FRQ, NFR);
    double dE = 0, dM = 0, d0 = 0, dP = 0, e = 0;  ubyt4 n = 0;
    smp t [NFR];
    // empty chain:  passes thru
    for (ubyt4 i = 0; i < NFR; i++) a._bL [i] = a._bR [i] = .3*sin (i*.1);
    memcpy (t, a._bL, sizeof t);  a.Feed ();  a.Mix (127);
    for (ubyt4 i = 0; i < NFR; i++) dP += fabs (a._bL [i] - t [i]);
    // dist>delay vs dist alone (b4 the echo), mix 0 = dry, mix 64 = half
    a.Pick (FX_DS, FX_DLY, FX_NONE);  a.Set (FP_DTIML, 20);
    a.Set (FP_DTIMR, 20);             // 300 ms echo
    b.Pick (FX_DS, FX_NONE, FX_NONE);
    c.Pick (FX_DS, FX_NONE, FX_NONE);
    for (ubyt4 k = 0; k < FRQ/10/NFR; k++) {
      for (ubyt4 i = 0; i < NFR; i++, n++)
        t [i] = a._bL [i] = a._bR [i] = b._bL [i] = b._bR [i] =
                c._bL [i] = c._bR [i] = .3*sin (2*M_PI*220.*n/FRQ);
      a.Feed ();  b.Feed ();  c.Feed ();
      a.Mix (127);  b.Mix (127);  c.Mix (64);
      for (ubyt4 i = 0; i < NFR; i++) {
        dE += fabs (a._bL [i] - b._bL [i]);  e += fabs (b._bL [i]);
        dM += fabs (c._bL [i] - ((1-64/127.)*t [i] + 64/127.*b._bL [i]));
      } }
    c.Pick (FX_DS, FX_NONE, FX_NONE);
    for (ubyt4 i = 0; i < NFR; i++) t [i] = c._bL [i] = c._bR [i] = .2;
    c.Feed ();  c.Mix (0);
    for (ubyt4 i = 0; i < NFR; i++) d0 += fabs (c._bL [i] - t [i]);
    printf ("FxChn empty passthru diff %.3g (0)\n", dP);
    printf ("FxChn Dist>Dly first 100ms vs Dist: diff %.3g of %.3g\n",
            dE, e);
    printf ("FxChn mix 64 vs half dry + half dist: diff %.3g (tiny)\n",
            dM);
    printf ("FxChn mix 0 vs dry: diff %.3g (0)\n", d0);
    // speed:  3 slot chain
    a.Pick (FX_DS, FX_CHO, FX_EQ);
    clock_t c0 = clock ();
    for (ubyt4 k = 0; k < FRQ*10/NFR; k++) {
      for (ubyt4 i = 0; i < NFR; i++) a._bL [i] = a._bR [i] = (k&1) ? .1 : -.1;
      a.Feed ();  a.Mix (127); }
    double sec = (double)(clock () - c0) / CLOCKS_PER_SEC;
    printf ("speed chain Dist>Cho>EQ %6.0fx realtime\n", 10 / sec);
    a.Quit ();  b.Quit ();  c.Quit (); }

  // ---- FxChn idle skip:  feed 0.5 s of 220 Hz, then nothing.  a skips,
  //      b never does (fed every buf w 0s).  same out till a idles?
  { static FxChn a, b;  a.Init (FRQ, NFR);  b.Init (FRQ, NFR);
    struct {const char *nm; ubyte s1, s2, rt;} t [] = {
      {"Lead (dist>delay)", FX_DS, FX_DLY, 0}, {"hall", FX_PLT, FX_NONE, 2},
      {"gate1", FX_PLT, FX_NONE, 3}, {"eq", FX_EQ, FX_NONE, 0}};
    for (auto &e : t) {
      a.Pick (FX_NONE, FX_NONE, FX_NONE);  b.Pick (FX_NONE, FX_NONE, FX_NONE);
      a.Pick (e.s1, e.s2, FX_NONE);  b.Pick (e.s1, e.s2, FX_NONE);
      if (e.s1 == FX_PLT) {a.Set (FP_RTYP, e.rt);  b.Set (FP_RTYP, e.rt);}
      if (e.s2 == FX_DLY) {a.Set (FP_DTIML, 24);  a.Set (FP_DTIMR, 25);
                           a.Set (FP_DFB, 35);    b.Set (FP_DTIML, 24);
                           b.Set (FP_DTIMR, 25);  b.Set (FP_DFB, 35);}
      double diff = 0, lost = 0;  ubyt4 n = 0, idleAt = 0;
      for (ubyt4 k = 0; k < FRQ*20/NFR; k++) {     // 20 s
        bool feed = n < FRQ/2;
        for (ubyt4 i = 0; i < NFR; i++, n++)
          a._bL [i] = a._bR [i] = b._bL [i] = b._bR [i] =
            feed ? .3*sin (2*M_PI*220.*n/FRQ) : 0;
        if (feed) a.Feed ();
        b.Feed ();
        bool ran = a.Mix (127);  b.Mix (127);
        if ((! ran) && (! idleAt)) idleAt = n - NFR;
        for (ubyt4 i = 0; i < NFR; i++) {
          if (ran) diff += fabs (a._bL [i] - b._bL [i]);
          else     lost = fmax (lost, fabs (b._bL [i])); } }
      printf ("idle %-18s idles at %5.0f ms  ran diff %.3g  "
              "max out missed after %.2g (< 1e-5)  %s\n",
              e.nm, idleAt * 1000. / FRQ, diff, lost,
              (idleAt && diff == 0 && lost < 1e-5) ? "ok" : "FAIL"); }
    // fed again after idle:  1st buf same as a fresh never-idle chain
    a.Pick (FX_NONE, FX_NONE, FX_NONE);  b.Pick (FX_NONE, FX_NONE, FX_NONE);
    a.Pick (FX_DS, FX_NONE, FX_NONE);    b.Pick (FX_DS, FX_NONE, FX_NONE);
    for (ubyt4 k = 0; k < FRQ/NFR; k++) {          // a idles (1 s of 0s)
      memset (a._bL, 0, NFR*sizeof (smp));  memset (a._bR, 0, NFR*sizeof (smp));
      a.Mix (127); }
    double d1 = 0;
    for (ubyt4 i = 0; i < NFR; i++)
      a._bL [i] = a._bR [i] = b._bL [i] = b._bR [i] = .3*sin (i*.1);
    a.Feed ();  b.Feed ();
    bool r1 = a.Mix (127);  b.Mix (127);
    for (ubyt4 i = 0; i < NFR; i++) d1 += fabs (a._bL [i] - b._bL [i]);
    printf ("idle refed:  ran=%d 1st buf diff vs fresh %.3g  %s\n", r1, d1,
            (r1 && d1 < 1e-6) ? "ok" : "FAIL");
    // speed:  idle chain
    a.Pick (FX_DS, FX_CHO, FX_EQ);
    clock_t c0 = clock ();
    for (ubyt4 k = 0; k < FRQ*100/NFR; k++)  a.Mix (127);
    double sec = (double)(clock () - c0) / CLOCKS_PER_SEC + 1e-9;
    printf ("speed idle chain %.0fx realtime\n", 100 / sec);
    a.Quit ();  b.Quit (); }
}
