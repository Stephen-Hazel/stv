// synfx.h - effects fer syn
//    Plate  - Jon Dattorro's plate reverb from his paper
//             "Effect Design Part 1"  (J. Audio Eng. Soc., 1997)
//    Chorus - stereo, 2 wobbly taps off 1 delay line
//    Delay  - stereo echo, darker each repeat
//    FxProc - DPM style fx processor:  2 slots of the above, routed
//             series or parallel.  presets from device/syn/fx.txt
//    SVF    - per voice lowpass filter (Andy Simper / Cytomic)
//    (fx sends:  Voice::Mix adds into Syn _fxIn1,2;  Syn::Render runs
//     _fx [0] on _fxIn1 n _fx [1] on _fxIn2)

#pragma once

// CC map fer fx - made up - remap em here (n in ccout.txt)
// 99-127 are fx settings (minus 120,121,123 - snd/ctl/note off).
// Syn::Put sends em to both FxProcs - see FxSet ()
const ubyte FX_SEND1 =  91,            // per channel: send to fx1
            FX_SEND2 =  93,            // per channel: send to fx2
            FX_PRE1  =  94,            // global: fx1 preset # (fx.txt line)
            FX_PRE2  =  95,            // global: fx2 preset #
            FX_RTE1  =  96,            // global: fx1 route ser/par
            FX_LVL1  =  97,            // global: fx1 level
            FX_LVL2  =  98,            // global: fx2 level
            FX_RTYP  =  99,            // global: reverb type (later)
            FX_RSIZ  = 100,            // global: reverb size (later)
            FX_TIME  = 101,            // global: reverb time (decay)
            FX_DAMP  = 102,            // global: reverb damping (darker)
            FX_PRE   = 103,            // global: reverb predelay
            FX_RLVL  = 104,            // global: reverb level
            FX_CRATE = 105,            // global: chorus rate
            FX_CDEP  = 106,            // global: chorus depth
            FX_CDLY  = 107,            // global: chorus delay
            FX_CFB   = 108,            // global: chorus feedback
            FX_CLVL  = 109,            // global: chorus level
            FX_DTIML = 110,            // global: delay time L
            FX_DTIMR = 111,            // global: delay time R
            FX_DFB   = 112,            // global: delay feedback
            FX_DLVL  = 113,            // global: delay level
            FX_EQLF  = 114,            // global: eq low shelf freq (later)
            FX_EQLG  = 115,            // global: eq low shelf gain (later)
            FX_EQHF  = 116,            // global: eq high shelf freq (later)
            FX_EQHG  = 117,            // global: eq high shelf gain (later)
            FX_EQLV  = 118,            // global: eq level (later)
            FX_XFRQ  = 119,            // global: exciter freq (later)
            FX_XAMT  = 122,            // global: exciter amount (later)
            FX_XLVL  = 124,            // global: exciter level (later)
            FX_DAMT  = 125,            // global: distortion drive (later)
            FX_DTON  = 126,            // global: distortion tone (later)
            FX_DLVL2 = 127;            // global: distortion level (later)

inline bool FxSet (ubyte cc)           // an fx setting cc?  (both FxProcs)
{  return (cc >= FX_RTYP) && (cc != 120) && (cc != 121) && (cc != 123);  }

const ubyte FX_NONE = 0,  FX_DLY = 1,  FX_PLT = 2,  FX_CHO = 3; // slot fx


class DLine {                          // delay line - ring buf o past smps
   smp  *_buf;
   ubyt4 _len, _pos;                   // buf len, where next smp goes
public:
   void Init (ubyt4 len)
   {  _buf = new smp [_len = len];   Wipe ();  }

   void Quit ()  {delete [] _buf;   _buf = nullptr;}
   void Wipe ()  {MemSet (_buf, 0, _len * sizeof (smp));   _pos = 0;}

   smp  Get (ubyt4 d)                  // smp we Put d smps ago (1.._len)
   {  return _buf [(_pos + _len - d) % _len];  }

   smp  GetF (smp d)                   // same but d has a fraction (mod)
   { ubyt4 i = (ubyt4)d;               // so blend 2 smps (linear interp)
     smp   f = d - i;
      return Get (i) * (1 - f) + Get (i + 1) * f;
   }

   void Put (smp s)
   {  _buf [_pos] = s;   if (++_pos >= _len)  _pos = 0;  }
};


class APass {                          // allpass - smears smps in time
public:                                // without changin the tone
   DLine _dl;
   ubyt4 _len;                         // delay in smps
   smp   _g;                           // gain (how much diffusion)

   void Init (ubyt4 len, smp g, ubyt4 xtra = 0)  // xtra room fer mod
   {  _len = len;   _g = g;   _dl.Init (len + xtra + 2);  }

   void Quit ()  {_dl.Quit ();}

   smp  Mix (smp x, smp d)             // d is the delayed smp from _dl
   { smp w = x + _g * d;               // feedback
      _dl.Put (w);
      return d - _g * w;               // feedforward
   }

   smp  Mix (smp x)  {return Mix (x, _dl.Get (_len));}
};


class Plate {                          // Dattorro plate reverb
// mono in => predelay => hpf 150 Hz, lpf 7 kHz (keeps tail clean - no
// mud, no fizz) => 4 input allpasses =>
// "tank" of 2 halves feedin each other in a figure 8.  each half:
//    modulated allpass => delay1 => damping lpf => *decay =>
//    allpass => delay2 => *decay => into other half
// out L,R = 7 taps each from inside the tank, added n subtracted
   real  _sc;                          // frq / 29761 (paper's rate)
   DLine _pre;                         // predelay
   ubyt4 _preLn;
   smp   _bwZ, _hpZ;                   // input lpf, hpf states
   smp   _lpA, _hpA;                   //           coefficients
   APass _in  [4];                     // input diffusers
   APass _apM [2];                     // tank L,R: modulated allpass
   DLine _dl1 [2];                     //           delay 1
   ubyt4 _t1  [2];
   smp   _dmpZ [2];                    //           damping lpf state
   APass _ap2 [2];                     //           allpass 2
   DLine _dl2 [2];                     //           delay 2
   ubyt4 _t2  [2];
   ubyt4 _tap [14];                    // output taps
   real  _lfo, _lfoInc;                // modulation:  sin phase, inc
   smp   _exc;                         //              depth in smps
   smp   _decay, _damp, _wet;          // params

   ubyt4 Sc (real n)                   // scale paper's lengths to our frq
   { ubyt4 l = (ubyt4)(n * _sc + 0.5);
      return l ? l : 1;
   }

public:
   void Init (ubyt4 frq)
   { ubyte s;
     ubyt4 t [14] = {266, 2974, 1913, 1996, 1990,  187, 1066,
                     353, 3627, 1228, 2673, 2111,  335,  121};
      _sc = frq / 29761.;
      _pre.Init (frq * 3 / 10);        // room fer max 254 ms
      _in [0].Init (Sc (142), 0.75);    _in [1].Init (Sc (107), 0.75);
      _in [2].Init (Sc (379), 0.625);   _in [3].Init (Sc (277), 0.625);
      _exc = 16. * _sc;                // paper flips sign of tank allpass 1
      _apM [0].Init (Sc (672), -0.7, (ubyt4)_exc + 1);
      _apM [1].Init (Sc (908), -0.7, (ubyt4)_exc + 1);
      _ap2 [0].Init (Sc (1800), 0.5);   _ap2 [1].Init (Sc (2656), 0.5);
      _t1 [0] = Sc (4453);   _t1 [1] = Sc (4217);
      _t2 [0] = Sc (3720);   _t2 [1] = Sc (3163);
      for (s = 0;  s < 2;  s++) {
         _dl1 [s].Init (_t1 [s] + 1);   _dl2 [s].Init (_t2 [s] + 1);
         _dmpZ [s] = 0.;
      }
      for (s = 0;  s < 14;  s++)  _tap [s] = Sc (t [s]);
      _bwZ = _hpZ = 0.;
      _lpA = 1. - exp (-2. * M_PI * 7000. / frq);   // 1 pole lpf 7 kHz
      _hpA = 1. - exp (-2. * M_PI *  150. / frq);   // 1 pole hpf 150 Hz
      _lfo = 0.;   _lfoInc = 2. * M_PI * 1. / frq;     // 1 Hz
      PreDly (10);   Decay (45);   Damp (65);   Wet (100);
   }

   void Quit ()
   { ubyte s;
      _pre.Quit ();
      for (s = 0;  s < 4;  s++)  _in [s].Quit ();
      for (s = 0;  s < 2;  s++)  {_apM [s].Quit ();   _ap2 [s].Quit ();
                                  _dl1 [s].Quit ();   _dl2 [s].Quit ();}
   }

   void Wipe ()                        // silence - fer a fresh start
   { ubyte s;
      _pre.Wipe ();
      for (s = 0;  s < 4;  s++)  _in [s]._dl.Wipe ();
      for (s = 0;  s < 2;  s++)  {_apM [s]._dl.Wipe ();   _ap2 [s]._dl.Wipe ();
                                  _dl1 [s].Wipe ();       _dl2 [s].Wipe ();
                                  _dmpZ [s] = 0.;}
      _bwZ = _hpZ = 0.;
   }

// params from CCs  (0-127)
   void PreDly (ubyte v)               // 0-254 ms
   { ubyt4 n = (ubyt4)(v * 2. / 1000. * _sc * 29761.);
      _preLn = n ? n : 1;
   }
   void Decay  (ubyte v)  {_decay = v / 128.;}         // 0 - .99
   void Damp   (ubyte v)  {_damp  = v / 127. * 0.95;}  // 0 - .95
   void Wet    (ubyte v)  {_wet   = v / 127.;}

   void Mix (smp *in, smp *mL, smp *mR, ubyt4 nFr)
   { ubyt4 i;
     ubyte s, j;
     smp   x, v [2], md [2], yL, yR;
      for (i = 0;  i < nFr;  i++) {
      // input:  predelay, hpf, lpf, 4 diffusers  (1e-18: denormals)
         x = _pre.Get (_preLn) + 1e-18;   _pre.Put (in [i]);
         _hpZ += _hpA * (x - _hpZ);   x -= _hpZ;  // hpf = x - its lows
         _bwZ += _lpA * (x + 1e-18 - _bwZ);   x = _bwZ;
         for (j = 0;  j < 4;  j++)  x = _in [j].Mix (x);

      // tank:  each half gets x + other half's end (tiny 1e-18 stops
      // denormals - super slow tiny floats - in the feedback)
         v [0] = x + _decay * _dl2 [1].Get (_t2 [1]) + 1e-18;
         v [1] = x + _decay * _dl2 [0].Get (_t2 [0]) + 1e-18;
         md [0] = _exc * sin (_lfo);   md [1] = _exc * cos (_lfo);
         if ((_lfo += _lfoInc) > 2. * M_PI)  _lfo -= 2. * M_PI;
         for (s = 0;  s < 2;  s++) {
            v [s] = _apM [s].Mix (v [s],
                                  _apM [s]._dl.GetF (_apM [s]._len + md [s]));
            _dl1 [s].Put (v [s]);   v [s] = _dl1 [s].Get (_t1 [s]);
            _dmpZ [s] += (1 - _damp) * (v [s] - _dmpZ [s]);
            v [s] = _ap2 [s].Mix (_dmpZ [s] * _decay);
            _dl2 [s].Put (v [s]);
         }

      // output taps
         yL =  _dl1 [1].Get (_tap [0])      + _dl1 [1].Get (_tap [1])
             - _ap2 [1]._dl.Get (_tap [2])  + _dl2 [1].Get (_tap [3])
             - _dl1 [0].Get (_tap [4])      - _ap2 [0]._dl.Get (_tap [5])
             - _dl2 [0].Get (_tap [6]);
         yR =  _dl1 [0].Get (_tap [7])      + _dl1 [0].Get (_tap [8])
             - _ap2 [0]._dl.Get (_tap [9])  + _dl2 [0].Get (_tap [10])
             - _dl1 [1].Get (_tap [11])     - _ap2 [1]._dl.Get (_tap [12])
             - _dl2 [1].Get (_tap [13]);
         mL [i] += 0.6 * _wet * yL;
         mR [i] += 0.6 * _wet * yR;
      }
   }
};


class Chorus {                         // stereo chorus from mono in
// 2 taps off 1 delay line (like a Roland Juno).  a sine lfo wobbles
// the delay of each tap around the middle m:  L at m + swing,
// R at m - swing.  wobbling delay = wobbling pitch, n when L goes sharp
// R goes flat = wide.  L tap feeds back too (flangy if ya want)
   ubyt4 _frq;
   DLine _dl;
   real  _lfo, _lfoInc;                // lfo phase, inc per smp
   smp   _dly, _dep,                   // params:  base delay, depth in smps
         _fb,  _wet;                   //          feedback, level

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   _dl.Init (frq * 40 / 1000 + 4);    // room fer 40 ms
      _lfo = 0.;
      Dly (35);   Rate (41);   Depth (17);   FdBk (0);   Wet (100);
   }

   void Quit ()  {_dl.Quit ();}
   void Wipe ()  {_dl.Wipe ();}

// params from CCs  (0-127)
   void Dly   (ubyte v)                // .5 - 25.9 ms
   {  _dly = (0.5 + v * 0.2) / 1000. * _frq;  }
   void Rate  (ubyte v)                // .05 - 6.4 Hz
   {  _lfoInc = 2. * M_PI * (v + 1) * 0.05 / _frq;  }
   void Depth (ubyte v)                // 0 - 10 ms
   {  _dep = v / 127. * 10. / 1000. * _frq;  }
   void FdBk  (ubyte v)  {_fb  = v / 127. * 0.9;}      // 0 - .9
   void Wet   (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *in, smp *mL, smp *mR, ubyt4 nFr)
   { ubyt4 i;
     smp   s, h = _dep / 2., m = _dly + h, tL, tR;   // m +- h
      for (i = 0;  i < nFr;  i++) {
         s = h * sin (_lfo);                           // delay swing
         if ((_lfo += _lfoInc) > 2. * M_PI)  _lfo -= 2. * M_PI;
         tL = _dl.GetF (m + s);   tR = _dl.GetF (m - s);
         _dl.Put (in [i] + _fb * tL + 1e-18);          // 1e-18: denormals
         mL [i] += _wet * tL;
         mR [i] += _wet * tR;
      }
   }
};


class SVF {                            // lowpass filter (per voice)
// Andy Simper's (Cytomic) state variable filter - "SvfLinearTrapOptimised2"
// 2 integrators (_ic1,_ic2) chasin the input.  g sets how fast they chase
// (cutoff), k = 1/Q is how much the 1st one gets damped (low k => rings
// at cutoff = resonance).  stays stable even if cutoff jumps every smp
   smp _a1, _a2, _a3,                  // coefficients from g,k
       _gn,                            // gain - turn down as Q goes up
       _ic1, _ic2;                     // integrator states

public:
   void Init ()  {_ic1 = _ic2 = _a1 = _a2 = _a3 = 0.;   _gn = 1.;}

   void Set (smp hz, smp q, ubyt4 frq) // cutoff in Hz, Q .707 (flat) - 40
   { smp g, k;
      if (hz > 0.45 * frq)  hz = 0.45 * frq;   else if (hz < 5.)  hz = 5.;
      if (q  > 40.)         q  = 40.;          else if (q < .5)   q  = .5;
      g = tan (M_PI * hz / frq);   k = 1. / q;
      _a1 = 1. / (1. + g * (g + k));   _a2 = g * _a1;   _a3 = g * _a2;
      _gn = 1. / sqrt (q);
   }

   smp  Mix (smp s)                    // actually DO the filterin'
   { smp v1, v2, v3 = s - _ic2;
      v1 = _a1 * _ic1 + _a2 * v3;      // bandpass
      v2 = _ic2 + _a2 * _ic1 + _a3 * v3;          // lowpass
      _ic1 = 2. * v1 - _ic1;   _ic2 = 2. * v2 - _ic2;
      if (fabs (_ic1) < 1e-20)  _ic1 = 0.;        // no denormals
      if (fabs (_ic2) < 1e-20)  _ic2 = 0.;
      return v2 * _gn;
   }
};


class Delay {                          // stereo echo
// L n R each get their own delay line n time.  the mono send goes in,
// what comes out the far end is the echo.  echo * feedback goes back in
// (more echoes), thru a 1 pole lpf so each repeat gets darker (like old
// dsp n tape)
   ubyt4 _frq;
   DLine _dl [2];                      // L,R lines
   ubyt4 _t  [2];                      // L,R delay times in smps
   smp   _lp [2], _lpK;                // echo lpf states, lpf coefficient
   smp   _fb, _wet;                    // feedback, level

public:
   void Init (ubyt4 frq)
   { ubyte s;
      _frq = frq;
      for (s = 0;  s < 2;  s++)  {_dl [s].Init (frq * 2 + 2);   _lp [s] = 0.;}
      _lpK = 1. - exp (-2. * M_PI * 6000. / frq);      // lpf at ~6 kHz
      Time (0, 20);   Time (1, 30);   FdBk (40);   Wet (100);
   }

   void Quit ()  {_dl [0].Quit ();   _dl [1].Quit ();}
   void Wipe ()  {_dl [0].Wipe ();   _dl [1].Wipe ();   _lp [0] = _lp [1] = 0.;}

// params from CCs  (0-127)
   void Time (ubyte s, ubyte v)        // s=0 L, 1 R;  0 - 1905 ms
   { ubyt4 n = (ubyt4)(v * 15. / 1000. * _frq);
      _t [s] = n ? n : 1;
   }
   void FdBk (ubyte v)  {_fb  = v / 127. * 0.9;}       // 0 - .9
   void Wet  (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *in, smp *mL, smp *mR, ubyt4 nFr)
   { ubyt4 i;
     ubyte s;
     smp   e [2];
      for (i = 0;  i < nFr;  i++) {
         for (s = 0;  s < 2;  s++) {
            e [s] = _dl [s].Get (_t [s]);              // the echo
            _lp [s] += _lpK * (e [s] - _lp [s]);       // darker
            _dl [s].Put (in [i] + _fb * _lp [s] + 1e-18);   // 1e-18: denorm
            e [s] *= _wet;
         }
         mL [i] += e [0];   mR [i] += e [1];
      }
   }
};


struct FxPre {                         // fx preset - a line of fx.txt
   WStr  nm;
   ubyte a, b, rte, n;                 // slot fx, route, # settings
   ubyte cc [24], v [24];              // settings:  cc# n valu
};


class FxProc {                         // 1 DPM style fx processor
// 2 slots, a n b, each runnin one of our fx (or none).  route:
//    0 ser - b gets the send + a's out.  out = a + b  (echoes get reverb)
//    1 par - a n b both get the send.    out = a + b
// out * _lvl gets added into syn's mix.  each FxProc has its own fx so
// both can run a plate (or whatever) at once
   ubyt4  _nFr;
   ubyte  _a, _b, _rte;                // slot fx, route
   smp    _lvl;
   Delay  _dly;
   Plate  _plt;
   Chorus _cho;
   smp   *_aL, *_aR, *_bIn, *_oL, *_oR; // bufs:  a's out, b's in, our out

   void Run (ubyte fx, smp *in, smp *oL, smp *oR)       // run 1 slot
   {  switch (fx) {
         case FX_DLY:  _dly.Mix (in, oL, oR, _nFr);   break;
         case FX_PLT:  _plt.Mix (in, oL, oR, _nFr);   break;
         case FX_CHO:  _cho.Mix (in, oL, oR, _nFr);   break;
      }
   }

public:
   void Init (ubyt4 frq, ubyt4 nFr)
   {  _nFr = nFr;
      _dly.Init (frq);   _plt.Init (frq);   _cho.Init (frq);
      _aL = new smp [nFr];   _aR = new smp [nFr];   _bIn = new smp [nFr];
      _oL = new smp [nFr];   _oR = new smp [nFr];
      _a = _b = FX_NONE;   _rte = 0;   _lvl = 1.;
   }

   void Quit ()
   {  _dly.Quit ();   _plt.Quit ();   _cho.Quit ();
      delete [] _aL;   delete [] _aR;   delete [] _bIn;
      delete [] _oL;   delete [] _oR;
   }

   void Pick (ubyte a, ubyte b, ubyte rte)               // slots n route
   {  if ((a != FX_DLY) && (b != FX_DLY))  _dly.Wipe (); // wipe unused fx
      if ((a != FX_PLT) && (b != FX_PLT))  _plt.Wipe (); // so they start
      if ((a != FX_CHO) && (b != FX_CHO))  _cho.Wipe (); // fresh later
      _a = a;   _b = b;   _rte = rte;
   }

   void Set (ubyte cc, ubyte v)        // a setting (from CC or preset)
   {  switch (cc) {
         case FX_RTE1:  _rte = v / 64;                break;  // 0,1
         case FX_LVL1:
         case FX_LVL2:  _lvl = v / 127.;              break;
         case FX_TIME:  _plt.Decay  (v);              break;
         case FX_DAMP:  _plt.Damp   (v);              break;
         case FX_RLVL:  _plt.Wet    (v);              break;
         case FX_PRE:   _plt.PreDly (v);              break;
         case FX_CRATE: _cho.Rate   (v);              break;
         case FX_CDEP:  _cho.Depth  (v);              break;
         case FX_CDLY:  _cho.Dly    (v);              break;
         case FX_CFB:   _cho.FdBk   (v);              break;
         case FX_CLVL:  _cho.Wet    (v);              break;
         case FX_DTIML: _dly.Time   (0, v);           break;
         case FX_DTIMR: _dly.Time   (1, v);           break;
         case FX_DFB:   _dly.FdBk   (v);              break;
         case FX_DLVL:  _dly.Wet    (v);              break;
      }
   }

   void Load (FxPre *p)                // use a preset
   {  Pick (p->a, p->b, p->rte);
      for (ubyte i = 0;  i < p->n;  i++)  Set (p->cc [i], p->v [i]);
   }

   void Mix (smp *in, smp *mL, smp *mR)
   { ubyt4 i, sz = _nFr * sizeof (smp);
      if ((_a == FX_NONE) && (_b == FX_NONE))  return;
      MemSet (_aL, 0, sz);   MemSet (_aR, 0, sz);
      MemSet (_oL, 0, sz);   MemSet (_oR, 0, sz);
      Run (_a, in, _aL, _aR);
      if (_rte == 0) {                 // ser:  b gets send + a's out
         for (i = 0;  i < _nFr;  i++)  _bIn [i] = in [i] +
                                                 0.5 * (_aL [i] + _aR [i]);
         Run (_b, _bIn, _oL, _oR);
      }
      else
         Run (_b, in, _oL, _oR);
      for (i = 0;  i < _nFr;  i++)  {_oL [i] += _aL [i];   // out = a + b
                                     _oR [i] += _aR [i];}
      for (i = 0;  i < _nFr;  i++)  {mL [i] += _lvl * _oL [i];
                                     mR [i] += _lvl * _oR [i];}
   }
};
