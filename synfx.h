// synfx.h - effects fer syn
//    Plate  - Jon Dattorro's plate reverb from his paper
//             "Effect Design Part 1"  (J. Audio Eng. Soc., 1997)
//    Chorus - stereo, 2 wobbly taps off 1 delay line
//    Delay  - stereo echo, darker each repeat
//    BiQ    - biquad filter (RBJ cookbook)
//    EQ     - 2 band shelving eq
//    FDN    - room / hall reverb (feedback delay network)
//    GateRv - gated reverb
//    Reverb - plate, room, hall or gate in 1 slot (rvType)
//    Exciter- sparkle
//    Dist   - guitar amps n pedals:  8x oversampled clip stages, tone
//             stack, cab, noise gate (dsType picks which)
//    Comp   - compressor
//    Phaser - 4 stage, like an MXR Phase 90
//    Wah    - auto wah, opens the harder ya play
//    Crush  - bitcrush, fewer bits n a lower sample rate
//    FxEng  - 1 of each engine above, n Set () fer their params
//    FxProc - DPM style fx processor:  2 slots of the above, routed
//             series or parallel.  presets from device/syn/fx.txt
//    FxChn  - a channel's insert chain:  3 slots in series.  presets
//             from device/syn/fx_ch.txt
//    SVF    - per voice lowpass filter (Andy Simper / Cytomic)
//    (fx sends:  Voice::Mix adds into Syn _fx1L,R n _fx2L,R after pan;
//     Syn::Render runs _fx [0] on _fx1L,R n _fx [1] on _fx2L,R.
//     all fx have stereo in n out.
//     a channel w an insert chain mixes its voices into its FxChn's buf
//     instead;  Render runs the chain, then does its dry n sends)

#pragma once

// CC map fer fx - made up - remap em here (n in ccout.txt)
// engine settings aren't CCs:  they come from fx.txt / fx_ch.txt lines
// or fxDest + fxParm + fxData
const ubyte FX_SEND1 =  91,            // per channel: send to fx1
            FX_DRY   =  92,            // per channel: dry level (not sends)
            FX_SEND2 =  93,            // per channel: send to fx2
            FX_SET1  =  94,            // global: fx1 preset # (fx.txt line)
            FX_SET2  =  95,            // global: fx2 preset #  (0 = none)
            FX_CH    =  96,            // per channel: insert chain #
                                       //   (fx_ch.txt line, 0 = none)
            FX_LVL1  =  97,            // global: fx1 level
            FX_LVL2  =  98,            // global: fx2 level
            FX_DEST  =  99,            // per channel: fxData goes to
                                       //   0 = our chain, 1 = fx1, 2 = fx2
            FX_PARM  = 100,            // per channel: param (FP_) to set
            FX_DATA  = 101,            // per channel: set it
            FX_CHMIX = 102;            // per channel: chain wet/dry mix

// fx params (fxParm valus) - each one hits 1 engine
const ubyte FP_RTYP  =  0,             // reverb type 0-5
            FP_RSIZ  =  1,             // reverb size
            FP_TIME  =  2,             // reverb time (decay)
            FP_DAMP  =  3,             // reverb damping (darker)
            FP_PRE   =  4,             // reverb predelay
            FP_RLVL  =  5,             // reverb level
            FP_CRATE =  6,             // chorus rate
            FP_CDEP  =  7,             // chorus depth
            FP_CDLY  =  8,             // chorus delay
            FP_CFB   =  9,             // chorus feedback
            FP_CLVL  = 10,             // chorus level
            FP_DTIML = 11,             // delay time L
            FP_DTIMR = 12,             // delay time R
            FP_DFB   = 13,             // delay feedback
            FP_DLVL  = 14,             // delay level
            FP_EQLF  = 15,             // eq low shelf freq
            FP_EQLG  = 16,             // eq low shelf gain
            FP_EQHF  = 17,             // eq high shelf freq
            FP_EQHG  = 18,             // eq high shelf gain
            FP_EQLV  = 19,             // eq level
            FP_XFRQ  = 20,             // exciter freq
            FP_XAMT  = 21,             // exciter amount
            FP_XLVL  = 22,             // exciter level
            FP_DAMT  = 23,             // distortion drive
            FP_DTON  = 24,             // distortion tone
            FP_DLVL2 = 25,             // distortion level
            FP_DTYP  = 26,             // distortion type 0-4
            FP_DGAT  = 27,             // distortion noise gate
            FP_CAMT  = 28,             // compressor amount
            FP_CATK  = 29,             // compressor attack
            FP_CREL  = 30,             // compressor release
            FP_CPLV  = 31,             // compressor level
            FP_PRAT  = 32,             // phaser rate
            FP_PDEP  = 33,             // phaser depth
            FP_PFB   = 34,             // phaser feedback
            FP_PLVL  = 35,             // phaser level
            FP_WSEN  = 36,             // auto wah sensitivity
            FP_WFRQ  = 37,             // auto wah rest freq
            FP_WRES  = 38,             // auto wah resonance
            FP_WREL  = 39,             // auto wah release
            FP_WLVL  = 40,             // auto wah level
            FP_BAMT  = 41,             // bitcrush amount (fewer bits)
            FP_BRAT  = 42,             // bitcrush rate reduction
            FP_BLVL  = 43,             // bitcrush level
            FP_N     = 44;             // # params

const ubyte FX_NONE = 0,  FX_DLY = 1,  FX_PLT = 2,  FX_CHO = 3,  // slot fx
            FX_EQ   = 4,  FX_XC  = 5,  FX_DS  = 6,   // FX_PLT = any reverb
            FX_CMP  = 7,  FX_PHA = 8,  FX_WAH = 9,
            FX_CRU  = 10, FX_N   = 11;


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
// L,R in each => predelay => hpf 150 Hz, lpf 7 kHz (keeps tail clean -
// no mud, no fizz) => 4 input allpasses => L into tank half 1, R into 0 =>
// "tank" of 2 halves feedin each other in a figure 8.  each half:
//    modulated allpass => delay1 => damping lpf => *decay =>
//    allpass => delay2 => *decay => into other half
// out L,R = 7 taps each from inside the tank, added n subtracted
   real  _sc;                          // frq / 29761 (paper's rate)
   DLine _pre [2];                     // predelay  (L,R)
   ubyt4 _preLn;
   smp   _bwZ [2], _hpZ [2];           // input lpf, hpf states  (L,R)
   smp   _lpA, _hpA;                   //           coefficients
   APass _in  [2][4];                  // input diffusers  (L,R)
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
      for (s = 0;  s < 2;  s++) {
         _pre [s].Init (frq * 3 / 10);    // room fer max 254 ms
         _in [s][0].Init (Sc (142), 0.75);    _in [s][1].Init (Sc (107), 0.75);
         _in [s][2].Init (Sc (379), 0.625);   _in [s][3].Init (Sc (277), 0.625);
         _bwZ [s] = _hpZ [s] = 0.;
      }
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
      _lpA = 1. - exp (-2. * M_PI * 7000. / frq);   // 1 pole lpf 7 kHz
      _hpA = 1. - exp (-2. * M_PI *  150. / frq);   // 1 pole hpf 150 Hz
      _lfo = 0.;   _lfoInc = 2. * M_PI * 1. / frq;     // 1 Hz
      PreDly (10);   Decay (45);   Damp (65);   Wet (100);
   }

   void Quit ()
   { ubyte s, j;
      for (s = 0;  s < 2;  s++) {
         _pre [s].Quit ();
         for (j = 0;  j < 4;  j++)  _in [s][j].Quit ();
      }
      for (s = 0;  s < 2;  s++)  {_apM [s].Quit ();   _ap2 [s].Quit ();
                                  _dl1 [s].Quit ();   _dl2 [s].Quit ();}
   }

   void Wipe ()                        // silence - fer a fresh start
   { ubyte s, j;
      for (s = 0;  s < 2;  s++) {
         _pre [s].Wipe ();   _bwZ [s] = _hpZ [s] = 0.;
         for (j = 0;  j < 4;  j++)  _in [s][j]._dl.Wipe ();
      }
      for (s = 0;  s < 2;  s++)  {_apM [s]._dl.Wipe ();   _ap2 [s]._dl.Wipe ();
                                  _dl1 [s].Wipe ();       _dl2 [s].Wipe ();
                                  _dmpZ [s] = 0.;}
   }

// params from CCs  (0-127)
   void PreDly (ubyte v)               // 0-254 ms
   { ubyt4 n = (ubyt4)(v * 2. / 1000. * _sc * 29761.);
      _preLn = n ? n : 1;
   }
   void Decay  (ubyte v)  {_decay = v / 128.;}         // 0 - .99
   void Damp   (ubyte v)  {_damp  = v / 127. * 0.95;}  // 0 - .95
   void Wet    (ubyte v)  {_wet   = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { ubyt4 i;
     ubyte s, j;
     smp   x [2], v [2], md [2], yL, yR;
      for (i = 0;  i < nFr;  i++) {
      // input L,R:  predelay, hpf, lpf, 4 diffusers  (1e-18: denormals)
         for (s = 0;  s < 2;  s++) {
            x [s] = _pre [s].Get (_preLn) + 1e-18;
            _pre [s].Put ((s ? iR : iL) [i]);
            _hpZ [s] += _hpA * (x [s] - _hpZ [s]);   x [s] -= _hpZ [s];
            _bwZ [s] += _lpA * (x [s] + 1e-18 - _bwZ [s]);   x [s] = _bwZ [s];
            for (j = 0;  j < 4;  j++)  x [s] = _in [s][j].Mix (x [s]);
         }

      // tank:  each half gets its input + other half's end (tiny 1e-18
      // stops denormals - super slow tiny floats - in the feedback).
      // yL's 1st taps are in half 1 so L goes there, R into half 0
         v [0] = x [1] + _decay * _dl2 [1].Get (_t2 [1]) + 1e-18;
         v [1] = x [0] + _decay * _dl2 [0].Get (_t2 [0]) + 1e-18;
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


class Chorus {                         // stereo chorus
// L n R delay lines, a tap each (like a Roland Juno).  a sine lfo
// wobbles the delay of each tap around the middle m:  L at m + swing,
// R at m - swing.  wobbling delay = wobbling pitch, n when L goes sharp
// R goes flat = wide.  each tap feeds back into its line (flangy if ya
// want)
   ubyt4 _frq;
   DLine _dl [2];                      // L,R
   real  _lfo, _lfoInc;                // lfo phase, inc per smp
   smp   _dly, _dep,                   // params:  base delay, depth in smps
         _fb,  _wet;                   //          feedback, level

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   _lfo = 0.;
      _dl [0].Init (frq * 40 / 1000 + 4);              // room fer 40 ms
      _dl [1].Init (frq * 40 / 1000 + 4);
      Dly (35);   Rate (41);   Depth (17);   FdBk (0);   Wet (100);
   }

   void Quit ()  {_dl [0].Quit ();   _dl [1].Quit ();}
   void Wipe ()  {_dl [0].Wipe ();   _dl [1].Wipe ();}

// params from CCs  (0-127)
   void Dly   (ubyte v)                // .5 - 25.9 ms
   {  _dly = (0.5 + v * 0.2) / 1000. * _frq;  }
   void Rate  (ubyte v)                // .05 - 6.4 Hz
   {  _lfoInc = 2. * M_PI * (v + 1) * 0.05 / _frq;  }
   void Depth (ubyte v)                // 0 - 10 ms
   {  _dep = v / 127. * 10. / 1000. * _frq;  }
   void FdBk  (ubyte v)  {_fb  = v / 127. * 0.9;}      // 0 - .9
   void Wet   (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { ubyt4 i;
     smp   s, h = _dep / 2., m = _dly + h, tL, tR;   // m +- h
      for (i = 0;  i < nFr;  i++) {
         s = h * sin (_lfo);                           // delay swing
         if ((_lfo += _lfoInc) > 2. * M_PI)  _lfo -= 2. * M_PI;
         tL = _dl [0].GetF (m + s);   tR = _dl [1].GetF (m - s);
         _dl [0].Put (iL [i] + _fb * tL + 1e-18);      // 1e-18: denormals
         _dl [1].Put (iR [i] + _fb * tR + 1e-18);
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
// L n R each get their own delay line n time.  L,R send goes in,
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

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { ubyt4 i;
     ubyte s;
     smp   e [2];
      for (i = 0;  i < nFr;  i++) {
         for (s = 0;  s < 2;  s++) {
            e [s] = _dl [s].Get (_t [s]);              // the echo
            _lp [s] += _lpK * (e [s] - _lp [s]);       // darker
            _dl [s].Put ((s ? iR : iL) [i] + _fb * _lp [s] + 1e-18);
            e [s] *= _wet;
         }
         mL [i] += e [0];   mR [i] += e [1];
      }
   }
};


class BiQ {                            // biquad filter - RBJ cookbook
// one 2 pole filter.  Set* make coefficients, Mix runs a smp thru.
// states in real so long tails n low freqs stay clean
   real _b0, _b1, _b2, _a1, _a2, _z1, _z2;

   void Co (real b0, real b1, real b2, real a0, real a1, real a2)
   {  _b0 = b0 / a0;   _b1 = b1 / a0;   _b2 = b2 / a0;
      _a1 = a1 / a0;   _a2 = a2 / a0;
   }

public:
   BiQ ()  {_b0 = 1.;   _b1 = _b2 = _a1 = _a2 = _z1 = _z2 = 0.;}
   void Wipe ()  {_z1 = _z2 = 0.;}

   void LoSh (real hz, real db, real frq)       // low shelf
   { real A = pow (10., db / 40.),  w = 2. * M_PI * hz / frq,
          c = cos (w),  q = 2. * sqrt (A) * sin (w) / 2. * sqrt (2.);
      Co (A * ((A+1) - (A-1)*c + q),   2*A * ((A-1) - (A+1)*c),
          A * ((A+1) - (A-1)*c - q),
               (A+1) + (A-1)*c + q,   -2   * ((A-1) + (A+1)*c),
               (A+1) + (A-1)*c - q);
   }
   void HiSh (real hz, real db, real frq)       // high shelf
   { real A = pow (10., db / 40.),  w = 2. * M_PI * hz / frq,
          c = cos (w),  q = 2. * sqrt (A) * sin (w) / 2. * sqrt (2.);
      Co (A * ((A+1) + (A-1)*c + q),  -2*A * ((A-1) + (A+1)*c),
          A * ((A+1) + (A-1)*c - q),
               (A+1) - (A-1)*c + q,    2   * ((A-1) - (A+1)*c),
               (A+1) - (A-1)*c - q);
   }
   void Peak (real hz, real db, real Q, real frq)
   { real A = pow (10., db / 40.),  w = 2. * M_PI * hz / frq,
          c = cos (w),  al = sin (w) / (2. * Q);
      Co (1 + al*A,  -2*c,  1 - al*A,   1 + al/A,  -2*c,  1 - al/A);
   }
   void LoP (real hz, real Q, real frq)
   { real w = 2. * M_PI * hz / frq,  c = cos (w),  al = sin (w) / (2. * Q);
      Co ((1-c)/2,  1-c,  (1-c)/2,   1 + al,  -2*c,  1 - al);
   }
   void HiP (real hz, real Q, real frq)
   { real w = 2. * M_PI * hz / frq,  c = cos (w),  al = sin (w) / (2. * Q);
      Co ((1+c)/2,  -(1+c),  (1+c)/2,   1 + al,  -2*c,  1 - al);
   }

   real Mix (real x)                   // transposed direct form 2
   { real y = _b0 * x + _z1;
      _z1 = _b1 * x - _a1 * y + _z2;
      _z2 = _b2 * x - _a2 * y;
      if (fabs (_z1) < 1e-25)  _z1 = 0.;          // no denormals
      if (fabs (_z2) < 1e-25)  _z2 = 0.;
      return y;
   }
};


class EQ {                             // 2 band shelving eq
// low shelf n high shelf, like the DPM's eq but with continuous freqs.
// L in => L out, R in => R out.  an "insert" fx - see FxProc
   real  _frq;
   BiQ   _lo [2], _hi [2];             // L,R
   ubyte _lf, _lg, _hf, _hg;           // settings as CC valus
   smp   _wet;

   static real Db (ubyte v)            // 0 => -12 dB, 64 => 0, 127 => +12
   {  return (v < 64) ? (v - 64) / 64. * 12. : (v - 64) / 63. * 12.;  }

   void Re ()
   {  for (ubyte s = 0;  s < 2;  s++) {
         _lo [s].LoSh (  30. * pow (1000. / 30., _lf / 127.), Db (_lg), _frq);
         _hi [s].HiSh (1000. * pow (  16.,       _hf / 127.), Db (_hg), _frq);
      }
   }

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   _lf = 64;   _lg = 64;   _hf = 64;   _hg = 64;
      Re ();   Wet (127);                  // insert - unity by default
   }
   void Wipe ()
   {  _lo [0].Wipe ();   _hi [0].Wipe ();   _lo [1].Wipe ();   _hi [1].Wipe ();
   }

// params from CCs  (0-127)
   void LoF (ubyte v)  {_lf = v;   Re ();}         // 30 Hz - 1 kHz
   void LoG (ubyte v)  {_lg = v;   Re ();}         // -12 .. +12 dB
   void HiF (ubyte v)  {_hf = v;   Re ();}         // 1 kHz - 16 kHz
   void HiG (ubyte v)  {_hg = v;   Re ();}
   void Wet (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   {  for (ubyt4 i = 0;  i < nFr;  i++) {
         mL [i] += _wet * _hi [0].Mix (_lo [0].Mix (iL [i]));
         mR [i] += _wet * _hi [1].Mix (_lo [1].Mix (iR [i]));
      }
   }
};


class FDN {                            // room / hall reverb
// feedback delay network:  8 delay lines feedin each other thru a
// householder matrix (each line gets itself minus 1/4 of all of em).
// each line has a damping lpf n a gain set so it dies in rvTime.
// in:  L,R each:  predelay => hpf, lpf => 4 diffusers => L into the
//      even lines (L's out taps), R into the odd ones (R's)
// out: L,R = +- taps off the lines.  4 lines wobble a bit (less metal)
   real  _frq, _t60, _sz;
   ubyte _hall;                        // 0 room, 1 hall
   DLine _pre [2];   ubyt4 _preLn;     // (L,R)
   real  _hpZ [2], _lpZ [2], _hpA, _lpA;     // input filters  (L,R)
   APass _in [2][4];                   // input diffusers  (L,R)
   DLine _dl [8];                      // the lines
   real  _ln [8], _g [8], _lp [8];     // length (smps), gain, lpf state
   real  _dmpK;                        // damping lpf coefficient
   real  _lfo, _lfoInc, _mod;          // wobble
   smp   _wet;

   void Re ()                          // lengths n gains from size,time
   { const real rm [8] = { 9.1, 11.3, 13.7, 16.1, 18.9, 21.7, 24.3, 27.1},
                hl [8] = {31.3, 37.9, 43.7, 51.1, 57.7, 63.1, 71.3, 79.9};
      for (ubyte s = 0;  s < 8;  s++) {
         _ln [s] = (_hall ? hl [s] : rm [s]) * _sz / 1000. * _frq;
         _g  [s] = pow (10., -3. * _ln [s] / (_t60 * _frq));
      }
   }

public:
   void Init (ubyt4 frq)
   { const real ap [4] = {4.7, 3.6, 12.7, 9.3},  ag [4] = {.7, .7, .6, .6};
      _frq = frq;   _hall = 1;
      for (ubyte s = 0;  s < 2;  s++) {
         _pre [s].Init (frq * 3 / 10);
         for (ubyte j = 0;  j < 4;  j++)
            _in [s][j].Init ((ubyt4)(ap [j] / 1000. * frq), ag [j]);
      }
      _mod = 0.0003 * frq;             // +- .3 ms
      for (ubyte s = 0;  s < 8;  s++)  // room fer 80 ms * size 2 + wobble
         _dl [s].Init ((ubyt4)(0.165 * frq + _mod + 4));
      _hpA = 1. - exp (-2. * M_PI *   80. / frq);
      _lpA = 1. - exp (-2. * M_PI * 9000. / frq);
      _lfo = 0.;   _lfoInc = 2. * M_PI * 0.7 / frq;
      _t60 = 2.;   _sz = 1.;
      PreDly (10);   Decay (45);   Damp (65);   Size (64);   Wet (100);
      Wipe ();
   }

   void Quit ()
   {  for (ubyte s = 0;  s < 2;  s++) {
         _pre [s].Quit ();
         for (ubyte j = 0;  j < 4;  j++)  _in [s][j].Quit ();
      }
      for (ubyte s = 0;  s < 8;  s++)  _dl [s].Quit ();
   }

   void Wipe ()
   {  for (ubyte s = 0;  s < 2;  s++) {
         _pre [s].Wipe ();   _hpZ [s] = _lpZ [s] = 0.;
         for (ubyte j = 0;  j < 4;  j++)  _in [s][j]._dl.Wipe ();
      }
      for (ubyte s = 0;  s < 8;  s++)  {_dl [s].Wipe ();   _lp [s] = 0.;}
   }

   void Hall (ubyte h)  {_hall = h;   Re ();}

// params from CCs  (0-127)
   void PreDly (ubyte v)               // 0-254 ms
   { ubyt4 n = (ubyt4)(v * 2. / 1000. * _frq);
      _preLn = n ? n : 1;
   }
   void Decay (ubyte v)                // .15 - 12 secs
   {  _t60 = 0.15 + (v / 127.) * (v / 127.) * 11.85;   Re ();  }
   void Damp  (ubyte v)                // highs die off:  16k - 1.5k Hz
   {  _dmpK = 1. - exp (-2. * M_PI * 16000. * pow (1500. / 16000., v / 127.)
                                                                    / _frq);  }
   void Size  (ubyte v)  {_sz = 0.5 + v / 127. * 1.5;   Re ();}  // .5 - 2x
   void Wet   (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real x [2], o [8], v [8], sum, md;
      for (ubyt4 i = 0;  i < nFr;  i++) {
         for (ubyte s = 0;  s < 2;  s++) {
            x [s] = _pre [s].Get (_preLn) + 1e-18;
            _pre [s].Put ((s ? iR : iL) [i]);
            _hpZ [s] += _hpA * (x [s] - _hpZ [s]);   x [s] -= _hpZ [s];
            _lpZ [s] += _lpA * (x [s] - _lpZ [s]);   x [s]  = _lpZ [s];
            for (ubyte j = 0;  j < 4;  j++)  x [s] = _in [s][j].Mix (x [s]);
         }

         md = _mod * sin (_lfo);
         if ((_lfo += _lfoInc) > 2. * M_PI)  _lfo -= 2. * M_PI;
         for (ubyte s = 0;  s < 8;  s++) {
            o [s] = (s < 4) ? _dl [s].GetF (_ln [s] + ((s & 1) ? md : -md))
                            : _dl [s].GetF (_ln [s]);
            _lp [s] += _dmpK * (o [s] - _lp [s]);
            v [s] = _lp [s] * _g [s];
         }
         sum = 0.;
         for (ubyte s = 0;  s < 8;  s++)  sum += v [s];
         sum *= 0.25;                  // householder: v - 2/N * sum
         for (ubyte s = 0;  s < 8;  s++)
            _dl [s].Put (v [s] - sum + ((s & 1) ? -0.35 * x [1]
                                                :  0.35 * x [0]) + 1e-18);
         mL [i] += 0.35 * _wet * (o [0] - o [2] + o [4] - o [6]);
         mR [i] += 0.35 * _wet * (o [1] - o [3] + o [5] - o [7]);
      }
   }
};


class GateRv {                         // gated reverb - the 80s drum thing
// a dense burst of echoes (taps off a delay line - L n R each have
// their own line n taps) that stops dead after rvTime.  rvSize =
// density (# taps).  3 shapes:
//    0 Gate1 flat then cut   1 Gate2 dies away   2 Gate3 reverse (grows)
   real  _frq;
   ubyte _shp, _time, _size;
   DLine _dl [2];                      // (L,R)
   APass _in [2][3];                   // (L,R)
   real  _lpZ [2], _lpK;               // damping  (state L,R)
   ubyt4 _nTp,  _tp [2][48];           // # taps per side, tap delays
   real  _tg [2][48];                  // tap gains
   smp   _wet;

   void Re ()
   { real  ln = (30. + _time * 4.) / 1000. * _frq, f, g;
     ubyt4 r = 12345, j;
      _nTp = 8 + (ubyt4)(_size / 127. * 40.);
      for (ubyte s = 0;  s < 2;  s++)  for (j = 0;  j < _nTp;  j++) {
         r = r * 1103515245 + 12345;   // repeatable "random" spots
         f = (j + ((r >> 8) & 0xFFFF) / 65536.) / _nTp;  // 0..1 spread out
         _tp [s][j] = 1 + (ubyt4)(f * ln);
         g = (_shp == 0) ? ((f < 0.9) ? 1. : (1. - f) * 10.) :
             (_shp == 1) ? (1. - 0.7 * f) : (0.2 + 0.8 * f);
         _tg [s][j] = g * ((r & 0x100) ? 1. : -1.) * 2.2 / sqrt ((real)_nTp);
      }
   }

public:
   void Init (ubyt4 frq)
   { const real ap [3] = {3.1, 4.3, 6.7};
      _frq = frq;
      for (ubyte s = 0;  s < 2;  s++) {
         _dl [s].Init ((ubyt4)(0.6 * frq));
         for (ubyte j = 0;  j < 3;  j++)
            _in [s][j].Init ((ubyt4)(ap [j] / 1000. * frq), 0.65);
      }
      _shp = 0;   _time = 40;   _size = 80;   Re ();
      Damp (65);   Wet (100);   Wipe ();
   }
   void Quit ()
   {  for (ubyte s = 0;  s < 2;  s++) {
         _dl [s].Quit ();
         for (ubyte j = 0;  j < 3;  j++)  _in [s][j].Quit ();
      }
   }
   void Wipe ()
   {  for (ubyte s = 0;  s < 2;  s++) {
         _dl [s].Wipe ();   _lpZ [s] = 0.;
         for (ubyte j = 0;  j < 3;  j++)  _in [s][j]._dl.Wipe ();
      }
   }

   void Shape (ubyte v)  {_shp  = (v > 2) ? 2 : v;   Re ();}
// params from CCs  (0-127)
   void Decay (ubyte v)  {_time = v;   Re ();}         // 30 - 538 ms
   void Size  (ubyte v)  {_size = v;   Re ();}         // 8 - 48 taps
   void Damp  (ubyte v)                                // 16k - 1.5k Hz
   {  _lpK = 1. - exp (-2. * M_PI * 16000. * pow (1500. / 16000., v / 127.)
                                                                   / _frq);  }
   void Wet   (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real x, y [2];
      for (ubyt4 i = 0;  i < nFr;  i++) {
         for (ubyte s = 0;  s < 2;  s++) {
            x = (s ? iR : iL) [i] + 1e-18;
            for (ubyte j = 0;  j < 3;  j++)  x = _in [s][j].Mix (x);
            _lpZ [s] += _lpK * (x - _lpZ [s]);
            _dl [s].Put (_lpZ [s]);
            y [s] = 0.;
            for (ubyt4 j = 0;  j < _nTp;  j++)
               y [s] += _tg [s][j] * _dl [s].Get (_tp [s][j]);
         }
         mL [i] += _wet * y [0];   mR [i] += _wet * y [1];
      }
   }
};


class Reverb {                         // all our reverbs in 1 slot
// rvType picks:  0 plate  1 room  2 hall  3 gate1  4 gate2  5 gate3
// rv* settings go to all of em so switchin type keeps em
   ubyte  _typ;
   Plate  _plt;
   FDN    _fdn;
   GateRv _gt;

public:
   void Init (ubyt4 frq)
   {  _plt.Init (frq);   _fdn.Init (frq);   _gt.Init (frq);   _typ = 0;  }
   void Quit ()  {_plt.Quit ();   _fdn.Quit ();   _gt.Quit ();}
   void Wipe ()  {_plt.Wipe ();   _fdn.Wipe ();   _gt.Wipe ();}

   void Type (ubyte v)
   {  if (v > 5)  v = 5;
      if (v == _typ)  return;
      _typ = v;
      if      (v == 0)  _plt.Wipe ();
      else if (v <= 2)  {_fdn.Wipe ();   _fdn.Hall (v - 1);}
      else              {_gt.Wipe ();    _gt.Shape (v - 3);}
   }
   void PreDly (ubyte v)  {_plt.PreDly (v);   _fdn.PreDly (v);}
   void Decay  (ubyte v)  {_plt.Decay  (v);   _fdn.Decay  (v);   _gt.Decay (v);}
   void Damp   (ubyte v)  {_plt.Damp   (v);   _fdn.Damp   (v);   _gt.Damp  (v);}
   void Size   (ubyte v)  {                   _fdn.Size   (v);   _gt.Size  (v);}
   void Wet    (ubyte v)  {_plt.Wet    (v);   _fdn.Wet    (v);   _gt.Wet   (v);}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   {  if      (_typ == 0)  _plt.Mix (iL, iR, mL, mR, nFr);
      else if (_typ <= 2)  _fdn.Mix (iL, iR, mL, mR, nFr);
      else                 _gt.Mix  (iL, iR, mL, mR, nFr);
   }
};


class Exciter {                        // adds sparkle - highs get bent
// highpass at xcFrq => soft clip makes new harmonics up there =>
// highpass again (drop the junk underneath) => added to the input.
// L in => L out, R in => R out.  an "insert" fx
   real _frq, _amt;
   BiQ  _hp1 [2], _hp2 [2], _hp3 [2];  // L,R
   smp  _wet;

public:
   void Init (ubyt4 frq)  {_frq = frq;   Frq (40);   Amt (40);   Wet (127);}
   void Wipe ()
   {  for (ubyte s = 0;  s < 2;  s++)
         {_hp1 [s].Wipe ();   _hp2 [s].Wipe ();   _hp3 [s].Wipe ();}
   }

// params from CCs  (0-127)
   void Frq (ubyte v)                  // 1.5k - 15k Hz
   { real f = 1500. * pow (10., v / 127.);
      if (f > 0.45 * _frq)  f = 0.45 * _frq;
      for (ubyte s = 0;  s < 2;  s++) {
         _hp1 [s].HiP (f, 0.707, _frq);   _hp2 [s].HiP (f, 0.707, _frq);
         _hp3 [s].HiP (f, 0.707, _frq);
      }
   }
   void Amt (ubyte v)  {_amt = v / 127.;}
   void Wet (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real h;
     smp *in, *m;
      for (ubyte s = 0;  s < 2;  s++) {
         in = s ? iR : iL;   m = s ? mR : mL;
         for (ubyt4 i = 0;  i < nFr;  i++) {
            h = _hp2 [s].Mix (_hp1 [s].Mix (in [i]));
            h = _hp3 [s].Mix (tanh (4. * h) / 2.);
            m [i] += _wet * (in [i] + 2. * _amt * h);
         }
      }
   }
};


class Dist {                           // guitar amp distortion
// way past the DPM's fuzz.  per smp:
//    hpf 100 Hz (tight lows) => mid hump 720 Hz (like an overdrive
//    pedal into an amp) => gain (dsAmt) =>
//    8x OVERSAMPLED (no fizzy aliasing):  2 asymmetric tube-ish clip
//    stages with filters between, like a preamp =>
//    fender tone stack (Yeh n Smith's '59 Bassman model) on dsTone =>
//    cabinet:  low cut, 110 Hz thump, 2.4k presence, steep roll off
//    above 5k (a 4x12 speaker) => dc block => dsLvl
// an "insert" fx.  L in => L amp => L out, R same (2 amps, all state
// [2] fer L,R;  coefficients shared)
//
// that's dsType 0.  the others swap the filters n clippin:
//    1 metal    tight lows, 3 clip stages (12 dB more gain), scooped mids
//    2 buzzsaw  Boss HM-2 all the way up:  hard clip, then big 100 Hz n
//               1.1k humps
//    3 fuzz     Big Muff:  2 even, dark clip stages, mids scooped after
//    4 octave   fuzz w the wave folded up (fabs) first, so it's an octave
//               higher
// on those, dsTone is a treble n bass tilt instead of the Bassman stack
//
// noise gate (dsGate):  listens to the clean input, shuts the amp's output
// when it's under the threshold.  each side opens over it, shuts 6 dB under
   enum { NTP = 256, OS = 8 };         // fir taps, oversampling
   real  _frq, _g1, _g2;
   BiQ   _hpIn [2], _mid [2], _cab [2][5];
   real  _fir [NTP];                   // halfband-ish lowpass fer up/down
   real  _uH [2][NTP/OS], _dH [2][NTP];   // up n down fir histories
   ubyt4 _uP [2], _dP [2];
   real  _s1Hp [2], _s1Lp [2], _s2Hp [2], _s2Lp [2],  // between-stage
         _hpK, _lp1K, _lp2K;                          //   filters
   real  _tb [4], _ta [4],             // tone stack coefficients
         _tx [2][3], _ty [2][3];       //            history
   real  _dcX [2], _dcY [2];
   smp   _wet;
   ubyte _typ, _amtV, _tonV;           // dsType, last dsAmt, last dsTone
   real  _g3, _lev;                    // 3rd stage gain, type's out level
   BiQ   _voi [2][2], _tilt [2][2];    // type's eq, dsTone (type 1-4)
   real  _s3Hp [2], _s3Lp [2];
   real  _gThr, _gDec, _gAtt, _gRel,   // gate:  threshold (0 = off), speeds
         _gEnv [2], _gAmp [2];         //        input level, our gain
   bool  _gOpn [2];

   static real Clip (real x)           // asymmetric soft clip
   {  return tanh (x + 0.25) - 0.24491866;  }     // tanh(.25)

   void Tone (real t, real m, real l)  // '59 Bassman tone stack
   { const real C1 = 0.25e-9, C2 = 20e-9, C3 = 20e-9,
                R1 = 250e3,   R2 = 1e6,   R3 = 25e3,   R4 = 56e3;
     real b1, b2, b3, a0, a1, a2, a3, c, c2, c3, A0;
      l = exp ((l - 1.) * 3.4);        // bass pot is log taper
      b1 = t*C1*R1 + m*C3*R3 + l*(C1*R2 + C2*R2) + (C1*R3 + C2*R3);
      b2 = t*(C1*C2*R1*R4 + C1*C3*R1*R4) - m*m*(C1*C3*R3*R3 + C2*C3*R3*R3)
         + m*(C1*C3*R1*R3 + C1*C3*R3*R3 + C2*C3*R3*R3)
         + l*(C1*C2*R1*R2 + C1*C2*R2*R4 + C1*C3*R2*R4)
         + l*m*(C1*C3*R2*R3 + C2*C3*R2*R3)
         + (C1*C2*R1*R3 + C1*C2*R3*R4 + C1*C3*R3*R4);
      b3 = l*m*(C1*C2*C3*R1*R2*R3 + C1*C2*C3*R2*R3*R4)
         - m*m*(C1*C2*C3*R1*R3*R3 + C1*C2*C3*R3*R3*R4)
         + m*(C1*C2*C3*R1*R3*R3 + C1*C2*C3*R3*R3*R4)
         + t*C1*C2*C3*R1*R3*R4 - t*m*C1*C2*C3*R1*R3*R4
         + t*l*C1*C2*C3*R1*R2*R4;
      a0 = 1.;
      a1 = (C1*R1 + C1*R3 + C2*R3 + C2*R4 + C3*R4) + m*C3*R3
         + l*(C1*R2 + C2*R2);
      a2 = m*(C1*C3*R1*R3 - C2*C3*R3*R4 + C1*C3*R3*R3 + C2*C3*R3*R3)
         + l*m*(C1*C3*R2*R3 + C2*C3*R2*R3)
         - m*m*(C1*C3*R3*R3 + C2*C3*R3*R3)
         + l*(C1*C2*R2*R4 + C1*C2*R1*R2 + C1*C3*R2*R4 + C2*C3*R2*R4)
         + (C1*C2*R1*R4 + C1*C3*R1*R4 + C1*C2*R3*R4 + C1*C2*R1*R3
            + C1*C3*R3*R4 + C2*C3*R3*R4);
      a3 = l*m*(C1*C2*C3*R1*R2*R3 + C1*C2*C3*R2*R3*R4)
         - m*m*(C1*C2*C3*R1*R3*R3 + C1*C2*C3*R3*R3*R4)
         + m*(C1*C2*C3*R3*R3*R4 + C1*C2*C3*R1*R3*R3 - C1*C2*C3*R1*R3*R4)
         + l*C1*C2*C3*R1*R2*R4 + C1*C2*C3*R1*R3*R4;
   // bilinear transform  s = c (1 - 1/z) / (1 + 1/z)
      c = 2. * _frq;   c2 = c * c;   c3 = c2 * c;
      A0     =      a0 + a1*c + a2*c2 + a3*c3;
      _ta [1] = (3.*a0 + a1*c - a2*c2 - 3.*a3*c3) / A0;
      _ta [2] = (3.*a0 - a1*c - a2*c2 + 3.*a3*c3) / A0;
      _ta [3] = (   a0 - a1*c + a2*c2 -    a3*c3) / A0;
      _tb [0] = (   b1*c + b2*c2 +    b3*c3) / A0;
      _tb [1] = (   b1*c - b2*c2 - 3.*b3*c3) / A0;
      _tb [2] = (  -b1*c - b2*c2 + 3.*b3*c3) / A0;
      _tb [3] = (  -b1*c + b2*c2 -    b3*c3) / A0;
      _ta [0] = 1.;
   }

   real ToneMix (ubyte s, real x)      // 3rd order, direct form 1 (s=L,R)
   { real *tx = _tx [s], *ty = _ty [s],
           y = _tb [0]*x + _tb [1]*tx [0] + _tb [2]*tx [1] + _tb [3]*tx [2]
                         - _ta [1]*ty [0] - _ta [2]*ty [1] - _ta [3]*ty [2];
      tx [2] = tx [1];   tx [1] = tx [0];   tx [0] = x;
      ty [2] = ty [1];   ty [1] = ty [0];   ty [0] = y;
      if (fabs (ty [0]) < 1e-25)  ty [0] = 0.;
      return y;
   }

   real K (real hz)  {return 1. - exp (-2. * M_PI * hz / (_frq * OS));}

   real Stg (real a, real *hp, real *lp, real lpK)  // between stage filters
   {  *hp += _hpK * (a - *hp);   a -= *hp;
      *lp += lpK  * (a - *lp);   return *lp;
   }

   real Clips (ubyte s, real u)        // type 1-4's clippin, at 8x
   { real a;
      switch (_typ) {
         case 1:                       // metal
            a = Stg (Clip ( u * _g1), & _s1Hp [s], & _s1Lp [s], _lp1K);
            a = Stg (Clip (-a * _g2), & _s2Hp [s], & _s2Lp [s], _lp1K);
            return Stg (tanh (a * _g3), & _s3Hp [s], & _s3Lp [s], _lp2K);
         case 2:                       // buzzsaw
            a = Stg (tanh (u * _g1), & _s1Hp [s], & _s1Lp [s], _lp1K);
            a *= _g2;
            if (a > 0.7)  a = 0.7;   else if (a < -0.7)  a = -0.7;
            return Stg (a, & _s2Hp [s], & _s2Lp [s], _lp2K);
         case 4:                       // octave
            u = fabs (tanh (u * _g1 * 0.5));   // folded.  Stg takes dc out
            a = Stg (u * 2., & _s1Hp [s], & _s1Lp [s], _lp1K);
            break;
         default:                      // fuzz
            a = Stg (tanh (u * _g1), & _s1Hp [s], & _s1Lp [s], _lp1K);
      }
      return Stg (tanh (a * _g2), & _s2Hp [s], & _s2Lp [s], _lp2K);
   }

   void Voice ()                       // set filters fer _typ
   { static const real T [5][18] = {
   // low cut, mid hz,db,q | lp 1, lp 2 | voicing hz,db,q x2 |
   //    cab thump hz,db, presence hz,db, roll off hz | level
      {100.,  720., 6., 0.8,   9000., 7000.,   1000., 0.,1., 1000., 0.,1.,
       110., 4.,  2400., 3.,  5000.,   0.6},
      {130.,  850., 9., 0.6,   9000., 6500.,    600.,-9.,.8, 3000., 3.,1.,
       120., 6.,  3200., 4.,  5500.,   0.3},
      { 70., 1000., 4., 0.7,   9000., 8000.,    100., 8.,1., 1100.,10.,1.1,
       110., 2.,  2700., 6.,  6000.,   0.22},
      { 45., 1000., 0., 1.0,   4000., 4000.,    900.,-8.,.6,  100., 3.,1.,
       100., 3.,  2000., 2.,  5500.,   0.32},
      { 80., 1000., 0., 1.0,   9000., 6000.,    700., 3.,.8,  100., 0.,1.,
       110., 3.,  2200., 3.,  5500.,   0.22}
     };
     const real *t = T [_typ];
      for (ubyte s = 0;  s < 2;  s++) {
         _hpIn [s].HiP (t [0], 0.707, _frq);
         _mid [s].Peak (t [1], t [2], t [3], _frq);
         _voi [s][0].Peak (t [6], t [7],  t [8],  _frq);
         _voi [s][1].Peak (t [9], t [10], t [11], _frq);
         _cab [s][0].HiP (  80., 0.707,            _frq);
         _cab [s][1].Peak (t [12], t [13], 1.4,    _frq);
         _cab [s][2].Peak (t [14], t [15], 1.,     _frq);
         _cab [s][3].LoP (t [16], 0.707,           _frq);
         _cab [s][4].LoP (t [16], 1.1,             _frq);
      }
      _hpK  = K (20.);   _lp1K = K (t [4]);   _lp2K = K (t [5]);
      _lev = t [17];
   }

public:
   void Init (ubyt4 frq)
   { real fc = 0.45 / OS, x, w, sum = 0.;
     ubyt4 i;
      _frq = frq;
      for (i = 0;  i < NTP;  i++) {    // windowed sinc lowpass at 8x rate
         x = i - (NTP - 1) / 2.;
         _fir [i] = (x == 0.) ? 2. * fc : sin (2. * M_PI * fc * x) / (M_PI * x);
         w = 2. * M_PI * i / (NTP - 1);              // blackman-harris
         _fir [i] *= 0.35875 - 0.48829 * cos (w) + 0.14128 * cos (2. * w)
                             - 0.01168 * cos (3. * w);
         sum += _fir [i];
      }
      for (i = 0;  i < NTP;  i++)  _fir [i] /= sum;  // unity dc gain
      _gDec = exp (-1. / (0.012 * frq));        // 12 ms level fall
      _gAtt = 1. - exp (-1. / (0.0005 * frq));  // opens in .5 ms
      _gRel = 1. - exp (-1. / (0.008  * frq));  // shuts in 8 ms
      _typ = 0;   Voice ();
      Amt (60);   ToneV (64);   Wet (127);   Gate (0);   Wipe ();
   }

   void Wipe ()
   {  for (ubyte s = 0;  s < 2;  s++) {
         _hpIn [s].Wipe ();   _mid [s].Wipe ();
         for (ubyte i = 0;  i < 2;  i++)  {_voi  [s][i].Wipe ();
                                           _tilt [s][i].Wipe ();}
         _s3Hp [s] = _s3Lp [s] = _gEnv [s] = _gAmp [s] = 0.;
         _gOpn [s] = false;
         for (ubyte i = 0;  i < 5;  i++)  _cab [s][i].Wipe ();
         _uP [s] = _dP [s] = 0;
         _s1Hp [s] = _s1Lp [s] = _s2Hp [s] = _s2Lp [s] = 0.;
         _dcX [s] = _dcY [s] = 0.;
      }
      MemSet (_uH, 0, sizeof (_uH));   MemSet (_dH, 0, sizeof (_dH));
      MemSet (_tx, 0, sizeof (_tx));   MemSet (_ty, 0, sizeof (_ty));
   }

// params from CCs  (0-127)
   void Type (ubyte v)                 // 0 amp 1 metal 2 buzzsaw 3 fuzz
   {  if (v > 4)  v = 4;               // 4 octave
      if (v == _typ)  return;
      _typ = v;   Voice ();   Amt (_amtV);   ToneV (_tonV);   Wipe ();
   }
   void Amt (ubyte v)                  // gain 6 - 60 dB, split over stages
   { real g = pow (10., (6. + v / 127. * 54.) / 20.);
      _amtV = v;
      _g1 = sqrt (g) * 1.5;   _g2 = sqrt (g) / 1.5;   _g3 = 1.;
      if (_typ == 1)                   // metal:  12 dB more n 3 stages
         {g = cbrt (g * 4.);   _g1 = g * 1.5;   _g2 = g;   _g3 = g / 1.5;}
   }
   void ToneV (ubyte v)                // dark .. bright
   { real t = v / 127.;
      _tonV = v;
      if (_typ == 0)  {Tone (t, 0.5, 1. - 0.6 * t);   return;}
      for (ubyte s = 0;  s < 2;  s++) {
         _tilt [s][0].LoSh ( 250.,  4. -  8. * t, _frq);
         _tilt [s][1].HiSh (1800., -9. + 18. * t, _frq);
      }
   }
   void Gate (ubyte v)                 // 0 off, 1-127 = -80 to -20 dB
   {  _gThr = v ? pow (10., (-80. + v / 127. * 60.) / 20.) : 0.;  }
   void Wet (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real x, u, a, y;
     ubyt4 i, p, k, n;
      for (ubyte s = 0;  s < 2;  s++)  for (i = 0;  i < nFr;  i++) {
         x = (s ? iR : iL) [i];
         if (_gThr > 0.) {             // noise gate
            a = fabs (x);
            _gEnv [s] = (a > _gEnv [s]) ? a : (_gEnv [s] * _gDec);
            if      (_gEnv [s] > _gThr)       _gOpn [s] = true;
            else if (_gEnv [s] < _gThr / 2.)  _gOpn [s] = false;
            if (_gOpn [s])  _gAmp [s] += _gAtt * (1. - _gAmp [s]);
            else {
               _gAmp [s] -= _gRel * _gAmp [s];
               if (_gAmp [s] < 1e-6)  _gAmp [s] = 0.;
            }
         }
         x = _mid [s].Mix (_hpIn [s].Mix (x));
         _uH [s][_uP [s]] = x;         // up:  zero stuffed, polyphase
         for (p = 0;  p < OS;  p++) {
            for (u = 0., k = 0;  k < NTP/OS;  k++)
               u += _fir [k*OS + p] *
                    _uH [s][(_uP [s] + NTP/OS - k) % (NTP/OS)];
            u *= OS;
            if (_typ) {
               _dH [s][_dP [s]] = Clips (s, u);
               _dP [s] = (_dP [s] + 1) % NTP;   continue;
            }
            a = Clip (u * _g1);                       // stage 1
            _s1Hp [s] += _hpK  * (a - _s1Hp [s]);   a -= _s1Hp [s];
            _s1Lp [s] += _lp1K * (a - _s1Lp [s]);   a  = _s1Lp [s];
            a = Clip (a * _g2);                       // stage 2
            _s2Hp [s] += _hpK  * (a - _s2Hp [s]);   a -= _s2Hp [s];
            _s2Lp [s] += _lp2K * (a - _s2Lp [s]);   a  = _s2Lp [s];
            _dH [s][_dP [s]] = a;   _dP [s] = (_dP [s] + 1) % NTP;
         }
         _uP [s] = (_uP [s] + 1) % (NTP/OS);
         for (y = 0., n = 0;  n < NTP;  n++)          // down: every 8th
            y += _fir [n] * _dH [s][(_dP [s] + NTP - 1 - n) % NTP];
         if (_typ)  y = _tilt [s][1].Mix (_tilt [s][0].Mix (
                         _voi [s][1].Mix (_voi  [s][0].Mix (y))));
         else       y = ToneMix (s, y);
         for (n = 0;  n < 5;  n++)  y = _cab [s][n].Mix (y);
         _dcY [s] = y - _dcX [s] + 0.995 * _dcY [s];   _dcX [s] = y;  // dc
         if (fabs (_dcY [s]) < 1e-25)  _dcY [s] = 0.;              // block
         y = _lev * _wet * _dcY [s];
         if (_gThr > 0.)  y *= _gAmp [s];
         (s ? mR : mL) [i] += y;
      }
   }
};


class Comp {                           // compressor - evens out loud n soft
// level (peak, louder of L,R so the image stays put) over the threshold
// gets turned down 4:1.  soft knee, 6 dB.  then makeup gain:  peaks at
// -14 dB come out where they went in, quieter comes up.
// cpAtk is how long till it grabs - slow lets the pick snap thru.
// an "insert" fx
   real _frq, _thr, _mk, _atk, _rel,   // threshold n makeup in dB, speeds
        _gr;                           // gain reduction now, dB
   smp  _wet;

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   _gr = 0.;   Amt (64);   Atk (64);   Rel (64);   Wet (127);}
   void Wipe ()  {_gr = 0.;}

// params from CCs  (0-127)
   void Amt (ubyte v)                  // threshold 0 to -40 dB
   {  _thr = -40. * v / 127.;
      _mk  = (_thr < -14.) ? ((-14. - _thr) * 0.75) : 0.;
   }
   void Atk (ubyte v)                  // .1 - 100 ms
   {  _atk = 1. - exp (-1. / (0.0001 * pow (1000., v / 127.) * _frq));  }
   void Rel (ubyte v)                  // 20 ms - 1 s
   {  _rel = 1. - exp (-1. / (0.02   * pow (50.,   v / 127.) * _frq));  }
   void Wet (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real l, o, g;
      for (ubyt4 i = 0;  i < nFr;  i++) {
         l = fabs (iL [i]);   if (fabs (iR [i]) > l)  l = fabs (iR [i]);
         o = 20. * log10 (l + 1e-6) - _thr;       // dB over threshold
         if      (o <= -3.)  g = 0.;              // 4:1 above the knee
         else if (o <   3.)  g = 0.75 * (o + 3.) * (o + 3.) / 12.;
         else                g = 0.75 * o;
         _gr += ((g > _gr) ? _atk : _rel) * (g - _gr);
         if (_gr < 1e-9)  _gr = 0.;
         g = _wet * pow (10., (_mk - _gr) / 20.);
         mL [i] += g * iL [i];
         mR [i] += g * iR [i];
      }
   }
};


class Phaser {                         // 70s swirl, like an MXR Phase 90
// 4 allpass filters in a row shift the sound's phase, more n more as freq
// goes up.  mixed w the unshifted sound, 2 notches cancel out, n a sine
// lfo sweeps em up n down.  feedback sharpens em.  R's lfo is 1/4 cycle
// behind L's so it swirls across.  adds to the sound, like chorus - so
// our out is the phased sound minus the dry that's comin anyway
   real _frq, _lfo, _lfoInc, _dep,     // lfo phase, inc, octaves each way
        _x [2][4], _y [2][4], _fbS [2];     // allpass ins n outs, last out
   smp  _fb, _wet;

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   _lfo = 0.;
      Rate (50);   Depth (90);   FdBk (30);   Wet (127);   Wipe ();
   }
   void Wipe ()
   {  MemSet (_x, 0, sizeof (_x));   MemSet (_y, 0, sizeof (_y));
      _fbS [0] = _fbS [1] = 0.;
   }

// params from CCs  (0-127)
   void Rate  (ubyte v)                // .05 - 10 Hz
   {  _lfoInc = 2. * M_PI * 0.05 * pow (200., v / 127.) / _frq;  }
   void Depth (ubyte v)  {_dep = v / 127. * 2.;}       // 0 - 2 octaves
   void FdBk  (ubyte v)  {_fb  = v / 127. * 0.8;}      // 0 - .8
   void Wet   (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real a, t, v, o, n, d, c = 1. - 0.75 * _fb;    // c keeps peaks sane
      for (ubyt4 i = 0;  i < nFr;  i++) {
         for (ubyte s = 0;  s < 2;  s++) {
            t = tan (M_PI * 600. * pow (2.,
                           _dep * sin (_lfo - (s ? M_PI / 2. : 0.))) / _frq);
            a = (t - 1.) / (t + 1.);
            d = (s ? iR : iL) [i];
            v = n = d + _fb * _fbS [s] + 1e-18;
            for (ubyte k = 0;  k < 4;  k++) {
               o = a * v + _x [s][k] - a * _y [s][k];
               _x [s][k] = v;   _y [s][k] = o;   v = o;
            }
            _fbS [s] = v;
            (s ? mR : mL) [i] += _wet * (c * (n + v) - d);
         }
         if ((_lfo += _lfoInc) > 2. * M_PI)  _lfo -= 2. * M_PI;
      }
   }
};


class Wah {                            // auto wah - the harder ya play the
// more it opens.  the input's level sweeps a bandpass (Andy Simper's SVF
// like our per voice filter) up to 3 octaves above waFrq, like a foot
// rockin a wah pedal.  a lil lowpass mixed in keeps some body.
// an "insert" fx
   real _frq, _sens, _lo, _k,          // gain on level, rest freq, 1/Q
        _atk, _rel, _env,              // follower speeds n level
        _ic1 [2], _ic2 [2];            // filter state
   smp  _wet;

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   _atk = 1. - exp (-1. / (0.004 * frq));       // 4 ms
      Sens (64);   Frq (42);   Res (70);   Rel (50);   Wet (127);   Wipe ();
   }
   void Wipe ()
   {  _env = 0.;   for (ubyte s = 0;  s < 2;  s++)  _ic1 [s] = _ic2 [s] = 0.;  }

// params from CCs  (0-127)
   void Sens (ubyte v)                 // all the way open at 0 to -36 dB
   {  _sens = v ? pow (10., 36. * v / 127. / 20.) : 0.;  }
   void Frq  (ubyte v)  {_lo = 150. * pow (5., v / 127.);}       // 150 - 750
   void Res  (ubyte v)  {_k  = 1. / pow (10., v / 127.);}        // Q 1 - 10
   void Rel  (ubyte v)                 // 30 - 800 ms
   {  _rel = 1. - exp (-1. / (0.03 * pow (80. / 3., v / 127.) * _frq));  }
   void Wet  (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   { real l, g, a1, a2, a3, v0, v1, v2, v3;
      for (ubyt4 i = 0;  i < nFr;  i++) {
         l = fabs (iL [i]);   if (fabs (iR [i]) > l)  l = fabs (iR [i]);
         l *= _sens;          if (l > 1.)  l = 1.;
         _env += ((l > _env) ? _atk : _rel) * (l - _env);
         if (_env < 1e-9)  _env = 0.;
         g  = tan (M_PI * _lo * pow (2., 3. * _env) / _frq);
         a1 = 1. / (1. + g * (g + _k));   a2 = g * a1;   a3 = g * a2;
         for (ubyte s = 0;  s < 2;  s++) {
            v0 = (s ? iR : iL) [i] + 1e-18;
            v3 = v0 - _ic2 [s];
            v1 = a1 * _ic1 [s] + a2 * v3;                        // band
            v2 = _ic2 [s] + a2 * _ic1 [s] + a3 * v3;             // low
            _ic1 [s] = 2. * v1 - _ic1 [s];
            _ic2 [s] = 2. * v2 - _ic2 [s];
            (s ? mR : mL) [i] += _wet * (2.4 * sqrt (_k) * v1 + 0.3 * v2);
         }
      }
   }
};


class Crush {                          // bitcrush - old game console, sampler
// holds each smp till the lower rate's next one (makes metallic tones),
// then rounds it to fewer levels (makes grit).  no smoothin on purpose.
// levels are spread over +-.35, about as loud as a channel gets, so a few
// bits still do somethin.  rounds to 0 so silence stays silent.
// an "insert" fx
   real _frq, _stp, _inc, _pos,        // level step, rate / _frq, phase
        _hL, _hR;                      // held smps
   smp  _wet;

public:
   void Init (ubyt4 frq)
   {  _frq = frq;   Amt (98);   Rate (59);   Wet (127);   Wipe ();  }
   void Wipe ()  {_pos = 1.;   _hL = _hR = 0.;}

// params from CCs  (0-127)
   void Amt  (ubyte v)                 // 16 - 3 bits
   {  _stp = 0.35 * pow (2., 1. - (16. - 13. * v / 127.));  }
   void Rate (ubyte v)                 // all of em down to 1/48 (1k Hz)
   {  _inc = pow (48., v / -127.);  }
   void Wet  (ubyte v)  {_wet = v / 127.;}

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR, ubyt4 nFr)
   {  for (ubyt4 i = 0;  i < nFr;  i++) {
         if ((_pos += _inc) >= 1.) {
            _pos -= 1.;   if (_pos >= 1.)  _pos = 0.;
            _hL = _stp * floor (iL [i] / _stp + 0.5);
            _hR = _stp * floor (iR [i] / _stp + 0.5);
         }
         mL [i] += _wet * _hL;
         mR [i] += _wet * _hR;
      }
   }
};


struct FxPre {                         // fx preset - a line of fx.txt
   WStr  nm;                           //   or fx_ch.txt
   ubyte s [3], rte, lvl, mix, n;      // slot fx, route, level, mix, #sets
   ubyte prm [24], v [24];             // settings:  FP_ param n valu
};


class FxEng {                          // our engines - 1 of each
// FxProc n FxChn put em in slots.  Set () hits the engine a param's for
protected:
   ubyt4  _nFr;
   Delay   _dly;
   Reverb  _rv;
   Chorus  _cho;
   EQ      _eq;                        // inserts
   Exciter _xc;
   Dist    _ds;
   Comp    _cmp;
   Phaser  _pha;                       // (adds, like chorus)
   Wah     _wah;
   Crush   _cru;

   void Run (ubyte fx, smp *iL, smp *iR, smp *oL, smp *oR)   // run 1 slot
   {  switch (fx) {
         case FX_DLY:  _dly.Mix (iL, iR, oL, oR, _nFr);   break;
         case FX_PLT:  _rv.Mix  (iL, iR, oL, oR, _nFr);   break;
         case FX_CHO:  _cho.Mix (iL, iR, oL, oR, _nFr);   break;
         case FX_EQ:   _eq.Mix  (iL, iR, oL, oR, _nFr);   break;
         case FX_XC:   _xc.Mix  (iL, iR, oL, oR, _nFr);   break;
         case FX_DS:   _ds.Mix  (iL, iR, oL, oR, _nFr);   break;
         case FX_CMP:  _cmp.Mix (iL, iR, oL, oR, _nFr);   break;
         case FX_PHA:  _pha.Mix (iL, iR, oL, oR, _nFr);   break;
         case FX_WAH:  _wah.Mix (iL, iR, oL, oR, _nFr);   break;
         case FX_CRU:  _cru.Mix (iL, iR, oL, oR, _nFr);   break;
      }
   }

   static bool Ins (ubyte fx)          // insert fx?  (shapes, not adds)
   {  return (fx == FX_EQ)  || (fx == FX_XC) || (fx == FX_DS) ||
             (fx == FX_CMP) || (fx == FX_WAH) || (fx == FX_CRU);
   }

   void WipeBut (ubyte *s, ubyte ns)   // wipe fx not in s[] so they
   { bool u [FX_N];                    // start fresh later
      MemSet (u, 0, sizeof (u));
      for (ubyte i = 0;  i < ns;  i++)  if (s [i] < FX_N)
                                              u [s [i]] = true;
      if (! u [FX_DLY])  _dly.Wipe ();
      if (! u [FX_PLT])  _rv.Wipe ();
      if (! u [FX_CHO])  _cho.Wipe ();
      if (! u [FX_EQ])   _eq.Wipe ();
      if (! u [FX_XC])   _xc.Wipe ();
      if (! u [FX_DS])   _ds.Wipe ();
      if (! u [FX_CMP])  _cmp.Wipe ();
      if (! u [FX_PHA])  _pha.Wipe ();
      if (! u [FX_WAH])  _wah.Wipe ();
      if (! u [FX_CRU])  _cru.Wipe ();
   }

   void EngInit (ubyt4 frq, ubyt4 nFr)
   {  _nFr = nFr;
      _dly.Init (frq);   _rv.Init (frq);   _cho.Init (frq);
      _eq.Init (frq);    _xc.Init (frq);   _ds.Init (frq);
      _cmp.Init (frq);   _pha.Init (frq);  _wah.Init (frq);
      _cru.Init (frq);
   }

   void EngQuit ()  {_dly.Quit ();   _rv.Quit ();   _cho.Quit ();}

public:
   void Set (ubyte prm, ubyte v)       // a setting (from preset or fxData)
   {  switch (prm) {
         case FP_RTYP:  _rv.Type    (v);  break;
         case FP_RSIZ:  _rv.Size    (v);  break;
         case FP_TIME:  _rv.Decay   (v);  break;
         case FP_DAMP:  _rv.Damp    (v);  break;
         case FP_PRE:   _rv.PreDly  (v);  break;
         case FP_RLVL:  _rv.Wet     (v);  break;
         case FP_CRATE: _cho.Rate   (v);  break;
         case FP_CDEP:  _cho.Depth  (v);  break;
         case FP_CDLY:  _cho.Dly    (v);  break;
         case FP_CFB:   _cho.FdBk   (v);  break;
         case FP_CLVL:  _cho.Wet    (v);  break;
         case FP_DTIML: _dly.Time   (0, v);  break;
         case FP_DTIMR: _dly.Time   (1, v);  break;
         case FP_DFB:   _dly.FdBk   (v);  break;
         case FP_DLVL:  _dly.Wet    (v);  break;
         case FP_EQLF:  _eq.LoF     (v);  break;
         case FP_EQLG:  _eq.LoG     (v);  break;
         case FP_EQHF:  _eq.HiF     (v);  break;
         case FP_EQHG:  _eq.HiG     (v);  break;
         case FP_EQLV:  _eq.Wet     (v);  break;
         case FP_XFRQ:  _xc.Frq     (v);  break;
         case FP_XAMT:  _xc.Amt     (v);  break;
         case FP_XLVL:  _xc.Wet     (v);  break;
         case FP_DAMT:  _ds.Amt     (v);  break;
         case FP_DTON:  _ds.ToneV   (v);  break;
         case FP_DLVL2: _ds.Wet     (v);  break;
         case FP_DTYP:  _ds.Type    (v);  break;
         case FP_DGAT:  _ds.Gate    (v);  break;
         case FP_CAMT:  _cmp.Amt    (v);  break;
         case FP_CATK:  _cmp.Atk    (v);  break;
         case FP_CREL:  _cmp.Rel    (v);  break;
         case FP_CPLV:  _cmp.Wet    (v);  break;
         case FP_PRAT:  _pha.Rate   (v);  break;
         case FP_PDEP:  _pha.Depth  (v);  break;
         case FP_PFB:   _pha.FdBk   (v);  break;
         case FP_PLVL:  _pha.Wet    (v);  break;
         case FP_WSEN:  _wah.Sens   (v);  break;
         case FP_WFRQ:  _wah.Frq    (v);  break;
         case FP_WRES:  _wah.Res    (v);  break;
         case FP_WREL:  _wah.Rel    (v);  break;
         case FP_WLVL:  _wah.Wet    (v);  break;
         case FP_BAMT:  _cru.Amt    (v);  break;
         case FP_BRAT:  _cru.Rate   (v);  break;
         case FP_BLVL:  _cru.Wet    (v);  break;
      }
   }
};


class FxProc: public FxEng {           // 1 DPM style fx processor
// 2 slots, a n b, each runnin one of our fx (or none).  route:
//    0 ser - b gets the send + a's out.  out = a + b  (echoes get reverb)
//            but if a or b is an "insert" fx (eq, exciter, dist) it's a
//            chain:  b gets just a's out.  out = b if b's an insert (it
//            shapes a) else a + b  (like dist then its echoes).
//    1 par - a n b both get the send.    out = a + b
// all stereo:  send L,R in, every fx keeps L n R apart
// out * _lvl gets added into syn's mix.  each FxProc has its own fx so
// both can run a plate (or whatever) at once
   ubyte  _a, _b, _rte;                // slot fx, route
   smp    _lvl;
   smp   *_aL, *_aR, *_bInL, *_bInR,   // bufs:  a's out, b's in, our out
         *_oL, *_oR;

   bool Has (ubyte fx)  {return (_a == fx) || (_b == fx);}

public:
   void Init (ubyt4 frq, ubyt4 nFr)
   {  EngInit (frq, nFr);
      _aL   = new smp [nFr];   _aR   = new smp [nFr];
      _bInL = new smp [nFr];   _bInR = new smp [nFr];
      _oL   = new smp [nFr];   _oR   = new smp [nFr];
      _a = _b = FX_NONE;   _rte = 0;   _lvl = 1.;
   }

   void Quit ()
   {  EngQuit ();
      delete [] _aL;     delete [] _aR;
      delete [] _bInL;   delete [] _bInR;
      delete [] _oL;     delete [] _oR;
   }

   void Pick (ubyte a, ubyte b, ubyte rte)               // slots n route
   { ubyte s [2];
      _a = s [0] = a;   _b = s [1] = b;   _rte = rte;
      WipeBut (s, 2);
   }

   void Lvl (ubyte v)  {_lvl = v / 127.;}                // fx1Lvl,fx2Lvl

   void Load (FxPre *p)                // use a preset (route, level too)
   {  Pick (p->s [0], p->s [1], p->rte);   Lvl (p->lvl);
      for (ubyte i = 0;  i < p->n;  i++)  Set (p->prm [i], p->v [i]);
   }

   void Mix (smp *iL, smp *iR, smp *mL, smp *mR)
   { ubyt4 i, sz = _nFr * sizeof (smp);
      if ((_a == FX_NONE) && (_b == FX_NONE))  return;
      MemSet (_aL, 0, sz);   MemSet (_aR, 0, sz);
      MemSet (_oL, 0, sz);   MemSet (_oR, 0, sz);
      Run (_a, iL, iR, _aL, _aR);
      if ((_rte == 0) && (_a != FX_NONE) && (_b != FX_NONE) &&
          (Ins (_a) || Ins (_b))) {    // ser w an insert:  chain
         Run (_b, _aL, _aR, _oL, _oR); // b gets just a's out
         if (! Ins (_b))               // out = b  + a if b's not an insert
            for (i = 0;  i < _nFr;  i++)  {_oL [i] += _aL [i];
                                           _oR [i] += _aR [i];}
      }
      else {
         if (_rte == 0) {              // ser:  b gets send + a's out
            for (i = 0;  i < _nFr;  i++)  {_bInL [i] = iL [i] + _aL [i];
                                           _bInR [i] = iR [i] + _aR [i];}
            Run (_b, _bInL, _bInR, _oL, _oR);
         }
         else
            Run (_b, iL, iR, _oL, _oR);
         for (i = 0;  i < _nFr;  i++)  {_oL [i] += _aL [i];   // out = a + b
                                        _oR [i] += _aR [i];}
      }
      for (i = 0;  i < _nFr;  i++)  {mL [i] += _lvl * _oL [i];
                                     mR [i] += _lvl * _oR [i];}
   }
};


class FxChn: public FxEng {            // a channel's insert chain
// up to 3 slots, always series:  each slot gets the one before's out.
//    insert fx (eq, exciter, dist):  slot out = fx out
//    others (delay, chorus, reverb):  slot out = slot in + fx out
//                                     (so dist > delay keeps the amp)
// final = in * (1 - mix) + chain out * mix      (mix from fxChMix)
// Syn's voices on our channel mix into _bL,_bR (after pan) n Syn::Render
// runs us on it in place, then does the channel's dry n sends.
// idle skip:  no voices fed us n our out stayed under -100 dB fer 100 ms
// => we stop runnin (n our buf stays 0) till a voice feeds us again
   ubyte  _s [3];                      // slot fx
   bool   _fed, _idle;                 // voice mixed in this buf?  skippin?
   ubyt4  _quiet, _qtFr;               // quiet frames in a row, max b4 idle
   smp   *_dL, *_dR,                   // bufs:  dry copy, 2 work bufs
         *_wL [2], *_wR [2];

public:
   smp   *_bL, *_bR;                   // channel buf (voices add in here)

   void Init (ubyt4 frq, ubyt4 nFr)
   {  EngInit (frq, nFr);
      _qtFr = frq / 10;                // 100 ms
      _bL = new smp [nFr];   _bR = new smp [nFr];
      _dL = new smp [nFr];   _dR = new smp [nFr];
      for (ubyte w = 0;  w < 2;  w++)
         {_wL [w] = new smp [nFr];   _wR [w] = new smp [nFr];}
      MemSet (_bL, 0, nFr * sizeof (smp));
      MemSet (_bR, 0, nFr * sizeof (smp));
      Pick (FX_NONE, FX_NONE, FX_NONE);
   }

   void Quit ()
   {  EngQuit ();
      delete [] _bL;   delete [] _bR;   delete [] _dL;   delete [] _dR;
      for (ubyte w = 0;  w < 2;  w++)  {delete [] _wL [w];
                                        delete [] _wR [w];}
   }

   void Pick (ubyte a, ubyte b, ubyte c)                 // slots
   {  _s [0] = a;   _s [1] = b;   _s [2] = c;
      WipeBut (_s, 3);
      _fed = false;   _idle = true;   _quiet = 0;
   }

   void Feed ()  {_fed = true;   _idle = false;}         // voice mixed in

   void Load (FxPre *p)                // use a chain preset (mix is Syn's)
   {  Pick (p->s [0], p->s [1], p->s [2]);
      for (ubyte i = 0;  i < p->n;  i++)  Set (p->prm [i], p->v [i]);
   }

   bool Mix (ubyte mix)                // run on _bL,_bR in place
   // false if idle (skipped - _bL,_bR still all 0)
   { ubyt4 i, sz = _nFr * sizeof (smp);
     ubyte k, w = 0;
     smp   m = mix / 127., *iL = _dL, *iR = _dR, *oL, *oR, pk = 0.;
     bool  fed = _fed;
      _fed = false;
      if (_idle)  return false;
      MemCp (_dL, _bL, sz);   MemCp (_dR, _bR, sz);
      for (k = 0;  k < 3;  k++)  if (_s [k] != FX_NONE) {
         oL = _wL [w];   oR = _wR [w];   w ^= 1;
         MemSet (oL, 0, sz);   MemSet (oR, 0, sz);
         Run (_s [k], iL, iR, oL, oR);
         if (! Ins (_s [k]))
            for (i = 0;  i < _nFr;  i++)  {oL [i] += iL [i];
                                           oR [i] += iR [i];}
         iL = oL;   iR = oR;           // next slot gets our out
      }
      for (i = 0;  i < _nFr;  i++) {
         _bL [i] = (1. - m) * _dL [i] + m * iL [i];
         _bR [i] = (1. - m) * _dR [i] + m * iR [i];
      }
      if (fed)  _quiet = 0;            // tail done?  go idle
      else {
         for (i = 0;  i < _nFr;  i++) {
            if (fabs (_bL [i]) > pk)  pk = fabs (_bL [i]);
            if (fabs (_bR [i]) > pk)  pk = fabs (_bR [i]);
         }
         if (pk < 1e-5) {
            if ((_quiet += _nFr) >= _qtFr)  _idle = true;
         }
         else  _quiet = 0;
      }
      return true;
   }
};
