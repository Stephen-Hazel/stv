// syn.h - easy(ish) software synthesizer
//         .WAV files for instrument sounds

#pragma once
#include "os.h"
#include "midi.h"
#include "snd.h"
#include "wav.h"
#include "math.h"                      // no gettin around reals with synths

#define TRX(...)  if(Sy._trx)DBG(__VA_ARGS__)    // TRC local to syn

typedef ubyt8 phase;                   // hi ubyt4 is int pos, lo ubyt4 is fract

const ubyt2 MID14 = 64 << 7;           // mid point of a midi 14 bit int (pBnd)

#include "synfx.h"                     // effects: reverb, chorus, etc

struct Channel {
   ubyte hold, snd;
   ubyt2 pBnd;
   ubyte pBnR, pStp,
         fCut, fRes, vCut, vol, pan,
         fx1, fx2, dry,                // fx send levels, dry level
         fxCh, fxChMix,                // insert chain # (0 none), its mix
         fxDest, fxParm,               // where fxData goes, what param
         glide, glRate, glFrom,        // prev note, portam on/off, rate, fr key
         nNt, pNt, x [12];             // nt,tm shift reg to set pNt right
   ubyt4 nTm;
   FxChn *fxc;                         // our insert chain (in Syn's pool)
   BStr  env;
   void Init ();
   void Dump ();
};

struct Sample {                        // stereo .WAVs get split to L,R samples
public:
   TStr  fn;                           // _k,_v prefix n _l/_r suffix
   ubyt4 pos, lpBgn, len,  frq;        // lpBgn==len means no loop
   ubyte mnKey, mxKey, mnVel, mxVel,   // ranges for midi key,vel to pick sample
         lr, key, cnt;                 // 0=left 1=right 2=mono, pitch center
   void Dump (bool dr);
};

class Sound {                          // a dir of.WAV files - stereo or mono
public:
   TStr  _nm,                //                     Piano_AcousticGrand_Bank
         _pa;                // .../device/syn/Bank/Piano_AcousticGrand
   bool  _xFrq, _xRls;       // unpitched;  no release on ntUp (can't be looped)
   ubyt4 _siz;               // #samples of all WAVs
   Sample *_smp;             // alloc'd
   ubyt2  _nSmp;

   Sound (char *snd, ubyte dKey = 128);
  ~Sound ();
   bool  LoadFmt (char *wfn, ubyte ky, ubyte vl);
   ubyt4 LoadDat (ubyt4 pos);
   void  Dump ();
};
//______________________________________________________________________________
class LPF {                            // low pass filter (per voice)
   bool  init;
   ubyt4 inc;
   smp   cut,  res,                    // cutoff frequency, resonance params
        pCut, pRes, gain,              // prev cut;  gain derived from res
         a1,    a2,    b1,    b2,
         a1Inc, a2Inc, b1Inc, b2Inc,
         hist1, hist2;                 // buffer past calcs
public:
   void Init ();
   void Cut (smp c);
   void Res (smp r);
   smp  Mix (smp smp);
};
//______________________________________________________________________________
struct Glide {                         // cool modulation on freq
   smp  ofs, inc;
   void Init (ubyte cid, ubyte key);
   char Mix ();
};
//______________________________________________________________________________

// first, our envelope config with each named env and it's stages
struct EnvCfg {
   WStr  nm;                           // my name
   ubyte dst;                          // which voice param is mod'd (oStep,etc)
   ubyt2 stg;                          // stage id#
};
struct EnvStg {
   ubyt4 dur;                          // songtime dur;  0 for last stage
   smp   lvl,                          // starting level, ending at next stg lvl
         crv,                          // .0001 mostly exponential -
// ...calc'd:                                16 mostly linear  (neg means sin)
         nper,                         // # periods (buffers) dur in given tempo
         mul,                          // running exponential curve calc
         add;                          //    (>0 means loop me)
   sbyte dir;                          // +1 increasing level, -1 decr
   bool  ran;                          // lvl random per note (lvl = range)
};


class Env {   // next, one envelope operating
public:
   ubyte   id, cid, dst;               // pos in Sy._env[], voice parm we hit
   EnvStg *stg;
   ubyte   lvlX, durX;                 // x* ctrls that mod me
   smp           dx;                   // last durX val to see if it changes
   ubyte   s;                          // which stg # we're on
   ubyt4   p;                          // period buffer we're on - just incs
   smp     lvl;                        // output level
   void ReDur ();
   void Init (ubyte id, ubyte cid, char *mod = nullptr,
              EnvStg *buf = nullptr, ubyte *nBuf = nullptr);
   smp  Mix ();
   bool End ()  {return stg [s].dur == 0;}
   void SetStg (sbyte st)   {s = st;}
};


class EnvO {  // a full set of envelopes operating on the voice
public:
   Arr<Env,16> e;  // envelope array
   EnvStg rs [16]; // stage copies fer envs w ran levels
   ubyte  nRs;
   smp  o [6];     // output for oStp=0 oCnt=1 fCut=2 fRes=3 amp=4 pan=5
   bool x [6];     // was voice dest set?
   void  Init (ubyte cid, char *es);   // init array of envs - es
   char *Mix  (char r = '\0');         // run em all to o[]
   void  Dump ();
   bool  RelEnd ()  {return e [e.Ln-1].End ();}  // done w release envelope?
   smp   oStp ()    {return x [0] ? o [0] : 0.;} // if set return o else default
   smp   oCnt ()    {return x [1] ? o [1] : 0.;}
   smp   fCut ()    {return x [2] ? o [2] : 1.;}
   smp   fRes ()    {return x [3] ? o [3] : 0.;}
   smp   amp  ()    {return x [4] ? o [4] : 1.;}
   smp   pan  ()    {return x [5] ? o [5] : 0.;}
};
//______________________________________________________________________________
class Voice {
public:                                // Core stuph:
   char     _on;                       // \0=free, d=down, h=hold(NOff but sust)
                                       //          r=release(amp curve to 0)
   ubyte    _ch;                       // channel num n ptr
   Channel *_c;
   ubyte    _key, _vel;                // key and velocity of note on
   ubyt4    _no,  _nPer;               // voice # I am, periods since Bgn
   ubyt2    _pos;                      // my spot in syn _vc[]
   Sound   *_snd;                      // Oscillator:
   Sample  *_smp;                      // which wav of instrument wav set
   bool     _looped;                   // hit end of rep'ing loop for 1st time?
   phase    _phase,                    // pos w/in our sample
            _phInc;                    // amt we scoot pos per output sample

   SVF      _flt;                      // Filter: lowpass one for eeevery voice

   smp      _amp, _panL, _panR;        // Amp n Pan

   EnvO     _eo;                       // envs out: oStp oCnt fCut fRes amp pan
   Glide    _gl;                       // doin glide? (portamento) pitch offset

   void  Init ();
   void  Bgn  (ubyte ch, ubyte k, ubyte v, Sound *s, Sample *sm, char *es,
               ubyt4 no, ubyt2 pos);
   void  Rels ();
   void  End  ();
   void  ReFrq (), ReFlt (), ReAmp (), RePan (), Re (char todo);
   void  Dump  ();

   ubyt4 Osc ();                       // tough part (sample=>interpolation buf)
   void  Mix ();                       // guts - cook up next sound card buf
};
//______________________________________________________________________________
struct SInfo  {ubyt4 time;   ubyt2 tmpo;   ubyte bt, sb;}; // song info fer syn


class Syn: public QObject {
   Q_OBJECT

public:
   char    _wav;                       // to .wav?  else live to sound card
   SndO    _sn;                        // sound device that asks us fo samples
   ubyt4   _frq, _nFr;                 // sound params everybody needz
   smp    *_smp;         ubyt4 _nSmp;  // buf o samples for all sounds' wavs
   Sound  *_snd [128];   ubyte _nSnd;  // melodic sounds (pitched)
   Sound  *_drm [128];                 // percussive   (UNpitched)
   Channel _chn [128];                 // midi chans: "canvases" for voices
   Arr<EnvStg,128> _stg;               // envelope bank with arr of stages per
   Arr<EnvCfg,64>  _env;
   Voice   _vc  [256];   ubyt2 _nVc;   // voice per (mono) sample in use
   ubyte   _maxChn;                    // max channel sequencer uses
   ubyt2   _maxVc;                     // #used, max we ever used
   smp     _maxLvl;                    // max level we ever did
   ubyt4   _dth, _vcNo;                // dither pos, count of voices so far
   ubyt4   _ranSd, _ranNt;             // env ran:  seed, this note's seed
   smp    *_intp, *_mixL, *_mixR;      // bufs: interpolation, mix left n right
   smp    *_fx1L, *_fx1R,              // fx send bufs (stereo, after pan)
          *_fx2L, *_fx2R;
   FxProc  _fx [2];                    // fx processors on _fx1L,R _fx2L,R
   Arr<FxPre,64>   _fxPre;             // fx preset bank from fx.txt
   FxChn   _fxc [16];                  // insert chain pool
   ubyte   _fxcCh [16];                // ...chain's channel (0xFF = free)
   Arr<FxPre,64>   _fxChn;             // chain preset bank from fx_ch.txt

   ThLock  _lok;                       // lock - so i don't step on _sn
   bool    _trx;                       // syn specific TRX  like TRC
   SInfo   _in;

   void  Init (char wav = '\0'),  Quit ();
   void  PutWav (sbyt2 *out, ubyt4 len);
   void  Render ();

   void  LoadEnv ();
   void  LoadFx  ();
   void  LoadFxF (const char *fn, Arr<FxPre,64> *pr, bool ch);
   void  FxChSet (ubyte ch, ubyte v);
   void  WipeSnd ();
   void  LoadSnd (TStr *snd, ubyte maxch);

   void  NOff (ubyte ch, ubyte key, ubyte vel);
   void  NtOn (ubyte ch, ubyte key, ubyte vel, char *es);

   void  UnHold (ubyte ch);
   void  AllVc  (ubyte ch, char todo);

   sbyt2 r2i  (smp r, smp dth);
   void  Put  (ubyte ch = 0, ubyt2 c = 0, ubyte v = 0, ubyte v2 = 0,
               char *es = nullptr);
   void  Tell (SInfo *in)  {MemCp (& _in, in, sizeof (_in));}

   static ubyt4 Mix (smp *buf, ubyt4 nFr, ubyt4 maxFr);

   void  Dump (char x = '\0');
};
extern Syn Sy;                         // that's me
