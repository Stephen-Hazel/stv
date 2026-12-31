// syn.cpp - easy(ish) softsynth based on plain jane .WAVs

#include "syn.h"

Syn Sy;                                // welp, that's everything...

static char *R2Str (smp f, char *s)  // fer dbg - no exp, 6 decimals
{ bool  neg;
  ubyt4 i, ln;
  TStr  t;
   neg = (f < 0.) ? true : false;   if (neg) f = -f;
   i = (ubyt4)f;   f -= (smp)i;
   StrFmt (t, "`06d", (ubyt4)(f*1000000.));
   while ((ln = StrLn (t)))  {if (t [--ln] == '0') t [ln] = '\0';   else break;}
   return StrFmt (s, "`s`d`s`s", neg?"-":"", i, *t?".":"", t);
}

static smp Str2R (char *s)
{ QString st = s;
  bool ok;
  smp r = st.toDouble (& ok);
   return ok ? r : 0.0;
}

// turn pesky midi values into nicer junk: bool, step, 0..1,  0..1 from bend,
//                                                    -1..1, -1..1 from bend
static bool  Mb  (ubyte c)                      {return c >= 64;}
static ubyte Mst (ubyte c, ubyte max)           {return (ubyte)(max*c/127);}
static smp   Mu  (ubyte c)                      {return        (smp)c/127.;}
static smp   Mu2 (ubyt2 c)                      {return        (smp)c/16383.;}
static smp   Ms  (ubyte c)  {if (c == 0) ++c;   return ((smp)c-  64.)/  63.;}
static smp   Ms2 (ubyt2 c)  {if (c == 0) ++c;   return ((smp)c-8192.)/8191.;}


// lookup stufffff _____________________________________________________________
const ubyt4 MAX_DITHER = 48000;

static smp      Interp [256][2];       // interpolation coefficients
static void InitInterp ()              // 256 cuz hi byte of phase frac=> index
{  for (ubyt2 i = 0;  i < BITS (Interp);  i++) {
     smp x = (smp)i / (smp)BITS (Interp);
      Interp [i][0] = 1.0 - x;   Interp [i][1] = x;
   }
}

static smp      Dither [2][MAX_DITHER];     // per l/r channel
static void InitDither (void)               // rand smp btw -.999 and +.999
// add a smidge of randomness to limit truncation distortion goin real=>sbyt4
{ smp d, dp;                         // tricky - read up on ole google
  sbyt4 c, i;
   for (c = 0;  c < 2;  c++) {
      for (dp = 0., i = 0;  i < MAX_DITHER-1;  i++) {
         d = rand () / (smp)RAND_MAX - 0.5;
         Dither [c][i] = d - dp;   dp = d;
      }
      Dither [c][MAX_DITHER-1] = 0 - dp;
   }
}
                                       // conversion tables...
static smp Cnv_ct2hz [1200];          // cents to hz
static smp     Ct2Hz (smp ct)
{  if (ct <     0.) return (smp)    1.;
   if (ct <   900.) return (smp)    6.875 * Cnv_ct2hz [(sbyt4)(ct + 300)];
   if (ct <  2100.) return (smp)   13.75 * Cnv_ct2hz [(sbyt4)(ct -  900)];
   if (ct <  3300.) return (smp)   27.5 * Cnv_ct2hz [(sbyt4)(ct -  2100)];
   if (ct <  4500.) return (smp)   55.  * Cnv_ct2hz [(sbyt4)(ct -  3300)];
   if (ct <  5700.) return (smp)  110.  * Cnv_ct2hz [(sbyt4)(ct -  4500)];
   if (ct <  6900.) return (smp)  220.  * Cnv_ct2hz [(sbyt4)(ct -  5700)];
   if (ct <  8100.) return (smp)  440.  * Cnv_ct2hz [(sbyt4)(ct -  6900)];
   if (ct <  9300.) return (smp)  880.  * Cnv_ct2hz [(sbyt4)(ct -  8100)];
   if (ct < 10500.) return (smp) 1760.  * Cnv_ct2hz [(sbyt4)(ct -  9300)];
   if (ct < 11700.) return (smp) 3520.  * Cnv_ct2hz [(sbyt4)(ct - 10500)];
   if (ct < 12900.) return (smp) 7040.  * Cnv_ct2hz [(sbyt4)(ct - 11700)];
   if (ct < 14100.) return (smp)14080.  * Cnv_ct2hz [(sbyt4)(ct - 12900)];
   return                  (smp)    1.;
}

static smp Cnv_pan [513];              // 0..512 to pan (sin(0..PI/2)
static smp     Pan (smp p, ubyte lr)   // 0..255(256),256,257..512(256)
{ ubyt2 i;                             //        left,cnt,right
   if      (p < -1.) i = 0;
   else if (p >  1.) i = 512;
   else              i = (ubyt2) round (256+p*256);
   if (lr == 0)  i = 512 - i;          // 0..512 => 512..0
   return Cnv_pan [i];
}

static smp Cnv_sin [4096];             // 1/4 sin table lookup (other 3/4 calcd)
static smp     Sin (smp in, ubyte q = 0)    // q is quad of the full sin curve
{ ubyt2 i;
   if      (in < 0.) i = 0;
   else if (in > 1.) i = 4095;
   else              i = (ubyt2) round (in*4095.);
  smp o = Cnv_sin [(q & 0x01) ? (4095-i) : i];  // sin or cos (q1,2 default)
   if (q >= 2)  return -o;             // neg swing of sin/cos (q3,4)
   return o;
}

static void InitLookup ()
{ sbyt4 i;
  smp   x;
   for (i = 0;  i < BITS (Cnv_ct2hz);  i++)
                                Cnv_ct2hz [i] = (smp) pow (2., (smp) i / 1200.);
   x = M_PI/2. /   (BITS (Cnv_pan) - 1.);
   for (i = 0;  i < BITS (Cnv_pan);  i++)  Cnv_pan [i] = (smp) sin (i * x);
   x = M_PI/2. /   (BITS (Cnv_sin) - 1.);
   for (i = 0;  i < BITS (Cnv_sin);  i++)  Cnv_sin [i] = (smp) sin (i * x);
   InitInterp ();   InitDither ();
//TStr ts; for (i = 0; i < BITS (Cnv_sin); i++) DBG("sin `d=`s",
//                                                  i, R2Str (Cnv_sin[i],ts));
}
//______________________________________________________________________________
void Channel::Init ()                  // channels are easy as pie at least
{  hold = snd = pStp = fRes = vCut = glide = glRate = pNt = nNt = 0;
   pBnd = MID14;   pBnR = 2;   fCut = 127;   vol = 100;   pan = glFrom = 64;
   nTm = 0;   *env = '\0';   MemSet (x, 0, sizeof (x));
   fx1 = fx2 = 0;   dry = 127;
   fxCh = fxDest = fxParm = 0;   fxChMix = 127;   fxc = nullptr;
}

void Channel::Dump ()
{
TRX("   snd=`d hold=`d pBnd=`d pBnr=`d fCut=`d fRes=`d vCut=`d vol=`d pan=`d\n"
    "   glide=`d glRate=`d glFrom=`d nTm=`d nNt=`d pNt=`d\n"
    "   env=`s x1=`d x2=`d x3=`d x4=`d x5=`d x6=`d x7=`d\n"
    "   x8=`d x9=`d x10=`d x11=`d x12=`d",
        snd, hold, (int)MID14-pBnd, pBnR, fCut, fRes, vCut, vol, pan,
        glide, glRate, glFrom, nTm, nNt, pNt, env,
        x[0], x[1], x[2], x[3], x[4], x[5], x[6], x[7],
        x[8], x[9], x[10], x[11]);
}
//______________________________________________________________________________
// sounds and their samples
#define MAX_SAMP (88*20*2)             // max #stereo WAVs per sound
                                       // all piano keys - 20 velo grps
const  smp    MAXS4 = 2147483648.;
static TStr   WavFn [MAX_SAMP*2];      // hold sounds' wavs while loading
static Sample TSmp  [MAX_SAMP];        // sample is mostly just a data struct
                                       // (little code to it)
void Sample::Dump (bool dr)
{ TStr s, s1, s2;
   TRX("      key=`s-`s vel=`d-`d fn=`s",
       dr ? MDrm2Str(s1,mnKey) : MKey2Str(s1,mnKey),
       dr ? MDrm2Str(s2,mxKey) : MKey2Str(s2,mxKey), mnVel, mxVel, fn);
   TRX("      lr=`d lpBgn=`d len=`d pos=`d frq=`d key=`s cnt=`d",
       lr, lpBgn, len, pos, frq, dr ? MDrm2Str(s,key) : MKey2Str(s,key), cnt);
}


static int TSmCmp (void *p1, void *p2)
// find first numeric char and get oct,note from there to sort by
{ Sample *s1 = (Sample *)p1, *s2 = (Sample *)p2;
  int i;
   if ((i = s1->mxKey - s2->mxKey))  return i;
   if ((i = s1->mxVel - s2->mxVel))  return i;
   return   s1->lr    - s2->lr;
}


void Sound::Dump ()
{  TRX("   `s nSmp=`d siz=`d xFrq=`b xRls=`b",
       _nm,  _nSmp,  _siz,  _xFrq,  _xRls);
}


const smp SMP_GAIN = 3.16227766;       // +10dB:  sfz2syn levels to -26dB

ubyt4 Sound::LoadDat (ubyt4 pos)
// actually load each .WAV we found into smp buffer n offset our poss by len
{ TStr  fn, s1;
  Wav   w;
  sbyt4 si, lenD, s, p1 = pos;
  ubyt2 i;
  ubyte nby, flo, *p, a, b;
  smp   sr, max = 0.;
TRX("Sound::LoadDat pos=`d", pos);
   for (i = 0;  i < _nSmp;  i++) {
      StrFmt (fn, "`s/device/syn/`s/`s",  App.Path (s1, 'd'), _pa, _smp [i].fn);
      w.Load (fn);                     // already know it's there n ok
      _smp [i].pos   = pos;            // already got len,lr,key n vel ranges
      _smp [i].lpBgn = (w._loop && (! _xRls)) ? w._lBgn : w._len;
      _smp [i].key   = w._key;
      _smp [i].cnt   = w._cnt;
      _smp [i].frq   = w._frq;
      nby = w._byts;   flo = w._real;
TRX("   got smp `d/`d pos=`d", i, _nSmp, pos);
      for (p = & SC(ubyte *,w._mem) [((! w._mono) && (_smp [i].lr == 1))
                                     ? nby : 0],
           s = 0;  s < _smp [i].len;  s++) {
         if (flo)  {sr = (nby <= 4) ? *((float *)p) : *((double *)p);
                    p +=  nby;}
         else {
            si = 0;
            switch (nby) {             // single byte is weird; 2,3 similar; 4ez
               case 1:  si  = ((sbyt4)(*p++) - 128) << 24;   break;
               case 3:  si |= ((ubyt4)(*p++) <<  8);
               case 2:  si |= ((ubyt4)(a = *p++) << 16);
                        si |= ((ubyt4)(b = *p++) << 24);     break;
               case 4:  si  = *((sbyt4 *)p);   p += 4;       break;
            }
            sr = (smp)si / MAXS4;
//DBG("p=`d a=`u b=`u int=`d r=`s", pos, a, b, si, R2Str(sr,s1));
         }
         if (fabs (sr) > max)  max = fabs (sr);
         Sy._smp [pos++] = sr;
         if (! w._mono)  p += nby;
      }
   }
// sfz2syn levels each sound to the same loudness now so just a master gain
// (was scale into +/- 1.0 by peak which made sustained snds way too loud)
TStr s2;
   for (;  p1 < pos;  p1++) {
//DBG(" scale p=`d `s=>`s", p1, R2Str(Sy._smp [p1],s1),
//                              R2Str(Sy._smp [p1] * (1.0 / max),s2));
      Sy._smp [p1] *= SMP_GAIN;
   }
TRX("Sound::LoadDat max=`s  new pos=`d",  R2Str(max,s1), pos);
   return pos;
}


bool Sound::LoadFmt (char *wfn, ubyte ky, ubyte vl)
// load .WAV fmt chunk in prep.  get len,lr;  set mxKey,mxVel
// bump sound's _nSmp and _siz per len,lr (stereo is special)
//    _L, _R suffix means they're mono but should be paired up for stereo
{ TStr  fn, s1;
  char *e;
  Wav   w;
  Sample *s = & TSmp [_nSmp];
   StrCp (s->fn, wfn);
   StrFmt (fn, "`s/device/syn/`s/`s",  App.Path (s1, 'd'), _pa, s->fn);
   if ((e = w.Load (fn)) != nullptr)
      {DBG("Sound::LoadFmt `s: `s", fn, e);                   return false;}
   if ((_nSmp + (w._mono?1:2)) > BITS (TSmp))
      {DBG("Sound::LoadFmt  too many samples upon `s", fn);   return false;}
   s->mxKey = ky;   s->mxVel = vl;
   s->len   = (w._loop && (! _xRls)) ? w._lEnd+1 : w._len;
   _nSmp++;   _siz += s->len;
   if (w._mono)
      s->lr = StrSt (wfn, "_L.WAV") ? 0 :
             (StrSt (wfn, "_R.WAV") ? 1 : 2);
   else {
      s->lr = 0;   MemCp (s+1, s, sizeof (TSmp[0]));   s++;
      s->lr = 1;   _nSmp++;   _siz += s->len;
   }
   return true;
}


Sound::Sound (char *snd, ubyte dKey)
// list .WAVs of snd dir into WavFn[].  load each hdr  (load samples later)
{ Path  pa;
  ubyt4 nw,  i;
  TStr  s, s2, bnk;
  ubyte ky, vl, k1;
  ubyt2 ns = 0;
  char *p;
TRX("Sound::Sound _nSnd=`d snd=`s dKey=`s",
Sy._nSnd, snd, (dKey==128)?"(melo)":MDrm2Str(s2,dKey));
   _siz  = 0;
   _xFrq = _xRls = false;              // default to pitching n looping
   _nSmp = 0;   _smp = nullptr;   MemSet (TSmp, 0, sizeof (TSmp));

// set _nm,_pa n _xFrq,_xRls
   StrCp (_nm, snd);                   // ex: Piano_Clavinet_ssAria
   StrCp (s,   snd);
  ColSep c (s, 8, '_');
   StrCp (bnk, c.Col [c.Len-1]);       // last _ split thingy is bank
   StrCp (s, snd);   s [StrLn (s) - StrLn (bnk) - 1] = '\0';
   StrFmt (_pa, "`s/`s", bnk, s);      // ex: ssAria/Piano_Clavinet
   i = StrLn (_pa);                    // special sound suffix - drum,hold,clip
   if (i > 5) {
   // snd w ~hold suffix=> no release ramp on ntUp, ~drum suffix=> un-pitched
   // ~clip suffix for both ^                    (or in a drum dir ^ )
      if ((! MemCm (_nm, "Drum/", 5)) ||
          (! MemCm (& _pa [i-5], "~drum", 5))) _xFrq = true;
      if  (! MemCm (& _pa [i-5], "~hold", 5))  _xRls = true;
      if  (! MemCm (& _pa [i-5], "~clip", 5))  _xFrq = _xRls = true;
   }
TRX("   _pa=`s xFrq=`b xRls=`b", _pa, _xFrq, _xRls);

// go thru each .WAV of the snd dir
// _k<note>_ in fn gives max key range
// _v<velo>_ in fn gives optional max velocity range
   nw = pa.FLst (StrFmt (s, "`s/device/syn/`s", App.Path (s2, 'd'), _pa),
                 WavFn, (ubyt2)BITS (WavFn));
   for (i = 0;  i < nw;  i++) {     // pull overrd smpKey,maxVel from WAV fns
      ky = vl = 0xFF;
      StrCp (s, WavFn [i]);
      for (p = s;  *p;  p++)
         if ( (StrLn (p) >= 5) && (! MemCm (p, "_k", 2)) &&
                                  (p [2] >= '0') && (p [2] <= '9') )
            {if ((k1 =           MKey (& p [2])) > 0)  ky = k1;   break;}
      if (dKey < 128)  ky = dKey;
      for (p = s;  *p;  p++)
         if ( (StrLn (p) >= 6) && (! MemCm (p, "_v", 2)) &&
                                  (p [2] >= '0') && (p [2] <= '9') )
            {if ((k1 = (ubyte)Str2Int (& p [2])) > 0)  vl = k1;   break;}

      if (! LoadFmt (s, ky, vl)) {     // rats!  shut this down to 0 samples
DBG("Sound::Sound - LoadFmt failed w snd=`s wav=`s", _nm, s);
         _smp = new Sample [1];   _nSmp = _siz = 0;
         return;
      }
   }
// sort then make key,vel ranges
   Sort (TSmp, _nSmp, sizeof (TSmp [0]), TSmCmp);
   for (i = 0;  i < _nSmp;  i++) {  // make key,vel ranges
      if (dKey < 128) {             // drums are ez (just velo rng)
         TSmp [i].mnKey = TSmp [i].mxKey = dKey;
         if      (i == 0)
              TSmp [i].mnVel = 0;
         else if (TSmp [i-1].mxVel == TSmp [i].mxVel)
              TSmp [i].mnVel = TSmp [i-1].mnVel;
         else TSmp [i].mnVel = TSmp [i-1].mxVel+1;
      }
      else {                        // melodic is finicky
         if (i && (TSmp [i-1].mxKey == TSmp [i].mxKey)) {
                                    // same key as last time?
            if (TSmp [i-1].mxVel == TSmp [i].mxVel)     // same vel too?
                  TSmp [i].mnVel = TSmp [i-1].mnVel;    // yep
            else  TSmp [i].mnVel = TSmp [i-1].mxVel+1;  // nope
            TSmp [i].mnKey = TSmp [i-1].mnKey;
         }
         else {                     // start new key
            TSmp [i].mnVel = 0;     // vel rng ez
            TSmp [i].mnKey = i ? TSmp [i-1].mxKey+1 : 0;
         }
      }
   }

// alloc em n make m permanent.  then we're all setup for LoadDat later.
   if (_nSmp == 0) {
DBG("Sound::Sound end - Snd=`s nSmp=0 :(", _nm, s);
      _smp = new Sample [1];   _nSmp = _siz = 0;
      return;
   }
   _smp = new Sample [_nSmp];   MemCp (_smp, TSmp, _nSmp*sizeof (Sample));
TRX("   nSmp=`d", _nSmp);
}


Sound::~Sound ()  {delete [] _smp;}
//______________________________________________________________________________
// low pass filter for each voice
void LPF::Cut (smp c)                 // cutoff frequency in absolute cents
// limit cut range n convert from cents to hz  (called once per buffer)
// rebuild coefficients if necessary           (1500-13500 ct => 20-20K hz)
{  cut = Ct2Hz (c);                    // (8000-13500 usable range tho)
   if      (cut > 0.45 * Sy._frq)  cut = 0.45 * Sy._frq;
   else if (cut < 5.)              cut = 5.;
   if ((fabs (cut - pCut) <= 0.01))  return;     // can we skip the grindin'...?

  smp omega = 2.*M_PI * (cut / Sy._frq);
  smp sinO  = sin (omega);
  smp cosO  = cos (omega);
  smp alpha = sinO / (2. * res);
  smp a0Inv = 1. / (1. + alpha);
  smp a1New = -2. * cosO   * a0Inv;
  smp a2New = (1. - alpha) * a0Inv;
  smp b1New = (1. - cosO)  * a0Inv * gain;
  smp b2New = b1New * 0.5;
//TStr t1,t2,t3,t4,t5,t6,t7,t8,t9,ts;
//DBG("cut=`s omega=`s sinO=`s cosO=`s alpha=`s "
//"a0Inv=`s a1=`s a2=`s b1=`s b2=`s",
//R2Str(cut,t1),R2Str(omega,t2),R2Str(sinO,t3),
//R2Str(cosO,t4),R2Str(alpha,t5),R2Str(a0Inv,ts),
//R2Str(a1,t6),R2Str(a2,t7),R2Str(b1,t8),R2Str(b2,t9));
   if (init)  {init = false;   inc = 0;   a1 = a1New;   a2 = a2New;
                                          b1 = b1New;   b2 = b2New;}
   else {
      inc = Sy._nFr;
      a1Inc = (a1New-a1) / inc;   a2Inc = (a2New-a2) / inc;
      b2Inc = (b2New-b2) / inc;   b1Inc = (b1New-b1) / inc;
   }
   pCut = cut;
}

void LPF::Res (smp r)                  // resonance (0-960 cB => 0-96 dB)
{  if ((fabs (res - pRes) <= 0.01))  return;

  smp x = r / 10.;                     // x is q_dB
   if      (x <  0.)  x =  0.;
   else if (x > 96.)  x = 96.;
   x -= 3.01;
   res  = pow (10., x / 20.);
   gain = 1. / sqrt (res);
   pRes = r;
   pCut = -1.;                         // force a cut re-Calc, too
}

void LPF::Init ()
{  init = true;   pCut = pRes = -1.;   hist1 = hist2 = 0.;   Res (0.);  }

smp LPF::Mix (smp s)                   // actually DO the filterin'
{  if (fabs (hist1) < 1e-20)  hist1 = 0.;     // (called once per sample)
  smp centerNode = s - a1*hist1 - a2*hist2;
  smp x =              b1*hist1 + b2*(centerNode + hist2);
   hist2 = hist1;   hist1 = centerNode;
   if (inc)  {inc--;   a1 += a1Inc;   a2 += a2Inc;
                       b1 += b1Inc;   b2 += b2Inc;}
//TStr t1,t2,t3,t4,t5,t6,t7,t8,t9;
//DBG("smp=`s x=`s centerNode=`s hist1=`s hist2=`s "
//"a1=`s a2=`s b1=`s b2=`s",
//R2Str(s,t1),R2Str(x,t2),R2Str(centerNode,t3),
//R2Str(hist1,t4),R2Str(hist2,t5),R2Str(a1,t6),R2Str(a2,t7),
//R2Str(b1,t8),R2Str(b2,t9));
   return x;
}
//______________________________________________________________________________
void Glide::Init (ubyte ch, ubyte key)
// glide (portamento) - tricky yet cool - scoot note freq from prev note
// get note we're comin from and it's offset to this key - ofs
// get #buffers to spread this ofs over - inc (per buffer)
{ Channel *c = & Sy._chn [ch];
  ubyte    pn = c->pNt;
   ofs = inc = 0.0;                    // no can do?
   if ((! Mb (c->glide)) || (! pn) || (pn == key) || (ch == 9))  return;

// ok, we're doin it !
   if (c->glFrom != 64)  pn = (ubyte)((ubyt2)key + c->glFrom - 64);
//TStr s1,s2;
//DBG("ch=`d glide `s => `s rate=`d",
//ch, MKey2Str(s1,pn), MKey2Str(s2,key), c->glRate);
   ofs = ((smp)pn - key) * 100.0;
//DBG("   ofs=`s inc=`s", R2Str(ofs,s1),R2Str(inc,s2));

// OLD/calc:  samp/sec / samp/buf => buf/sec so s4 buffers use 4 secs
//smp s4 = 4.0 * (smp)Sy._frq / Sy._nFr;
// inc = -ofs / (s4 * (c->glRate+1) / 128.0);    // not enough quick vals tho

// SHOISH - 4 periods per rate step startin at 20 - max of about 0.75 secs
   inc = -ofs / (20.0 + 4.0 * c->glRate);
}

char Glide::Mix ()
{  if (ofs == 0.)  return '\0';        // not doin or done?
   ofs += inc;                         // ma new dude
   if (inc > 0.)  {if (ofs >= 0.)  {ofs = 0.;  return 'e';}}    // e to dbg :/
   else            if (ofs <= 0.)  {ofs = 0.;  return 'e';}
   return 'y';
}
//______________________________________________________________________________
void Env::ReDur ()
// redo duration/period stuff with dx
// lvl,dur,crv => mul,add  per stg
// songtime_dur/192 beat / (tmpo beat/min * min/60 sec)
//    dur beat / (tmpo beat/60 sec)
//    dur beat * (60 sec/tmpo beat)
//    dur * 60 / tmpo sec                 sec
//    frq sample/sec / nfr sample/buf
//    frq sample/sec * buf/nfr sample     buf/sec => bufs
//    frq/nfr buf/sec
{ smp np, c, tp = Sy._in.tmpo ? Sy._in.tmpo : 120.;   // no tempo yet?
   for (ubyte i = 0;  stg [i].dur;  i++) {
   // songtime dur => # period buffers
      stg [i].nper = np =
         (smp)stg [i].dur / (M_WHOLE/4.) / (tp / 60.) * dx *
         (smp)Sy._frq/(smp)Sy._nFr;
      if ((c = stg [i].crv) < 0.)  continue;     // curve ratio: sin has no init

      if (c < 0.000000001)  c = 0.000000001;     // -180 dB
      stg [i].mul = exp (-log ((1.0 + c) / c) / np);

   // offset add factor a little to REACH target, not just approach
      stg [i].add = (stg [i+1].lvl + stg [i].dir*c) * (1. - stg [i].mul);
   }
}

static smp RanU (ubyt4 sd, ubyt4 a, ubyt4 b)
// 0..1 from note seed sd n env a, stage b - same fer a note's L,R voices
{ ubyt4 h = sd ^ (a * 0x9E3779B9u) ^ (b * 0x85EBCA6Bu);
   h ^= h >> 16;   h *= 0x7FEB352Du;   h ^= h >> 15;   h *= 0x846CA68Bu;
   h ^= h >> 16;
   return (smp)(h >> 8) / 16777215.;
}


void Env::Init (ubyte iid, ubyte icid, char *mod, EnvStg *buf, ubyte *nBuf)
// init my destination n stages' stuff.
// stages w ran levels get copied into buf (the voice's) n randomized
{ char *p;
   id = iid;   cid = icid;   lvlX = durX = 0;
  Channel *ch = & Sy._chn [cid];
   if (mod) {
      lvlX = Str2Int (mod, & p);
      if (*p)  durX = Str2Int (++p);
      if (lvlX > 12) {                 // don't want typos blowin things up
DBG("hey lvlX=`d => 12", lvlX);   lvlX = 12;}
      if (durX > 12) {
DBG("hey durX=`d => 12", durX);   durX = 12;}
   }
   dx  =     durX ? (((int)(31. * Mu (ch->x [durX-1])) + 1) / 32.) : 1.;
   dst =            Sy._env [id].dst;       // ^so we can see if it changes :/
   stg = & Sy._stg [Sy._env [id].stg];
  ubyte n, i;
  bool  rn = false;
   for (n = 0;  stg [n].dur;  n++)  if (stg [n].ran)  rn = true;
   if (stg [n].ran)  rn = true;
   n++;                                     // n = #stages w end one
   if (rn && buf && nBuf) {
      if (*nBuf + n > 16)
DBG("Env::Init `s - no room fer ran stages", Sy._env [id].nm);
      else {
        EnvStg *c = & buf [*nBuf];   *nBuf += n;
        bool    bi = ((dst <= 1) || (dst == 5));  // osc*,pan -1..1 else 0..1
         MemCp (c, stg, n * sizeof (EnvStg));
         for (i = 0;  i < n;  i++)  if (c [i].ran) {
           smp u = RanU (Sy._ranNt, iid, i);
            c [i].lvl = stg [i].lvl * (bi ? (2. * u - 1.) : u);
         }
         for (i = 0;  c [i].dur;  i++)
            c [i].dir = (c [i].lvl <= c [i+1].lvl) ? 1 : -1;
         stg = c;
      }
   }
   s = 0;   this->p = 0;   lvl = stg [0].lvl;   // init stg pos, n level
   ReDur ();                                // period
}

smp Env::Mix ()
{ Channel *ch = & Sy._chn [cid];
  smp  lx = lvlX ?               Mu (ch->x [lvlX-1])              : 1.;
  smp ndx = durX ? (((int)(31. * Mu (ch->x [durX-1])) + 1) / 32.) : 1.;
   if (ndx != dx)  {dx = ndx;   ReDur ();}

   if (End () && (stg [s].add == 0.))  return lvl*lx;
  sbyte d  = stg [s  ].dir;            // git ma next dude
  smp  l2 = stg [s+1].lvl, mag;
   p++;
   if (stg [s].crv >= 0.)
      lvl = lvl * stg [s].mul + stg [s].add;     // exp crv
   else {                                        // sin curve - which quad?
     ubyte q = (d > 0) ? 0 : 1;                  // 0/ 1\ 1\ 0/
      if ((lvl < 0.) || (l2 < 0.))  q = 3-q;     // 0  1  2  3
      mag = fabs ((l2 != 0.) ? l2 : stg [s].lvl);     // whichev ain't 0
      lvl = mag * Sin (p/stg [s].nper, q);
   }                                   // same ole stage?
   if (d > 0)  {if (lvl < l2)  return lvl*lx;}
   else         if (lvl > l2)  return lvl*lx;

   s++;   lvl = l2;   p = 0;                // bump ta next stage !
//DBG("      click - stg=`d lvl=`s", s, R2Str(lvl,s1));

   if (End ()) {
//DBG("      end!");
      if (stg [s].add == 0.)  return lvl*lx;     // not loopin so dooone
      lvl = stg [s = 0].lvl;                     // loop back ta stg 0
//DBG("         loopin - s=`d lvl=`s", s, R2Str(lvl,s1));
   }
   return lvl*lx;
}
//______________________________________________________________________________
void EnvO::Init (ubyte cid, char *es)
// init our array of envelopes given es with space sep'd env names
{ BStr  b, enm;
  char *p;
  ubyte i, j;
   StrCp (b, es);
  ColSep ss (b, 17);                   // envelope init from it's str
   MemSet (x, 0, 6);   nRs = 0;
   for (e.Ln = i = 0;  (i < 16) && ss.Col [i][0];  i++) {
      StrCp (enm, ss.Col [i]);         // get just the env name (split on .)
      if (p = StrCh (enm, '.'))  *p++ = '\0';    // p set to any env modulators
      for (j = 0;  j < Sy._env.Ln;  j++)         // (or nullptr)
         if (! StrCm (enm, Sy._env [j].nm)) {
            e.Ins ();       e [i].Init (j, cid, p, rs, & nRs);
            x [e [i].dst] = 1;
            o [e [i].dst] = e [i].lvl;
         }
   }
   if ((i == 0) || MemCm (ss.Col [i-1], "rel", 3)) {  // only skip rel if
      if (i >= 16) i--;   else e.Ins ();              // last env is rel*
      e [i].Init (0, cid);             // env bank 0 is default release
   }
}

char *EnvO::Mix (char rel)
// run all the envelopes in e[] so we got our main 6 outputs (or their defaults)
{ ubyt4 i, ne, len;
  char  d;
  static TStr re;
   MemSet (x, 0, 6);
   ne = e.Ln;
   if (rel != 'r') ne--;               // last env (release) starts special
   for (i = 0;  i < ne;  i++) {
      d = e [i].dst;
      if (x [d])  o [d] *= e [i].Mix ();
      else       {o [d]  = e [i].Mix ();   x [d] = 1;}
   }
   *re = '\0';
   if (x [0] || x [1])  StrAp (re, "n");
   if (x [2] || x [3])  StrAp (re, "f");
   if (x [4])           StrAp (re, "a");
   if (x [5])           StrAp (re, "p");
//if (*re) TRX("      envo re=`s`s`s`s`s`s",
//x[0]?"oStp ":"", x[1]?"oCnt ":"", x[2]?"fCut ":"", x[3]?"fRes ":"",
//x[4]?"amp ":"",  x[5]?"pan":"");
   return re;
}

void EnvO::Dump ()
{ TStr s1;
   for (ubyte i = 0;  i < e.Ln;  i++)  if (e [i].id)
TRX("      env `d=`s lvl=`s stg=`d p=`d",
i, Sy._env [e [i].id].nm, R2Str(e [i].lvl,s1), e [i].s, e [i].p);
}
//______________________________________________________________________________
void Voice::Init ()  {_on = '\0';   _ch = 0xFF;}


// sample interpolation position+fraction
// index - hi ubyt4 - array pos within sample
// fract - lo ubyt4's hi ubyte - array pos in Interp[]
#define MAXU4           (4294967296.)  // max ubyt4 as real
#define LONG2PHASE(a)   (((phase)(a))<<32)
#define REAL2PHASE(a)  ((((phase)(a))<<32) | (phase)(((a)-((ubyt4)(a)))*MAXU4))
#define PHASE_INDEX(x)  ((ubyt4)((x) >> 32))
#define PHASE_FRACT(x)  ((((ubyt4)(x)) >> 24) & 0x00FF)

void Voice::ReFrq ()
// set frq - inc based on card vs. smp root vs. note frq  (drum notes unpitched)
{ smp n, t;
   t = (smp)_smp->frq / (smp)Sy._frq;
   if (! _snd->_xFrq) {                // is the sample pitched?
      n = _key        * 100. + _gl.ofs +
          _eo.oStp () * 100. + round (_eo.oCnt ()) +
          _c->pBnR    * 100. * Ms2 (_c->pBnd);   // pBnR cents iz dumbb
     ubyte mn = MKey ("0a"),  mx = MKey ("8c");
      if (n < mn*100.)  n = mn*100.;   // limit 0a-8c = 21-108 (0-87)
      if (n > mx*100.)  n = mx*100.;
      if (_c->pStp == 1)  n = round (n / 100.) * 100.;     // round cents
      if (_c->pStp == 2)  n = round (n /  25.) *  25.;     // to nearest 1/4 cnt
      t *= ( Ct2Hz (n) / Ct2Hz (_smp->key*100. - (sbyte)(_smp->cnt)) );
   }
   _phInc = REAL2PHASE (t);
/*
TStr s, s2,s3,s4;
DBG("ReFrq phInc=`s xFrq=`b key=`d gl=`s env=`s pb=`d=`s",
R2Str(t,s), _snd->_xFrq,
_key, R2Str(_gl.ofs,s2), R2Str(_eo.oStp()*100+_eo.oCnt(),s3),
_c->pBnd, R2Str(_c->pBnR*100.*Ms2 (_c->pBnd),s4) );
*/
}


void Voice::ReFlt ()                   // set filter cutoff,resonance: cc n envs
{ smp cut = Mu (_c->fCut) * _eo.fCut (),
      res = Mu (_c->fRes) * _eo.fRes ();
   if ((_ch != 9) && Mb (_c->vCut))  cut *= Mu (_vel);
//TStr s1, s2;
//TRX("ReFlt cut=`s (env=`s vCut=`b vel=`d)",
//R2Str(cut,s1), R2Str(_eo.fCut (), s2), Mb (_c->vCut), _vel);
   _flt.Set (Ct2Hz (9500.0 * cut + 4000.),       // 4000-13500 cents
             pow (10., (96.0 * res - 3.01) / 20.),  // same Q curve as old
             Sy._frq);                              // LPF (0-96 dB)
}


void Voice::ReAmp ()                   // set amp - based on vol cc, velo, envs
{  _amp = Mu (_c->vol) * Mu (_vel) * _eo.amp ();  }


void Voice::RePan ()                   // set pan - pan cc
{ smp p = Ms (_c->pan) + _eo.pan ();
   _panL = (_smp->lr == 1) ? 0. : Pan (p, 0);
   _panR = (_smp->lr == 0) ? 0. : Pan (p, 1);
}


void Voice::Re (char re)               // recalc voice params
{  if      (re == 'n')  ReFrq ();      // oscillator (note)
   else if (re == 'f')  ReFlt ();      // filter
   else if (re == 'a')  ReAmp ();
   else if (re == 'p')  RePan ();
   else         /*'*'*/{ReFrq ();   ReFlt ();   ReAmp ();   RePan ();}
//Dump ("Re");
}


void Voice::Bgn (ubyte c, ubyte k, ubyte v, Sound *s, Sample *sm, char *es,
                 ubyt4 no, ubyt2 pos)
// called by synth's ntOn per matching sample of chan's sound (usually 2x: L,R)
{  _c = & Sy._chn [_ch = c];   _key = k;   _vel = v;   _snd = s;   _smp = sm;
   _no = no;   _pos = pos;
   _nPer = 0;   _phase = (phase)0;   _looped = false;
   _flt.Init ();   _gl.Init (c, k);
   _eo.Init (c, es);   Re ('*');
   _on = 'd';
}


void Voice::Rels ()                    // noteoff or hold=off
// never even got heard?  or samp has no loop and sez NO release?  KILL!
// if chan hold, hold till hold off
// else set state r which includes release in env[] to force amp to 0
{  if ((! _nPer)  ||  ((_smp->lpBgn >= _smp->len) && _snd->_xRls))
      {End ();      return;}
   if (_on == 'r')  return;            // already aaam
   _on = Mb (_c->hold) ? 'h' : 'r';
}


void Voice::End ()  {_on = '\0';   _ch = 0xFF;   _snd = nullptr;}


ubyt4 Voice::Osc ()
// just linear!  ez, fast, good enough.
// stretch sample (per note frq vs. root frq) into _intp dsp buffer (o here)
// hi byte of phase fraction tells how to balance our 2 samples at a time
{ ubyt4 s,  sEnd,   d,   nfr = Sy._nFr;
  smp *in, se,    *o, *co;
  phase ph;
  bool  loopin = (_smp->lpBgn < _smp->len) ? true : false;

   in = & Sy._smp [_smp->pos];   o = Sy._intp;
   ph = _phase;                  d = 0;

// sEnd,se to 2nd interp pos,value
   sEnd = (_smp->len-1) - 1;           // after this pos, 2nd sample is special
   if (! loopin)   se = in [_smp->len-1];              // 2nd sample for interp
   else            se = in [_smp->lpBgn];

   for (;;) {
      s = PHASE_INDEX (ph);
      while ((s <= sEnd) && (d < nfr)) {
         co = Interp [PHASE_FRACT (ph)];
         o [d++] = co[0]*in[s] + co[1]*in[s+1];
         ph += _phInc;   s = PHASE_INDEX (ph);   // bump phase
      }
      if (d >= nfr)  break;                      // break out if buffer filled

      sEnd++;

      while ((s <= sEnd) && (d < nfr)) {         // interp last point
         co = Interp [PHASE_FRACT (ph)];
         o [d++] = co[0]*in[s] + co[1]*se;
         ph += _phInc;   s = PHASE_INDEX (ph);
      }
      if (! loopin)  break;                      // done !

      if (s > sEnd) {                            // back to loop start
         ph -= LONG2PHASE (_smp->len - _smp->lpBgn);
         if (! _looped)  _looped = true;
      }
      if (d >= nfr)  break;

      sEnd--;                                    // back to 2nd to last sample
   }

   _phase = ph;                        // store it for next time
   return d;
}


void Voice::Mix ()                     // da GUTS :)
{ ubyt4 i, len;
  smp   s, *mL = Sy._mixL,  *mR = Sy._mixR,
           *f1L = Sy._fx1L, *f1R = Sy._fx1R, *f2L = Sy._fx2L, *f2R = Sy._fx2R,
           s1L, s1R, s2L, s2R, dL, dR;
  ubyte x1 = _c->fx1, x2 = _c->fx2;
  char *re;
   if (! _on)                         return;
   if (_snd == nullptr)    {End ();   return;}
// fx sends after pan.  * sqrt 2 cuz pan is constant power (center = .707
// per side) - so a centered voice sends the same level as mono did
   s1L = _panL * _c->fx1 / 127. * M_SQRT2;
   s1R = _panR * _c->fx1 / 127. * M_SQRT2;
   s2L = _panL * _c->fx2 / 127. * M_SQRT2;
   s2R = _panR * _c->fx2 / 127. * M_SQRT2;
   dL = _panL * _c->dry / 127.;   dR = _panR * _c->dry / 127.;  // dry lvl
   if (_c->fxc) {                      // insert chain?  just pan into its
      mL = _c->fxc->_bL;   mR = _c->fxc->_bR;   // buf.  Render does the
      dL = _panL;   dR = _panR;   x1 = x2 = 0;  // chain, dry n sends
      _c->fxc->Feed ();
   }

   _nPer++;                            // track how many bufs we did
   len = Osc ();                       // stretch/shrink sample into _intp
   for (i = 0;  i < len;  i++)  {      // mix inta da L,R out bufs
      s  = _flt.Mix (Sy._intp [i]);    // filter it
      s *= _amp;                       // amp it
      mL [i] += (s * dL);              // pan it (n dry level)
      mR [i] += (s * dR);
      if (x1)  {f1L [i] += (s * s1L);   f1R [i] += (s * s1R);}  // sends
      if (x2)  {f2L [i] += (s * s2L);   f2R [i] += (s * s2R);}
   }
   re = _eo.Mix (_on);                 // run our array of envs to output
   while (*re)  Re (*re++);
   if (_gl.Mix ())  ReFrq ();
//Dump();

// done w release?  or nonloop sample ran out?  END MEEE
   if (_eo.RelEnd () || (len < Sy._nFr))  End ();
}


void Voice::Dump ()
{ TStr t, s1, s2, s3;
   if (! _on)  {TRX("   (off)");   return;}
TRX("   on=`c ch=`d key=`s vel=`d looped=`b pos=`d/`d nPer=`d",
_on, _ch+1, (_ch==9)?MDrm2Str (t,_key):MKey2Str (t,_key),
_vel, _looped, _pos, Sy._nVc, _nPer);
   _eo.Dump ();
/* Sy._chn [_ch].Dump ();
   if (q)  return;
TRX("   phase=`u.`u phInc=`u.`u amp=`s panL=`s panR=`s",
(ubyt4)(_phase>>32), (ubyt4)(_phase & 0xFFFFFFFF),
(ubyt4)(_phInc>>32), (ubyt4)(_phInc & 0xFFFFFFFF),
R2Str(_amp,s3), R2Str(_panL,s1), R2Str(_panR,s2));
   _c->Dump ();
   if (_snd)  _snd->Dump ();
   if (_smp)  _smp->Dump (_ch == 9);
*/
}
//______________________________________________________________________________
// syn sound bank management
void Syn::WipeSnd ()
{ ubyte t;
   _lok.Grab ();
TRX("   Syn::WipeSnd");
   AllVc (9, 'e');   for (t = 0;  t <= _maxChn;  t++)  AllVc (t, 'e');
//TODO off all the drums too
   for (t = 0;  t < _nSnd;  t++)     {delete _snd [t];   _snd [t] = nullptr;}
   _nSnd = 0;
   for (t = 0;  t <   128;  t++)  if (_drm [t])
                                     {delete _drm [t];   _drm [t] = nullptr;}
   delete [] _smp;   _smp = nullptr;   _nSmp = 0;
   _maxLvl = 1.0;   _maxVc = 0;   _maxChn = 0;
   _lok.Toss ();
}

void Syn::LoadSnd (TStr *snd, ubyte maxch)
{ ubyte s;
  TStr  st;
  ubyt4 sz;
TRX("Syn::LoadSnd maxch=`d", maxch);
   WipeSnd ();
   _lok.Grab ();
   _maxChn = maxch;
   for (s = 0;  s < 128;  s++)  if (snd [s][0]) {
TRX("snd=`d `s", _nSnd,             snd [s]);
      _snd [_nSnd++] = new Sound (  snd [s]);
   }
   for (s = 0;  s < 128;  s++)  if (snd [s+128][0]) {
TRX("drm=`s `s", MDrm2Str (st, s),  snd [s+128]);
      _drm [s]       = new Sound (  snd [s+128], s);
   }

// alloc a big buffer for EVERY sounds' wavs' samples as real
   sz = 0;                             // get ALL samples' len
   for (s = 0;  s < _nSnd;  s++)                 sz += _snd [s]->_siz;
   for (s = 0;  s <   128;  s++)  if (_drm [s])  sz += _drm [s]->_siz;
TRX("alloc _smp[`d]", sz);
   _smp = new smp [sz];   _nSmp = sz;   sz = 0;
   if (_smp == nullptr) {
TRX("Syn::LoadSnd  Outa memory - `d samples => `d bytes :(", _nSmp, _nSmp*8);
      for (s = 0; s < _nSnd; s++)
TRX("   Snd `s siz=`d", _snd [s]->_nm, _snd [s]->_siz);
      for (s = 0; s < 128; s++) if (_drm [s])
TRX("   Drm `s siz=`d", _drm [s]->_nm, _drm [s]->_siz);
      WipeSnd ();
      _lok.Toss ();
      return;
   }
// load n convert -all- sounds' .WAV files' samples to real
TRX("loadin snd n drm");
   for (s = 0;  s < _nSnd;  s++)                 sz = _snd [s]->LoadDat (sz);
   for (s = 0;  s <   128;  s++)  if (_drm [s])  sz = _drm [s]->LoadDat (sz);
   _lok.Toss ();
TRX("Syn::LoadSnd end");
//Dump('s');
}
//______________________________________________________________________________
// syn note funcs...
void Syn::NOff (ubyte ch, ubyte key, ubyte vel)
{  for (ubyt2 v = 0;  v < _nVc;  v++)
      if ((_vc [v]._on == 'd') && (_vc [v]._ch == ch) && (_vc [v]._key == key))
         _vc [v].Rels ();
}


void Syn::NtOn (ubyte ch, ubyte key, ubyte vel, char *es)
{ Channel *c;
  Sound   *s;
  ubyt2 sm, i, j;
  TStr  ts;
   if (vel == 0)  return NOff (ch, key, 0);
   _ranSd = _ranSd * 1664525u + 1013904223u;     // env ran:  new note seed
   _ranNt = _ranSd;

   if ((key >= 128) || (vel >= 128)) {
DBG("Syn::NtOn  bad key,vel ch=`d key=`s vel=`d", ch+1, MKey2Str(ts,key), vel);
      return;
   }
   c = & _chn [ch];
   if (ch == 9) {
      if ((s = _drm [key]) == nullptr) {
DBG("Syn::NtOn  no drum sound ch=`d key=`s", ch+1, MDrm2Str(ts,key));
         return;
      }
   }
   else {
      if (c->snd >= _nSnd) {
DBG("Syn::NtOn  no melo sound ch=`d key=`s snd=`d of `d",
ch+1, MKey2Str(ts,key), c->snd, _nSnd);
         return;
      }
      s = _snd [c->snd];
   }

   NOff (ch, key, vel);                // kill any voices similar to meee

// kick new voices for any matchin samples
// find our _vc spot - possibly findin a spot to replace if full
  bool  shr = false;
  sbyt4 min, prio;
  BStr  bs;
  char *e;
   StrCp (bs, (es == nullptr) ? c->env : es);
if (*bs) TRX("c->env=`s", bs);
  Split sp (bs);                       // our env str may have |  (multi voice)
   while (sp.Len--) {
      e = sp.Nxt ();
      for (sm = 0;  sm < s->_nSmp;  sm++)   // pick sample given key,vel
         if ( (key >= s->_smp [sm].mnKey) && (key <= s->_smp [sm].mxKey) &&
              (vel >= s->_smp [sm].mnVel) && (vel <= s->_smp [sm].mxVel) &&
              (s->_smp [sm].len >= 2) ) {      // Osc needs 2+ smps
         // find new voice slot
            for (i = 0;  i < _nVc;  i++)  if (! _vc [i]._on)  break;
            if (i < _nVc)  shr = true;      // got a free spot to replace
            else {                          // need a new spot
               if (_nVc < 256) {            // room for new one
                  i = _nVc++;
                  if (i > _maxVc) {_maxVc = i;
DBG("Syn maxVoice=`d", i+1);
                  }
               }
               else {                  // no room - find who ta kill
                  for (min = 15000, j = 0;  j < _nVc;  j++) {
                     prio = 10000;     // kill lowest prio
                     if      (_vc [j]._ch ==  9 )  prio += 4000;
                     else if (_vc [j]._on == 'h')  prio -= 1000;
                     else if (_vc [j]._on == 'r')  prio -= 2000;
                     prio -= (sbyt4)(((_vcNo - _vc [j]._no) < 9000) ?
                                     (_vcNo - _vc [j]._no) : 9000);  // newer
                     if (prio < min)  {i = j;   min = prio;}
                  }                    // ^ THAT guy gets stamped on toppa :/
DBG("Syn stoleVoice=`d", i+1);
               }
            }

         // FINALLY !!  kick the voice on
            _vc [i].Bgn (ch, key, vel, s, & s->_smp [sm], e, ++_vcNo, i);
//TRX("start voice=`d", i);
      }
   }
   if (shr)  {for (j = i = _nVc;  i && (! _vc [i-1]._on);  i--)  _nVc--;
//if (_nVc<j) TRX("  vc shrink `d=>`d", j, _nVc);
             }
//for (i = 0;  i < _nVc;  i++) {DBG("`d", i);  _vc [i].Dump ('q');}
}
//______________________________________________________________________________
// syn CC funcs...
void Syn::UnHold (ubyte ch)            // release all held vcs on chn
{  for (ubyt2 i = 0;  i < _nVc;  i++)
      if ((_vc [i]._on == 'h') && (_vc [i]._ch == ch))  _vc [i].Rels ();
}

void Syn::AllVc (ubyte ch, char todo)  // mod all vcs on channel
{
TRX(" AllVc ch=`d `s", ch+1,
(todo=='n')?"frq"     : (
(todo=='f')?"flt"     : (
(todo=='a')?"amp"     : (
(todo=='p')?"pan"     : (
(todo=='*')?"frq/flt/amp/pan" : (
(todo=='i')?"init"    : (
(todo=='e')?"endNow"  : (
(todo=='r')?"release" : "redo") )))))));
// reset all CCs is kinda different
   if (todo == 'i') {                  // (keep the chan's sound tho)
     ubyte sn = _chn [ch].snd;
      FxChSet (ch, 0);                 // give back its insert chain
      _chn [ch].Init ();   _chn [ch].snd = sn;   _maxLvl = 1.0;   return;
   }
// else we're dealing with just on vcs
   for (ubyt2 i = 0;  i < _nVc;  i++)  if (_vc [i]._on && (_vc [i]._ch == ch))
      switch (todo) {
         case 'e':  _vc [i].End  ();     break;  // allsoundoff NOW
         case 'r':  _vc [i].Rels ();     break;  // allnotesoff(Rels)
         default:   _vc [i].Re (todo);   break;  // recalc vc live
      }                                // todo: n f a p = frq flt amp pan
}
//______________________________________________________________________________
// syn maaain api...

void Syn::Put (ubyte ch, ubyt2 c, ubyte v, ubyte v2, char *es)
// setup a chan's voices with CC else start/stop a voice with note
// only drum notes,CCs of ANOFF,ASOFF,ACOFF should be on ch 9
// rest should have hi bit set in chn, drum note in LS7bits
{ char re = '\0';
  TStr s;
  Channel *chn = & _chn [ch];
   _lok.Grab ();

// do note on/off
   if (! (c & 0xFF80)) {
TRX("Syn::Put ch=`d `s`c`d",
ch+1, (ch == 9) ? MDrm2Str(s,c) : MKey2Str(s,c),
(v & 0x080) ? ((v2 & 0x080) ? '~' : '_') : '^', v & 0x07F);
      if (v & 0x80) {
         if (ch != 9) {                // track pNt of ch for glide
            if ((Sy._in.time < chn->nTm) ||      // musta restarted
                (Sy._in.time > chn->nTm+24)) {   // 32nd nt
               chn->pNt = chn->nNt;    // click!
               chn->nNt = c;           // save these for next time
               chn->nTm = Sy._in.time;
            }
            else                       // use lowest note of chord for pNt
               if (c < chn->nNt)  chn->nNt = c;
         }
         NtOn (ch, c, v & 0x7F, es);
      }
      else
         NOff (ch, c, v);
      _lok.Toss ();
      return;
   }

// else do CC - check valu but always let prog thru
TRX("Syn::Put ch=`d `s v=`d v2=`d", ch+1, MCtl2Str (s,c,'r'), v, v2);
   if ((v >= 128) && (c != MC_PROG)) {
DBG("Syn::Put bad valu  ch=`d cc=`d valu=`d", ch+1, c, v);
      _lok.Toss ();
      return;
   }
   switch (c) {
      case MC_PROG:       if ((v < _nSnd) && (ch != 9))  chn->snd = v;  else
DBG("Syn::Put PROGCH past bank or on drums");
                                      break;
      case MC_CC|M_ANOFF: re = 'r';   break;     // release em
      case MC_CC|M_ASOFF: re = 'e';   break;     // end em
      case MC_CC|M_ACOFF: re = 'i';   break;     // reset all CCs

   // ...better not be any chan 9s after this
      case MC_CC|M_HOLD:  if (! Mb (chn->hold = v))  UnHold (ch);   break;
      case MC_PBND:       chn->pBnd = v << 7 | v2;   re = 'n';      break;
      case MC_RP|0:       chn->pBnR = v;   re = 'n';   break;
      case MC_CC|40:      chn->pStp = v;   re = 'n';   break;
      case MC_CC|16:      chn->fCut = v;   re = 'f';   break;
      case MC_CC|17:      chn->fRes = v;   re = 'f';   break;
      case MC_CC|18:      chn->vCut = v;   re = 'f';   break;
      case MC_CC|M_VOL:   chn->vol  = v;   re = 'a';   break;
      case MC_CC|M_PAN:   chn->pan  = v;   re = 'p';   break;
      case MC_CC|65:      chn->glide  = v;             break;
      case MC_CC|5:       chn->glRate = v;             break;
      case MC_CC|84:      chn->glFrom = v;             break;
      case MC_CC|19:      StrCp (chn->env, es);        break;
      case MC_CC|FX_SEND1: chn->fx1 = v;               break;
      case MC_CC|FX_SEND2: chn->fx2 = v;               break;
      case MC_CC|FX_DRY:   chn->dry = v;               break;
      case MC_CC|FX_SET1:                              // global fx
      case MC_CC|FX_SET2:
        { FxProc *f = & _fx [(c == (MC_CC|FX_SET1)) ? 0 : 1];
         if      (v == 0)          f->Pick (FX_NONE, FX_NONE, 0);
         else if (v <= _fxPre.Ln)  f->Load (& _fxPre [v-1]);
         else
DBG("Syn::Put fx1/fx2 `d past fx.txt's `d", v, _fxPre.Ln);
         break;
        }
      case MC_CC|FX_LVL1:  _fx [0].Lvl (v);            break;
      case MC_CC|FX_LVL2:  _fx [1].Lvl (v);            break;
      case MC_CC|FX_CH:    FxChSet (ch, v);            break;
      case MC_CC|FX_CHMIX: chn->fxChMix = v;           break;
      case MC_CC|FX_DEST:  chn->fxDest  = v;           break;
      case MC_CC|FX_PARM:  chn->fxParm  = v;           break;
      case MC_CC|FX_DATA:
         if (chn->fxParm >= FP_N)
{DBG("Syn::Put fxParm `d past `d", chn->fxParm, FP_N);   break;}
         if      (chn->fxDest == 1)  _fx [0].Set (chn->fxParm, v);
         else if (chn->fxDest == 2)  _fx [1].Set (chn->fxParm, v);
         else if (chn->fxDest == 0) {
            if (chn->fxc)  chn->fxc->Set (chn->fxParm, v);
         }
         else
DBG("Syn::Put fxDest `d not 0-2", chn->fxDest);
         break;
      default:                         // env level,dur mods
         if ((c >= (MC_CC|28)) && (c <= (MC_CC|39)))
                          chn->x [c - (MC_CC|28)] = v;
   }
   if (re)  AllVc (ch, re);
   _lok.Toss ();
}


void Syn::Dump (char x)                // sounds, samples, channels, voices
{ ubyte s;
  ubyt2 i, ns;
  TStr  ts;
  Sample *sm;                          // first melo, then drum sounds...
   if (x == 's') {
      for (s = 0;  s < _nSnd;  s++) {
         TRX("Snd=`d/`d:", s, _nSnd);       _snd [s]->Dump ();
         for (i = 0, ns = _snd [s]->_nSmp,
                     sm = _snd [s]->_smp;  i < ns;  i++, sm++)
            {TRX("   Smp=`d/`d:", i, ns);   sm->Dump (false);}
      }
      for (s = 0; s < 128; s++)  if (_drm [s]) {
         TRX("Drm=`s:", MDrm2Str (ts,s));   _drm [s]->Dump ();
         for (i = 0, ns = _drm [s]->_nSmp,
                     sm = _drm [s]->_smp;  i < ns;  i++, sm++)
            {TRX("   Smp=`d/`d:", i, ns);   sm->Dump (true);}
      }
   }
   for (ubyt2 v = 0;  v < _nVc;  v++)  {TRX("vc=`d",v);   _vc [v].Dump ();}
}
//______________________________________________________________________________
sbyt2 Syn::r2i (smp r, smp dth)
{  if (fabs (r) > _maxLvl) {
      _maxLvl = fabs (r);
TStr s; DBG("Syn maxLevel=`s", R2Str (_maxLvl,s));
   }
   r = r * 32766.0 / _maxLvl + dth;         // scale to sample width n dither
   if (r >= 0.)  return (sbyt2)(r+0.5);
                 return (sbyt2)(r-0.5);     // round to sbyt2 -32767..32767
}


void Syn::Render ()
// voices already mixed into _mixL,R and fx sends _fx1L,R _fx2L,R
// (or a chain's buf).  run insert chains n do their channel's dry n
// sends.  then run fx n add their output into _mixL,R
{ ubyte    p;
  ubyt4    i, sz = _nFr * sizeof (smp);
  smp      d, s1, s2, *bL, *bR;
  Channel *c;
   for (p = 0;  p < BITS (_fxc);  p++)  if (_fxcCh [p] != 0xFF) {
      c = & _chn [_fxcCh [p]];
      if (! _fxc [p].Mix (c->fxChMix))  continue;      // idle - skip
      bL = _fxc [p]._bL;   bR = _fxc [p]._bR;
      d  = c->dry / 127.;              // * sqrt 2 like Voice::Mix's sends
      s1 = c->fx1 / 127. * M_SQRT2;   s2 = c->fx2 / 127. * M_SQRT2;
      for (i = 0;  i < _nFr;  i++) {
         _mixL [i] += (bL [i] * d);   _mixR [i] += (bR [i] * d);
         if (s1)  {_fx1L [i] += (bL [i] * s1);   _fx1R [i] += (bR [i] * s1);}
         if (s2)  {_fx2L [i] += (bL [i] * s2);   _fx2R [i] += (bR [i] * s2);}
      }
      MemSet (bL, 0, sz);   MemSet (bR, 0, sz);     // fresh fer next buf
   }
   _fx [0].Mix (_fx1L, _fx1R, _mixL, _mixR);
   _fx [1].Mix (_fx2L, _fx2R, _mixL, _mixR);
}


void Syn::PutWav (sbyt2 *out, ubyt4 len)
// rendering direct to 16 bit .wav
{ ubyt4 ofs, sz = _nFr * sizeof (smp);
  ubyt2 i;
  static ubyt4 _cur = 0xFFFFFFFF;     // render a buf first thing
   for (ofs = 0;  len--;  _cur++) {
      if (_cur >= _nFr) {
TRX("mixLR wipe");
         MemSet (_mixL,  0, sz);   MemSet (_mixR,  0, sz);
         MemSet (_fx1L, 0, sz);   MemSet (_fx1R, 0, sz);
         MemSet (_fx2L, 0, sz);   MemSet (_fx2R, 0, sz);
         for (i = 0;  i < _nVc;  i++) {
TRX(" vc[`d].Mix",i);   _vc [i].Dump ();
            _vc [i].Mix ();
         }
         Render ();
         _cur = 0;
      }
      out [ofs++] = r2i (_mixL [_cur], Dither [0][_dth]);
      out [ofs++] = r2i (_mixR [_cur], Dither [1][_dth]);
TRX("   `d `d `d", ofs-2, out [ofs-2], out [ofs-1]);
      if (++_dth >= MAX_DITHER)  _dth = 0;
   }
}


ubyt4 Syn::Mix (smp *buf, ubyt4 reqFr, ubyt4 maxFr)
// live rendering: give interleaved stereo smp to pipewire
// we're static but we got this in Sy :/
// render whole _nFr blocks till we cover what pipewire asked for
// (like PutWav does) so any pipewire quantum works
{ ubyt4 nFr = Sy._nFr,
        sz  = nFr * sizeof (smp),
        want, got;
  smp  *mL  = Sy._mixL,
       *mR  = Sy._mixR;
  ubyt2 i;
  smp (*o)[2] = (smp (*)[2])buf;
   want = (reqFr > nFr) ? reqFr : nFr;      // at least 1 block
   if (want > maxFr)  want = maxFr;         // never past pw's buf
   want -= want % nFr;                      // whole blocks only
   Sy._lok.Grab ();
   for (got = 0;  got < want;  got += nFr) {
      MemSet (mL, 0, sz);   MemSet (mR, 0, sz);
      MemSet (Sy._fx1L, 0, sz);   MemSet (Sy._fx1R, 0, sz);
      MemSet (Sy._fx2L, 0, sz);   MemSet (Sy._fx2R, 0, sz);
      for (i = 0;  i < Sy._nVc;  i++)  Sy._vc [i].Mix ();
      Sy.Render ();
      for (i = 0;  i < nFr;  i++) {    // pipewire wants interleaved smps
         o [got+i][0] = mL [i];
         o [got+i][1] = mR [i];
      }
   }
   Sy._lok.Toss ();
   return got;
}


void Syn::LoadEnv ()
// load _stg,_env from .../device/syn/env.txt  (our envelope bank)
{ TStr  fn, s, s1;
  ubyt4 en, st, d, i;
  char *ch, *p, *ds = CC("WHQEST612"); // whole, half, ... 64th, 128th, 256th
  StrArr t ("env", 128, 128*sizeof(TStr));
   App.Path (fn, 'd');   StrAp (fn, "/device/syn/env.txt");   t.Load (fn);
   en = st = 0;   _env.Ln = _stg.Ln = 0;
   for (i = 0;  i < t.num;  i++) {
      StrCp (s, t.str [i]);   if ((*s == '#') || (*s == '-'))  continue;

     ColSep ss (s, 4);
      if (*s != ' ') {
         if (_env.Full ())
{DBG("Syn::Load env.txt - env is full");   continue;}
         _env.Ins ();
         if (ss.Col [0][0] == '\0')
DBG("LoadEnv empty env name on # `d", en+1);
         StrCp (_env [en].nm,  ss.Col [0]);
         ch = & ss.Col [1][0];   d = 4;   // bad dest => amp
         if      (! StrCm (ch, "oscNote"))  d = 0;
         else if (! StrCm (ch, "oscCent"))  d = 1;
         else if (! StrCm (ch, "fltCut"))   d = 2;
         else if (! StrCm (ch, "fltRes"))   d = 3;
         else if (! StrCm (ch, "amp"))      d = 4;
         else if (! StrCm (ch, "pan"))      d = 5;
         else
DBG("LoadEnv env=`s has bad dest=`s", ss.Col [0], ss.Col [1]);
         _env [en].dst = (ubyte)d;
         _env [en].stg = st;
TRX("envcfg `d `s dst=`d stg=`d", en, ss.Col[0], d, st);
         en++;
      }
      else {
         if (_stg.Full ())
{DBG("Syn::Load env.txt - stg is full");   continue;}
         _stg.Ins ();
         d = 0;   _stg [st].add = 0.;  // default to end stage
         if (! StrCm (ss.Col [1], "loop"))
                  _stg [st].add = 1.;
         else
            for (ch = ss.Col [1];  *ch;  ch++) {
            // add up our dur into a songtime dur
               if (p = StrCh (ds, CHUP(*ch)))  d += (M_WHOLE >> (p-ds));
               if (*ch == '.')  d = d * 3 / 2;  // dotted
               if (*ch == '3')  d = d * 2 / 3;  // triplet
            }
         _stg [st].ran = MemCm (ss.Col [0], "ran", 3) ? false : true;
         _stg [st].lvl = _stg [st].ran ?          // ran[range] or level
                         (ss.Col [0][3] ? Str2R (& ss.Col [0][3]) : 1.) :
                          Str2R (ss.Col [0]);
         _stg [st].dur = d;
         if (! StrCm (ss.Col [2], "sin"))
               _stg [st].crv = -1.;
         else  _stg [st].crv = ss.Col [2][0] ? Str2R (ss.Col [2]) : 0.001;
TRX("   envstg `d lvl=`s dur=`d", st, R2Str (_stg [st].lvl,s1), d);
         st++;
      }
   }                                   // init dir
   for (i = 0;  i < st;  i++)  if (_stg [i].dur)
      _stg [i].dir = (_stg [i].lvl <= _stg [i+1].lvl) ? 1 : -1;
TRX("LoadEnv ne=`d ns=`d", _env.Ln, _stg.Ln);
}


void Syn::LoadFxF (const char *fnm, Arr<FxPre,64> *pr, bool ch)
// load a preset bank:  .../device/syn/fx.txt  (ch false) each line:
//    name  slotA  slotB  route  setting=valu ...
// or fx_ch.txt  (ch true - insert chains) each line:
//    name  slot1  slot2  slot3  setting=valu ...
// fx1,fx2 (or fxCh) CC picks a line - 1 is the 1st (skippin comments)
// fxLvl= (fx.txt) n fxChMix= (fx_ch.txt) default to 127
{ TStr   fn, s;
  ubyt4  i, j, k;
  ubyte  ns = ch ? 3 : 2, x;
  sbyt4  v;
  char  *eq;
  FxPre *p;
  const char *fx [] = {"-", "delay", "plate", "chorus",    // FX_NONE...
                       "eq", "exciter", "dist", "comp", "phaser", "wah",
                       "crush"},
             *rt [] = {"ser", "par"};
  struct {const char *nm;   ubyte rt;} rv [] = {      // reverb types
     {"plate", 0}, {"room", 1}, {"hall", 2},          // => FX_PLT slot
     {"gate1", 3}, {"gate2", 4}, {"gate3", 5}         //    + rvType
  },
     ds [] = {                                        // dist types
     {"dist", 0}, {"metal", 1}, {"buzzsaw", 2},       // => FX_DS slot
     {"fuzz", 3}, {"octave", 4}                       //    + dsType
  };
  sbyt4  rvT, dsT;
  struct {const char *nm;   ubyte prm;} st [] = {     // = docs/fx.txt
                         // n pianocheetah's device/syn/fxparm.txt - in step!
     {"rvType", FP_RTYP }, {"rvSize", FP_RSIZ }, {"rvTime", FP_TIME },
     {"rvDamp", FP_DAMP }, {"rvPre",  FP_PRE  }, {"rvLvl",  FP_RLVL },
     {"chRate", FP_CRATE}, {"chDep",  FP_CDEP }, {"chDly",  FP_CDLY },
     {"chFb",   FP_CFB  }, {"chLvl",  FP_CLVL }, {"dlTimL", FP_DTIML},
     {"dlTimR", FP_DTIMR}, {"dlFb",   FP_DFB  }, {"dlLvl",  FP_DLVL },
     {"eqLoF",  FP_EQLF }, {"eqLoG",  FP_EQLG }, {"eqHiF",  FP_EQHF },
     {"eqHiG",  FP_EQHG }, {"eqLvl",  FP_EQLV }, {"xcFrq",  FP_XFRQ },
     {"xcAmt",  FP_XAMT }, {"xcLvl",  FP_XLVL }, {"dsAmt",  FP_DAMT },
     {"dsTone", FP_DTON }, {"dsLvl",  FP_DLVL2}, {"dsType", FP_DTYP },
     {"dsGate", FP_DGAT }, {"cpAmt",  FP_CAMT }, {"cpAtk",  FP_CATK },
     {"cpRel",  FP_CREL }, {"cpLvl",  FP_CPLV }, {"phRate", FP_PRAT },
     {"phDep",  FP_PDEP }, {"phFb",   FP_PFB  }, {"phLvl",  FP_PLVL },
     {"waSens", FP_WSEN }, {"waFrq",  FP_WFRQ }, {"waRes",  FP_WRES },
     {"waRel",  FP_WREL }, {"waLvl",  FP_WLVL }, {"bcAmt",  FP_BAMT },
     {"bcRate", FP_BRAT }, {"bcLvl",  FP_BLVL }
  };
  StrArr t ("fx", 256, 256*sizeof(TStr));
   App.Path (fn, 'd');   StrAp (fn, CC("/device/syn/"));   StrAp (fn, fnm);
   t.Load (fn);
   pr->Ln = 0;
   for (i = 0;  i < t.num;  i++) {
      StrCp (s, t.str [i]);   if ((*s == '#') || (*s <= ' '))  continue;
      if (pr->Full ())
{DBG("Syn::LoadFxF `s - full", fnm);   break;}
     ColSep ss (s, 4 + BITS (p->prm));
      p = & (*pr) [pr->Ins ()];
      if (StrLn (ss.Col [0]) >= sizeof (WStr))  ss.Col [0][sizeof (WStr)-1] = 0;
      StrCp (p->nm, ss.Col [0]);
      p->s [0] = p->s [1] = p->s [2] = FX_NONE;
      p->rte = p->n = 0;   p->lvl = p->mix = 127;
      rvT = dsT = -1;
      for (x = 0;  x < ns;  x++) {     // slots
         for (j = 0;  j < BITS (fx);  j++)
            if (! StrCm (ss.Col [1+x], CC(fx [j])))  p->s [x] = (ubyte)j;
         for (j = 0;  j < BITS (rv);  j++)        // a reverb type name?
            if (! StrCm (ss.Col [1+x], CC(rv [j].nm)))
               {p->s [x] = FX_PLT;   rvT = rv [j].rt;}
         for (j = 0;  j < BITS (ds);  j++)        // a dist type name?
            if (! StrCm (ss.Col [1+x], CC(ds [j].nm)))
               {p->s [x] = FX_DS;   dsT = ds [j].rt;}
         for (j = 0;  j < x;  j++)     // 1 of each engine only
            if ((p->s [x] != FX_NONE) && (p->s [x] == p->s [j])) {
DBG("Syn::LoadFxF `s `s: 2nd `s dropped", fnm, p->nm, ss.Col [1+x]);
               p->s [x] = FX_NONE;
            }
      }
      if (rvT >= 0)                    // it sets rvType first thing
         {p->prm [0] = FP_RTYP;   p->v [0] = (ubyte)rvT;   p->n = 1;}
      if (dsT >= 0) {                  // dsType too, n gate off unless listed
         p->prm [p->n] = FP_DTYP;   p->v [p->n++] = (ubyte)dsT;
         p->prm [p->n] = FP_DGAT;   p->v [p->n++] = 0;
      }
      if (! ch)
         for (j = 0;  j < BITS (rt);  j++)
            if (! StrCm (ss.Col [3], CC(rt [j])))  p->rte = (ubyte)j;
      for (j = 4;  (p->n < BITS (p->prm)) && ss.Col [j][0];  j++) {
         if (! (eq = StrCh (ss.Col [j], '=')))
{DBG("Syn::LoadFxF `s: no = in `s", p->nm, ss.Col [j]);   continue;}
         *eq++ = '\0';
         v = Str2Int (eq);   if (v < 0)  v = 0;   if (v > 127)  v = 127;
         if ((! ch) && (! StrCm (ss.Col [j], CC("fxLvl"))))
            {p->lvl = (ubyte)v;   continue;}
         if (   ch  && (! StrCm (ss.Col [j], CC("fxChMix"))))
            {p->mix = (ubyte)v;   continue;}
         for (k = 0;  k < BITS (st);  k++)
            if (! StrCm (ss.Col [j], CC(st [k].nm)))  break;
         if (k >= BITS (st))
{DBG("Syn::LoadFxF `s: bad setting `s", p->nm, ss.Col [j]);   continue;}
         p->prm [p->n] = st [k].prm;   p->v [p->n++] = (ubyte)v;
      }
   }
TRX("LoadFxF `s np=`d", fnm, pr->Ln);
}


void Syn::LoadFx ()                    // our fx n insert chain presets
{  LoadFxF ("fx.txt", & _fxPre, false);   LoadFxF ("fx_ch.txt", & _fxChn, true);
}


void Syn::FxChSet (ubyte ch, ubyte v)
// fxCh CC:  give channel an insert chain from our pool, load fx_ch.txt
// line v (1 = 1st) into it n set its mix.  0 gives the chain back
{ ubyte    p;
  Channel *c = & _chn [ch];
   if (v > _fxChn.Ln)
{DBG("Syn::FxChSet ch=`d fxCh `d past fx_ch.txt's `d", ch+1, v, _fxChn.Ln);
    return;}
   for (p = 0;  p < BITS (_fxc);  p++)  if (_fxcCh [p] == ch)  break;
   if (v == 0) {                       // give it back
      if (p < BITS (_fxc)) {
         _fxc [p].Pick (FX_NONE, FX_NONE, FX_NONE);   // wipe fer next
         MemSet (_fxc [p]._bL, 0, _nFr * sizeof (smp));
         MemSet (_fxc [p]._bR, 0, _nFr * sizeof (smp));
         _fxcCh [p] = 0xFF;
      }
      c->fxCh = 0;   c->fxc = nullptr;
      return;
   }
   if (p >= BITS (_fxc)) {             // need a new one
      for (p = 0;  p < BITS (_fxc);  p++)  if (_fxcCh [p] == 0xFF)  break;
      if (p >= BITS (_fxc))
{DBG("Syn::FxChSet ch=`d - all `d insert chains in use", ch+1, BITS (_fxc));
       return;}
      _fxcCh [p] = ch;
   }
   _fxc [p].Load (& _fxChn [v-1]);
   c->fxCh = v;   c->fxChMix = _fxChn [v-1].mix;   c->fxc = & _fxc [p];
}


void Syn::Init (char wav)
// init sound output device
// init samples, sounds, voices, buffers, and kick our soundcard writin thread
{ TStr fn, s;
  File f;                              // MidiCfg picked sound descrip
  ulong ln;
TRX("Syn::Init bgn");
   _wav = wav;
   _smp = nullptr;
   _trx = false;                       // TRX() here,  not TRC(),trc.cfg
   _nFr = 64;   _frq = 48000;
TRX("   nFr=`d frq=`d", _nFr, _frq);
   _ranSd = _ranNt = 12345;            // env ran - same every run
   InitLookup ();   LoadEnv ();    // goin live to sound card
   MemSet (_snd, 0, sizeof (_snd));   _nSnd = 0;
   MemSet (_drm, 0, sizeof (_drm));
   for (ubyte c = 0;  c < 128;  c++)  _chn [c].Init ();
   for (ubyt2 v = 0;  v < 256;  v++)  _vc  [v].Init ();
   _maxChn = 0;
   _maxVc  = _nVc = _vcNo = _dth = 0;
   _maxLvl = 1.0;
   _intp = new smp [_nFr];
   _mixL = new smp [_nFr];   _mixR = new smp [_nFr];
   _fx1L = new smp [_nFr];   _fx1R = new smp [_nFr];
   _fx2L = new smp [_nFr];   _fx2R = new smp [_nFr];
   MemSet (_intp, 0, _nFr*sizeof(smp));
   MemSet (_mixL, 0, _nFr*sizeof(smp));   MemSet (_mixR, 0, _nFr*sizeof(smp));
   MemSet (_fx1L, 0, _nFr*sizeof(smp));   MemSet (_fx1R, 0, _nFr*sizeof(smp));
   MemSet (_fx2L, 0, _nFr*sizeof(smp));   MemSet (_fx2R, 0, _nFr*sizeof(smp));
   _fx [0].Init (_frq, _nFr);   _fx [1].Init (_frq, _nFr);
   _fx [0].Pick (FX_PLT, FX_NONE, 0);  // fx1 plate
   _fx [1].Pick (FX_CHO, FX_NONE, 0);  // fx2 chorus
   for (ubyte p = 0;  p < BITS (_fxc);  p++)      // insert chain pool
      {_fxc [p].Init (_frq, _nFr);   _fxcCh [p] = 0xFF;}
   LoadFx ();                          // to .wav file or live to pipewire
   if (! (_wav = wav))  _sn.Init ("syn", Mix, _frq, _nFr);
TRX("Syn::Init end");                  // stereo sbyt2 (to double buffer)
}


void Syn::Quit ()
{
TRX("Syn::Quit bgn");
   if (! _wav)  _sn.Quit ();
   WipeSnd ();
   if (_intp)  delete [] _intp;   if (_mixL)  delete [] _mixL;
                                  if (_mixR)  delete [] _mixR;
   delete [] _fx1L;   delete [] _fx1R;   delete [] _fx2L;   delete [] _fx2R;
   _fx [0].Quit ();   _fx [1].Quit ();
   for (ubyte p = 0;  p < BITS (_fxc);  p++)  _fxc [p].Quit ();
TRX("Syn::Quit end");
}
