// wav.cpp - mostly for my sample editor waver.  actually mostly Syn these days.

#include "wav.h"
#include "midi.h"                      // need MKey,MKey2Str
#include <math.h>

GUID KSDATAFORMAT_SUBTYPE_PCM = {
   0x00000001,0x0000,0x0010,
   {0x80,0x00,0x00,0xaa,0x00,0x38,0x9b,0x71}
};
GUID KSDATAFORMAT_SUBTYPE_IEEE_FLOAT = {
   0x00000003,0x0000,0x0010,
   {0x80,0x00,0x00,0xaa,0x00,0x38,0x9b,0x71}
};

void Wav::Wipe ()  // wipe all data
{  _mf.Shut ();
   _name [0] = '\0';   _mem = nullptr;   _len = 0;
   MemSet (& _fmt, 0, sizeof (_fmt));
   MemSet (& _smp, 0, sizeof (_smp));
}


char *Wav::Load (char *fn)
{ ubyte *p, *pb, *pe;
  ubyt4  l, t;
  CHUNK  chnk;
  ID     id;
  TStr   ts, x;
  bool   got [3];
  static BStr out;
//TRC("Wav::Load `s", fn);
   Wipe ();
   *out = '\0';
   StrCp (_name, fn);   MemSet (got, 0, sizeof (got));
   if ((pb = (ubyte *) _mf.Open (fn)) == NULL)
                                return StrCp (out, "ERROR can't read");
   p = pb;
   if ((l = _mf.Len ()) < 12)   return StrCp (out, "ERROR not a WAV file");
   MemCp (& chnk, p,   8);
   MemCp (id,     p+8, 4);   p += 12;  l -= 12;
   if (MemCm (chnk.tag, "RIFF", 4, 'x'))
                                return StrCp (out, "ERROR no RIFF chunk");
   if (MemCm (id,       "WAVE", 4, 'x'))
                                return StrCp (out, "ERROR no WAVE id");
   for (pe = p + l;  p < pe;) {
//DBG(" pofs=`08x=`d/`08x=`d", (int)(p-pb), (int)(p-pb), l, l);
      if ((p + 8) > pe)  break;        // hit end?  bail

      MemCp (& chnk, p, 8);   p += 8;
//DBG(" ckSize=`08x=`d", chnk.siz, chnk.siz);
      if (chnk.siz & 0x80000000)  break;    // rogue neg ckSize?  bail
      if (p + chnk.siz > pe)      break;

      if      (MemCm (chnk.tag, "fmt ", 4, 'x') == 0) {
//DBG("  got fmt");
         got [0] = true;
         MemCp (& _fmt, p, _fmtSz = chnk.siz);
      }
      else if (MemCm (chnk.tag, "data", 4, 'x') == 0) {
//DBG("  got data   bytes=`d", chnk.siz);
         got [1] = true;
         _mem = p;   _len = chnk.siz;  // initially #bytes but #samples later
      }
      else if (MemCm (chnk.tag, "smpl", 4, 'x') == 0) {
//DBG("  got smpl");
         got [2] = true;               // optional
         MemCp (& _smp, p, sizeof (WAVESMPL));
      }
      p += EVEN_UP (chnk.siz);
   }
   if (! got [0])  return StrCp (out, "ERROR no fmt chunk");
   if (! got [1])  return StrCp (out, "ERROR no data chunk");
   _real = false;
   if      (_fmt.Format.wFormatTag == WAVE_FORMAT_PCM)         _real = false;
   else if (_fmt.Format.wFormatTag == WAVE_FORMAT_IEEE_FLOAT)  _real = true;
   else if (_fmt.Format.wFormatTag == WAVE_FORMAT_EXTENSIBLE) {
      if      (! MemCm (RC(char *,& _fmt.SubFormat),
                        RC(char *,& KSDATAFORMAT_SUBTYPE_PCM),
                        sizeof (GUID), 'x'))                   _real = false;
      else if (! MemCm (RC(char *,& _fmt.SubFormat),
                        RC(char *,& KSDATAFORMAT_SUBTYPE_IEEE_FLOAT),
                        sizeof (GUID), 'x'))                   _real = true;
      else         return StrCp (out, "ERROR format unknown");
   }
   else            return StrCp (out, "ERROR format unknown");
   if (_fmt.Format.nChannels > 2)
                   return StrCp (out, "ERROR beyond 2 channels");
// whew, the damn thing is ok
   _frq  =  _fmt.Format.nSamplesPerSec;
   _mono = (_fmt.Format.nChannels == 1) ? true : false;
   _bits =  _fmt.Format.wBitsPerSample;
   _byts =  _fmt.Format.nBlockAlign / (_mono ? 1 : 2);
   _len /=  _byts                   * (_mono ? 1 : 2);
   _bgn = 0;   _end = _len - 1;
//TRC(" frq=`d bits=`d byts=`d real=`b mono=`b len=`d bgn=`d end=`d",
//_frq,_bits,_byts,_real,_mono,_len,_bgn,_end);
   if (! got [2]) {                    // no 'smpl' chunk so init one
                   TRC(" no smpl so clear _smp cept key=4c,lBgn=lEnd=len");
      MemSet (& _smp, 0, sizeof (_smp));
      _smp.per = 1000000000 / _frq;   _smp.key = MKey ("4c");
                                      _smp.bgn = _smp.end = _len;
      _loop = false;   _lBgn = _lEnd = _len;
      _key = (ubyte)_smp.key;   _cnt = 0;
   }
   if (got [2]) {                      // smpl is ILLDEFINED, check stuph !
//TRC(" got smpl - per=`d key=`d cnt=`d num=`d loop=`d bgn=`d end=`d",
//_smp.per,_smp.key,_smp.cnt,_smp.num,_smp.loop,_smp.bgn,_smp.end);
      _key  = (ubyte)_smp.key;
      _cnt  = (ubyte)((ubyt4)_smp.cnt/((ubyt4)0x80000000/50));
      _loop = _smp.num ? true : false;
      _lBgn = _smp.bgn;   _lEnd = _smp.end;
//TRC(" key=`s cnt=`d loop=`b lBgn=`d lEnd=`d",
//MKey2Str(x,_key), _cnt, _loop, _lBgn, _lEnd);
      if      (! _loop)        {_lBgn = _lEnd = _len;
//TRC("   no loop so lBgn=lEnd=len");
      }
      else if (_lBgn > _lEnd)  {t = _lEnd;   _lEnd = _lBgn;   _lBgn = t;
//TRC("   swapped lBgn n lEnd");
      }
      if (_loop) {
         if (_lEnd == _len) {          // stab at solving old sample editors
//TRC("   lBgn--,lEnd-- cuz lEnd==len");
            _lBgn--;   _lEnd--;        // setting loop bgn starting at 1 :/
         }
         if ((_lBgn >= _len) || (_lEnd >= _len)) {
            _loop = false;   _lBgn = _lEnd = _len;
//TRC("   lBgn or lEnd >= len so loop off");
         }
      }
      _smp.num = _loop?1:0;   _smp.bgn = _lBgn;   _smp.end = _lEnd;
   }
//TRC(" Wav::Load fn=`s\nfrq=`d bits=`d byts=`d real=`b mono=`b "
//    "len=`d bgn=`d end=`d loop=`b lBgn=`d lEnd=`d key=`s cnt=`d",
//FnName(fn,_name),_frq,_bits,_byts,_real,_mono,
//_len,_bgn,_end,_loop,_lBgn,_lEnd,MKey2Str(ts,_key),_cnt);
   return nullptr;
}


// then update _frq, _bgn, _end,   _key, _cnt,   _loop, _lBgn, _lEnd
//    BUTT  _mono,_real,_bits,_byts,_len can't be updated !!


void Wav::Save (char *fni)
// always makes a smpl chunk and hasta be mono/stereo
{ File  f;
  TStr  fn;
  ubyt4 ln1, ln2, ln3, ln4;
//DBG("Wav::Save '`s'", fni);
   if (_fmt.Format.nChannels > 2)
      {DBG("Wav::Save can't do beyond stereo");   return;}
//TStr x;
//DBG(" frq=`d bits=`d byts=`d real=`b mono=`b len=`d bgn=`d end=`d "
//"loop=`b lBgn=`d lEnd=`d key=`s cnt=`d",
//_frq,_bits,_byts,_real,_mono,_len,_bgn,_end,
//_loop,_lBgn,_lEnd,MKey2Str(x,_key),_cnt);
   StrCp (fn, fni);
   _fmt.Format.nSamplesPerSec = _frq;  // ONLY _fmt change is frq !

// rebuild _smp
   _smp.per = 1000000000 / _frq;
   _smp.key = _key ? _key : MKey ("4c");
   _smp.cnt = (sbyt4)(_cnt * ((ubyt4)0x80000000/50));
   if (! _loop)  {_smp.num = 0;   _lBgn = _lEnd = _end-_bgn+1;}
   else           _smp.num = 1;
   _smp.bgn = _lBgn - _bgn;
   _smp.end = _lEnd - _bgn;
//DBG(" smp manuf=`d prod=`d per=`d key=`d cnt=`d "
//    "sfmt=`d sofs=`d num=`d dat=`d cue=`d "
//    "loop=`d bgn=`d end=`d frc=`d times=`d",
//_smp.manuf,_smp.prod,_smp.per,_smp.key,_smp.cnt,
//_smp.sfmt,_smp.sofs,_smp.num,_smp.dat,_smp.cue,
//_smp.loop,_smp.bgn,_smp.end,_smp.frc,_smp.times);

// calc lengths n dump into a file
   ln4 = sizeof (WAVESMPL);
   ln3 = _end - _bgn + 1;  if (ln3 == 0) {
//DBG("got end-bgn+1=0 :(");
      return;
   }
   if (! _mono) ln3 <<= 1;   ln3 *= _byts;
   ln2 = _fmtSz;
   ln1 = 4 + 8 + ln2 + 8 + ln3;   ln1 += (8 + ln4);   // smpl too
   if (! f.Open (fn, "w")) {
//DBG("can't write '`s'", fn);
      return;
   }
   f.Put ("RIFF");  f.Put (& ln1, 4);  f.Put ("WAVE");
   f.Put ("fmt ");  f.Put (& ln2, 4);  f.Put (& _fmt, ln2);
   f.Put ("data");  f.Put (& ln3, 4);
   f.Put (& ((ubyte *)_mem) [_bgn*(_mono?1:2)*_byts], ln3);
   f.Put ("smpl");  f.Put (& ln4, 4);  f.Put (& _smp, ln4);
   f.Shut ();
}


Wav::Wav (): _mem (nullptr), _len (0)  {_name [0] = '\0';}

Wav::~Wav ()  {Wipe ();}


//______________________________________________________________________________
void Wav::New (ubyt4 frq, ubyte bits, bool real, bool mono,
               void *mem, ubyt4 len)
// set up a wav from yer own mem (len in SAMPLES) so ya can Save it
{  Wipe ();
   _frq  = frq;   _bits = bits;   _byts = bits / 8;   _real = real;
   _mono = mono;  _mem  = mem;    _len  = len;
   _bgn  = 0;     _end  = len - 1;
   _loop = false; _lBgn = _lEnd = len;
   _key  = MKey ("4c");   _cnt = 0;
   _fmt.Format.wFormatTag      = real ? WAVE_FORMAT_IEEE_FLOAT
                                      : WAVE_FORMAT_PCM;
   _fmt.Format.nChannels       = mono ? 1 : 2;
   _fmt.Format.nSamplesPerSec  = frq;
   _fmt.Format.nBlockAlign     = _fmt.Format.nChannels * _byts;
   _fmt.Format.nAvgBytesPerSec = _fmt.Format.nBlockAlign * frq;
   _fmt.Format.wBitsPerSample  = bits;
   _fmt.Format.cbSize          = 0;
   _fmtSz = real ? 18 : 16;
}


real Wav::Get (ubyt4 i)                // interleaved sample i as -1..1
{ ubyte *p = & SC(ubyte *,_mem) [i * _byts];
   if (_real)  return (_byts == 4) ? *((float *)p) : *((double *)p);
   switch (_byts) {
      case 1:  return ((real)*p - 128.) / 128.;
      case 2:  return *((sbyt2 *)p) / 32768.;
      case 3:  return (sbyt4)( ((ubyt4)p [0] <<  8) | ((ubyt4)p [1] << 16) |
                               ((ubyt4)p [2] << 24) ) / 2147483648.;
   }
   return *((sbyt4 *)p) / 2147483648.;
}


void Wav::Put (ubyt4 i, real v)        // set interleaved sample i (int clips)
{ ubyte *p = & SC(ubyte *,_mem) [i * _byts];
  real   sc = (real)((ubyt8)1 << (_byts * 8 - 1));
  sbyt8  s;
   if (_real) {
      if (_byts == 4)  *((float *)p) = (float)v;   else *((double *)p) = v;
      return;
   }
   s = (sbyt8)floor (v * sc + .5);
   if (s > (sbyt8)sc - 1)  s = (sbyt8)sc - 1;
   if (s < -(sbyt8)sc)     s = -(sbyt8)sc;
   switch (_byts) {
      case 1:  *p = (ubyte)(s + 128);                         break;
      case 2:  *((sbyt2 *)p) = (sbyt2)s;                      break;
      case 3:  p [0] = (ubyte)s;   p [1] = (ubyte)(s >> 8);
               p [2] = (ubyte)(s >> 16);                      break;
      default: *((sbyt4 *)p) = (sbyt4)s;
   }
}


real Wav::Lvl (real *pk)
// loudest 400ms window's mean square (100ms hops) n abs peak
{ ubyt4 ch = _mono ? 1 : 2, n = _len * ch, wn, hp, a, e, i;
  real  q, v, mx = 0.;
   wn = (ubyt4)(_frq * .4) * ch;   hp = (ubyt4)(_frq * .1) * ch;
   if (hp == 0)  hp = ch;
   for (*pk = 0., i = 0;  i < n;  i++)
      {v = fabs (Get (i));   if (v > *pk)  *pk = v;}
   for (a = 0;  a < n;  a += hp) {
      e = (a + wn > n) ? n : a + wn;
      for (q = 0., i = a;  i < e;  i++)  {v = Get (i);   q += v * v;}
      q /= (e - a);   if (q > mx)  mx = q;
      if (e >= n)  break;
   }
   return mx;
}


//______________________________________________________________________________
// SynLevel - level each sound dir so they all start equally loud (syn plays em
// as is).  loudness is the loudest 400ms window (mean square) of the top velo
// layer's samples nearest 4c.  one gain per sound so its layers stay balanced
static const real LvTgt = -26.,        // target loudness dB
                  LvPk  = -.3;         // max int peak dB after gain

static bool LvDoDir (void *ptr, char dfx, char *fn)
{ StrArr *a = (StrArr *)ptr;
   if (dfx == 'd')  a->Add (fn);
   return false;
}


static char *DbStr (char *s, real db)  // dB w 1 decimal
{ sbyt4 t = (sbyt4)floor (fabs (db) * 10. + .5);
   return StrFmt (s, "`s`d.`d", (db < 0.) ? "-" : "+", t / 10, t % 10);
}


static ubyte VelOf (char *fn)          // _vNNN_ in fn (just name) else 127
{ char *s = strrchr (fn, '/');
   if (s == nullptr)  s = fn;
   for (;  (s = StrSt (s, CC("_v")));  s += 2)
      if (CHNUM (s [2]) && CHNUM (s [3]) && CHNUM (s [4]) && (s [5] == '_'))
         return (ubyte)Str2Int (& s [2]);
   return 127;
}


static bool LdOk (Wav *w, char *fn)    // Load gives nullptr if ok
{ char *e = w->Load (fn);
   return (e == nullptr) || MemCm (e, CC("ERROR"), 5);
}


static void LvSnd (char *dir, char *to, File *lf)
// level all the .WAVs in dir by one gain
{ FDir   d;
  char   df;
  TStr   fn, tf, s1, s2, s3;
  BStr   ps;
  Wav    w;
  File   f;
  StrArr fl;
  ubyte  vt = 0, v, ky = MKey ("4c");
  ubyt4  i, j, ns, sel [5], dst [5], dk, n, x;
  real   q = 0., pk, pkI = 0., lv, gn, cap, g;
  bool   cp = false;
  ubyte *buf;
// list .WAVs n get top velo layer
   fl.Init ("lvl", 4*1024);
   if ((df = d.Open (fn, dir))) {
      do  if ((df == 'f') && (StrLn (fn) > 4) &&
              (! StrCm (& fn [StrLn (fn)-4], CC(".WAV"))))  fl.Add (fn);
      while ((df = d.Next (fn)));
      d.Shut ();
   }
   if (fl.NRow () == 0)  return;
   for (i = 0;  i < fl.NRow ();  i++)
      if ((v = VelOf (fl.str [i])) > vt)  vt = v;

// pick up to 5 of top layer nearest 4c;  get peak of int wavs while here
   for (ns = i = 0;  i < fl.NRow ();  i++) {
      if (! LdOk (& w, fl.str [i]))  continue;
      if ((! w._real) && (w._len))  {w.Lvl (& pk);   if (pk > pkI)  pkI = pk;}
      if (VelOf (fl.str [i]) != vt)  continue;
      dk = (w._key > ky) ? (w._key - ky) : (ky - w._key);
      for (j = ns;  j && (dst [j-1] > dk);  j--)  if (j < 5)
         {sel [j] = sel [j-1];   dst [j] = dst [j-1];}
      if (j < 5)  {sel [j] = i;   dst [j] = dk;   if (ns < 5)  ns++;}
   }
   for (i = 0;  i < ns;  i++) {
      if (! LdOk (& w, fl.str [sel [i]]))  continue;
      q += w.Lvl (& pk);
   }
   w.Wipe ();
   if ((ns == 0) || (q <= 0.))
      {lf->Put (StrFmt (ps, "level SILENT? `s\n", dir));   return;}
   lv = 10. * log10 (q / ns);   gn = LvTgt - lv;
   if (pkI > 0.) {
      cap = LvPk - 20. * log10 (pkI);
      if (gn > cap)  {cp = true;   g = gn;   gn = cap;}
   }
   lf->Put (StrFmt (ps, "level `s lvl=`s gain=`s`s`s\n",
                    & dir [StrLn (to)+1], DbStr (s1, lv), DbStr (s2, gn),
                    cp ? " CAPPED from " : "", cp ? DbStr (s3, g) : ""));

// scale em all into a writable copy n save via temp fn
   g = pow (10., gn / 20.);
   for (i = 0;  i < fl.NRow ();  i++) {
      if (! LdOk (& w, fl.str [i]))  continue;
      n = w._len * (w._mono ? 1 : 2);
      buf = new ubyte [n * w._byts];
      MemCp (buf, w._mem, n * w._byts);   w._mem = buf;
      for (x = 0;  x < n;  x++)  w.Put (x, w.Get (x) * g);
      StrFmt (tf, "`s.tmp", fl.str [i]);
      w.Save (tf);   w.Wipe ();   delete [] buf;
      f.ReNm (tf, fl.str [i]);
   }
}


void SynLevel (char *to, File *lf)     // level each sound dir under to
{ StrArr dl;
  File   f;
   dl.Init ("lvlDir", 16*1024);
   f.DoDir (to, & dl, (FDoDirFunc)(& LvDoDir));
   for (ubyt4 i = 0;  i < dl.NRow ();  i++)  LvSnd (dl.str [i], to, lf);
}
