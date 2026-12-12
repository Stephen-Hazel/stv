import sys
for fn in sys.argv[1:]:
  d=open(fn,'rb').read()[17:17+100*476]
  for n in range(100):
    b=d[n*476:(n+1)*476]
    p=[(b[i*2]<<4)|b[i*2+1] for i in range(238)]
    nm=bytes(p[0:6]).decode('latin1')
    f=p[182:234]
    print("%-6s t=%2d,%2d cfg=%d mix=%s lv=%s rv=%s dl=%s ch=%s eq=%s gt=%s ds=%s ex=%s s2=%d"%(
      nm,f[0],f[1],f[2],f[3:7],f[7:10],f[10:18],f[18:24],f[24:32],
      f[32:40],f[40:44],f[44:46],f[46:50],p[176]))
