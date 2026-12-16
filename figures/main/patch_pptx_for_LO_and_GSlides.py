import zipfile,re,sys,subprocess,io,os
import numpy as np
from PIL import Image
src,dst,work=sys.argv[1:4]
assert not os.path.exists(dst), "refusing to overwrite "+dst
z=zipfile.ZipFile(src)
names=z.namelist()
slides=sorted([n for n in names if re.fullmatch(r'ppt/slides/slide\d+\.xml',n)])
# 1. render PNG fallbacks for every SVG used without one
maxn=max(int(m.group(1)) for n in names for m in [re.search(r'media/image(\d+)\.',n)] if m)
fb={}   # svg target -> (new media name, bytes)
newfiles={}; changed={}
def fallback(svg):
    global maxn
    if svg not in fb:
        maxn+=1; out=f"image{maxn}.png"; assert f"ppt/media/{out}" not in names
        p=f"{work}/{os.path.basename(svg)}"; open(p,'wb').write(z.read('ppt/media/'+os.path.basename(svg)))
        subprocess.run(['inkscape',p,'--export-type=png','-w','768',f'--export-filename={work}/{out}'],check=True,capture_output=True)
        b=open(f"{work}/{out}",'rb').read(); im=Image.open(io.BytesIO(b)); a=np.array(im.convert('RGBA'))
        assert a[...,3].max()>0, "blank render "+svg
        print(f"  fallback {svg} -> {out} {im.size} visible px {(a[...,3]>0).sum()}")
        fb[svg]=out; newfiles[f"ppt/media/{out}"]=b
    return fb[svg]
transp={}
def has_transparent_bg(png):
    if png not in transp:
        a=np.array(Image.open(io.BytesIO(z.read('ppt/media/'+os.path.basename(png)))).convert('RGBA'))
        vis=a[a[...,3]>0]
        transp[png]=(a[...,3].min()==0, round(100*(vis[:,:3].sum(1)==0).mean(),1))
    return transp[png]
for s in slides:
    rp=s.replace('slides/','slides/_rels/')+'.rels'
    x=z.read(s).decode(); r=z.read(rp).decode()
    rels=dict(re.findall(r'Id="(rId\d+)"[^>]*Target="([^"]+)"',r))
    nextid=max(int(k[3:]) for k in rels)+1
    added={}; nsvg=nclr=nkept=0
    def do_blip(m):
        global nextid,nsvg,nclr,nkept,r
        b=m.group(0)
        emb=re.match(r'<a:blip[^>]*r:embed="(rId\d+)"',b)
        svg=re.search(r'svgBlip[^>]*r:embed="(rId\d+)"',b)
        if svg and not emb:
            assert b.startswith('<a:blip>'),b[:80]
            t=rels[svg.group(1)]
            if t not in added:
                rid=f"rId{nextid}"; nextid+=1; added[t]=rid
                r=r.replace('</Relationships>',f'<Relationship Id="{rid}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="../media/{fallback(t)}"/></Relationships>')
            b='<a:blip r:embed="%s">'%added[t]+b[len('<a:blip>'):]; nsvg+=1
        c=re.search(r'<a:clrChange>.*?</a:clrChange>',b,re.S)
        if c and emb:
            frm=re.search(r'<a:clrFrom><a:srgbClr val="(\w+)"',c.group(0)).group(1)
            tb,pctblack=has_transparent_bg(rels[emb.group(1)])
            if frm=='000000' and tb and pctblack>50:
                b=b.replace(c.group(0),''); nclr+=1
            else:
                nkept+=1; print(f"  KEPT clrChange {s} {rels[emb.group(1)]} from={frm} transparent_bg={tb} pct_black_visible={pctblack}")
        return b
    x2=re.sub(r'<a:blip\b[^>]*/>|<a:blip\b.*?</a:blip>',do_blip,x,flags=re.S)
    if x2!=x or r!=z.read(rp).decode():
        changed[s]=x2.encode(); changed[rp]=r.encode()
        print(f"{s}: svg fallbacks added {nsvg}, transparent-colour removed {nclr}, kept {nkept}")
tmp=dst+'.tmp'
zo=zipfile.ZipFile(tmp,'w',zipfile.ZIP_DEFLATED)
for i in z.infolist():
    zo.writestr(i.filename,changed.get(i.filename,z.read(i.filename)),compress_type=i.compress_type)
for n,b in newfiles.items(): zo.writestr(n,b,compress_type=zipfile.ZIP_STORED)
zo.close(); os.replace(tmp,dst)
# readback
zn=zipfile.ZipFile(dst); assert zn.testzip() is None
same=sum(zn.read(n)==z.read(n) for n in names)
print(f"readback: {len(zn.namelist())} parts ({len(names)} original + {len(newfiles)} new); {same} byte-identical, {len(names)-same} modified (expected {len(changed)})")
