"""Render all registered swatches directly, preserving stored HEX order.
Windows reference build. The generated skill doesn't depend on this file.
"""
from pathlib import Path
from functools import lru_cache
import json, math, os
from PIL import Image, ImageDraw, ImageFont, ImageColor

here=Path(__file__).resolve().parent
skill=here.parent
records=json.loads((skill/'references/palettes.json').read_text(encoding='utf-8-sig'))
records.sort(key=lambda r:r['id'])
types={'categorical':'分类','continuous':'连续','diverging':'发散','accent':'强调'}
fonts={'reg':'msyh.ttc','bold':'msyhbd.ttc','num':'consola.ttf','key':'consolab.ttf','latin':'arialbd.ttf'}
@lru_cache(None)
def font(f,n):
    return ImageFont.truetype(str(Path(os.environ['WINDIR'])/'Fonts'/fonts[f]), n)
ink='#172D3F'
mute='#4D6575'
teal='#006F67'
light='#C5D0D5'
gray='#F0F4F5'
def rgb(s):
    rgba=ImageColor.getcolor(s,'RGBA')
    return tuple(round(255+(v-255)*rgba[-1]/255) for v in rgba[:3])
def write(draw,x,y,s,f,n,color=ink,anchor='lm',limit=None):
    s=str(s)
    if limit is not None:
        while draw.textlength(s,font=font(f,n))>limit:
            n-=1
        assert n>=15,(s,n)
    bb=draw.textbbox((x,y),s,font=font(f,n),anchor=anchor)
    assert min(bb)>=0 and bb[2]<=draw._image.width and bb[3]<=draw._image.height, (bb,s)
    draw.text((x,y),s,font=font(f,n),fill=color,anchor=anchor)
    return bb
def strip(draw,checks,p,x,y,w,h,*,codes=False):
    a=p['colors']
    gap=3 if codes else 1
    for j,s in enumerate(a):
        l=x+round((w+gap)*j/len(a))
        r=x+round((w+gap)*(j+1)/len(a))-gap
        c=rgb(s)
        outline=light if min(c)>232 else None
        draw.rectangle([l,y,r-1,y+h-1],fill=c,outline=outline)
        checks.append(((l+r)//2,y+h//2,c))
        if codes:
            write(draw,(l+r)//2,y+h+18,s,'num',22,ink,'mm',limit=r-l-5)
def build(full):
    count=math.ceil(len(records)/2)
    if full: w,pad,gap,top,rh,end=4240,84,112,260,116,120
    else: w,pad,gap,top,rh,end=1480,40,46,146,37,78
    cw=(w-pad*2-gap)//2
    h=top+count*rh+end
    im=Image.new('RGB',(w,h),'white')
    d=ImageDraw.Draw(im)
    checks=[]
    def t(*args,**kwargs): return write(d,*args,**kwargs)
    n=len(records)
    refs=len(set(p['ref'] for p in records))
    colors=[c for p in records for c in p['colors']]
    ncode=sum(p['source']=='code' for p in records)
    if full:
        t(pad,53,'KY DRAW   /   COLOR ATLAS','latin',32,teal)
        t(pad,130,'科研图表配色手册','bold',71)
        t(pad,203,'色块从左到右与配置中的 HEX 顺序一致。连续和发散色阶显示采样点。','reg',30,mute)
        t(w-pad,92,f'{refs} 张参考图      {n} 组配色      {len(colors)} 个色块','bold',44,ink,'rm')
        t(w-pad,175,f'{ncode} 组源码色，其余为图像近似或关联取色。色板编号前两位对应参考图。','reg',30,mute,'rm')
    else:
        t(pad,29,'KY DRAW   /   COLOR ATLAS','latin',17,teal)
        t(pad,77,'科研图表配色总览','bold',42)
        t(w-pad,45,f'{refs} 张参考图     {n} 组配色     {len(colors)} 个色块','bold',23,ink,'rm')
        t(w-pad,89,'绿色圆点标记源码配色，其余为图像近似或关联取色。','reg',19,mute,'rm')
    d.line((pad,top-15,w-pad,top-15),fill=ink,width=3 if full else 2)
    d.line((w//2,top+3,w//2,h-end-5),fill=light,width=2 if full else 1)
    for i,p in enumerate(records):
        x=pad+(cw+gap)*(i//count)
        y=top+(i%count)*rh
        source=p['source']
        kind='装饰' if not p['charts'] else types[p['type']]
        code=source=='code'
        if full:
            cy=y+20
            t(x,cy,p['id'],'key',31,teal)
            t(x+82,cy,p['name'],'bold',26,limit=cw-680)
            source_label='源码' if code else '图像近似'
            if p.get('sample_ref'):source_label=f'取自图 {p["sample_ref"]}'
            label=f'{kind}     /     {len(p["colors"])} 色'
            if p['id']=='38a':label='第 7 色不透明度 60%      /      '+label
            t(x+cw-200,cy,label,'reg',24,mute,'rm')
            t(x+cw,cy,source_label,'bold' if code else 'reg',24,teal if code else mute,'rm')
            strip(d,checks,p,x,y+42,cw,38,codes=True)
        else:
            cy=y+rh//2
            if code:d.ellipse((x,cy-5,x+10,cy+5),fill=teal)
            t(x+16,cy,p['id'],'key',21,teal if code else mute)
            t(x+66,cy,p['name'],'reg',18,limit=184)
            strip(d,checks,p,x+259,y+5,cw-259,rh-10)
    d.line((pad,h-end+9,w-pad,h-end+9),fill=ink,width=2 if full else 1)
    if full:
        t(pad,h-55,'38a 保留八位 HEX，色块显示为叠加在纯白底上的结果。已合成的像素颜色无法唯一反推透明度。','reg',30,mute)
        t(w-pad,h-55,'ky-draw   /   references/palettes.json','num',30,teal,'rm')
    else:
        t(pad,h-35,'36a 沿用图 35。38a 的第 7 色保留 60% 不透明度，按白底显示。','reg',18,mute)
        t(w-pad,h-35,'KY DRAW    /    sRGB','latin',17,teal,'rm')
    path=skill/'assets'/('palette-preview.png' if full else 'palette-overview.png')
    im.save(path,dpi=(300,300) if full else (144,144))
    img=Image.open(path)
    assert len(checks)==len(colors)
    assert all(img.getpixel((x,y))==c for x,y,c in checks)
    print(path,img.size,len(checks),'swatches verified')
if __name__=='__main__':
    build(False)
    build(True)
