from painter import *
from scenes import DAYFUR
import gi,re,copy,io,os,xml.etree.ElementTree as ET
gi.require_version('Rsvg','2.0')
from gi.repository import Rsvg
NS='{http://www.w3.org/2000/svg}';Z=3;HERE=os.path.dirname(os.path.abspath(__file__));A=os.path.join(HERE,'../public/')
root=ET.parse(os.path.join(HERE,'art.svg')).getroot();GO=A+'art/';os.makedirs(GO,exist_ok=True)
TINT=dict(CivilService=('#3f8a52','#ffd35c'),Core=('#3b6cc4','#ffd35c'),Courts=('#8a5a2c','#ffd35c'),Police=('#2f4f86','#ffd35c'),Revenue=('#2d8577','#58d3a5'),Banking=('#b8862f','#ffd35c'),SocialSecurity=('#c24468','#ff8f6b'),Education=('#8a5a2c','#4f9d7c'),Foundations=('#3f4f86','#ffd35c'),Mathematics=('#d6544f','#ff8f6b'),Functional=('#6b4fc0','#ffd35c'),Algorithms=('#8a3f86','#ffd35c'),Systems=('#2f7a78','#ffd35c'),Languages=('#c8503f','#ffd35c'),Theory=('#a8457f','#ffd35c'),Intelligence=('#3f8a52','#ffb13d'),Interfaces=('#5a48b0','#ffb13d'),Software=('#8a5a2c','#ff8f6b'),Networks=('#a8457f','#ffd35c'),Databases=('#c8503f','#ffd35c'),Career=('#b8862f','#ff8f6b'),Writing=('#c24468','#ffd35c'),Portuguese=('#b8622f','#ffd35c'),SchoolMath=('#3b6cc4','#ff8b6b'),Physics=('#6d55c8','#ffd35c'),Chemistry=('#2d8577','#58d3a5'),Biology=('#3d9150','#ffd35c'),History=('#b4533f','#ffd35c'),Geography=('#3f94b8','#ffd35c'),Society=('#c98a3a','#ffd35c'),journal=('#e0546e','#ffd35c'),sheet=('#7a63d0','#ffd35c'),cards=('#7a63d0','#ffd35c'),flame=('#ff9a3d','#ffd35c'),sleep=('#8f7be0','#ffd35c'),parcel=('#cf6a45','#ffd35c'),alarm=('#e0546e','#ffd35c'),bit=('#333','#ffd35c'),face=('#333','#ffd35c'))
MAIN=dict(parcel='#e2a56b',flame='#f2603f',Biology='#58b368',Geography='#6cc3e6')
def raster(el,chain):
    g=ET.Element('svg',{'xmlns':'http://www.w3.org/2000/svg','viewBox':'0 0 240 200','width':str(240*Z),'height':str(200*Z)});q=ET.SubElement(g,'g',{'fill':'none','stroke-linecap':'round','stroke-linejoin':'round','stroke-width':'6'})
    for t in chain: q=ET.SubElement(q,'g',{'transform':t})
    e=copy.deepcopy(el);e.tag=e.tag.replace(NS,'');q.append(e);h=Rsvg.Handle.new_from_data(ET.tostring(g));s=cairo.ImageSurface(cairo.FORMAT_ARGB32,240*Z,200*Z);v=Rsvg.Rectangle();v.width,v.height=240*Z,200*Z;h.render_document(cairo.Context(s),v);s.flush()
    return np.ndarray((200*Z,240*Z,4),np.uint8,s.get_data())[...,3].astype(float)/255
blur=lambda a,r:np.asarray(Image.fromarray((np.clip(a,0,1)*255).astype('u1')).filter(ImageFilter.GaussianBlur(r)),float)/255
def clay(canvas,a,col,rng,thin):
    shadow=np.roll(np.roll(blur(a,7),9,0),5,1)*.34;canvas[...,:3]*=1-(shadow*canvas[...,3])[...,None]
    h=blur(a,5 if thin else 11)+.6*blur(a,3);gy,gx=np.gradient(h);k=9 if thin else 13;shade=np.clip((gx+gy*1.25)*k,-.62,.62);n=np.asarray(Image.fromarray(rng.random((50,60)).astype('f4')).resize((240*Z,200*Z),Image.BICUBIC))-.5+(rng.random(a.shape)-.5)*.35
    yy=np.linspace(.06,-.1,200*Z)[:,None];c=hexa(col)*np.ones(a.shape+(3,));lit=shade+yy+n*.07
    c=np.where(lit[...,None]>0,c+(np.array([1,.98,.92])-c)*np.clip(lit,0,1)[...,None]*.9,c*(1+np.clip(lit,-1,0)[...,None]*np.array([.75,.9,.7])))
    canvas[...,:3]=c*a[...,None]+canvas[...,:3]*(1-a[...,None]);canvas[...,3]=a+canvas[...,3]*(1-a)
def walk(node,chain,out):
    for e in node:
        t=e.get('transform');e2=copy.copy(e);tag=e.tag.replace(NS,'')
        if tag=='g': walk(e,chain+([t] if t else []),out)
        else: out.append((tag,e,chain))
FACES={'#bear':'open','#think':'think','#joy':'joy','#sleepy':'sleep'};cache={}
def put_bear(canvas,face,x,y,s):
    if face not in cache: cache[face]=bear(DAYFUR|dict(shade='#2a1a3a',light=(-.5,-.6,.62)),face,False)
    b=cache[face];w,h=int(150*Z*s*1.02),int(130*Z*s*1.02);b=b.resize((w,h),Image.LANCZOS);lay=Image.new('RGBA',(240*Z,200*Z));lay.paste(b,(int(x*Z-w/2),int(y*Z-h*116/130)));v=np.asarray(lay,float)/255;a=v[...,3:]
    canvas[...,:3]=v[...,:3]*a+canvas[...,:3]*(1-a);canvas[...,3:]=a+canvas[...,3:]*(1-a)
def paint(sym):
    name=sym.get('id');rng=np.random.default_rng(5);dark,accent=TINT[name];cream=MAIN.get(name,'#fff3df');pick=lambda v:{'#fff8ea':cream,'var(--outline)':dark,'var(--tone)':accent}.get(v,v)
    canvas=np.zeros((200*Z,240*Z,4));items=[];walk(sym,[],items)
    if name=='face': b=bear(DAYFUR|dict(light=(-.5,-.6,.62)),'open',False);return b.crop((int(150*6*.2),0,int(150*6*.8),int(130*6*.69)))
    for tag,e,chain in items:
        if tag=='use':
            t=' '.join(chain+[e.get('transform') or '']);m=re.findall(r'translate\(([-\d.]+) ([-\d.]+)\)',t)[-1];s=re.findall(r'scale\(([\d.]+)\)',t);put_bear(canvas,FACES[e.get('href')],float(m[0]),float(m[1]),float(s[0]) if s else 1);continue
        f,st=e.get('fill'),e.get('stroke');e=copy.deepcopy(e)
        if f and f!='none':
            a_col=pick(f);e.set('fill','#000')
            if st=='none': e.set('stroke','none')
            else: e.set('stroke','#000')
            a=raster(e,chain);clay(canvas,a,a_col,rng,a.sum()<3500)
        else: e.set('stroke','#000');a=raster(e,chain);clay(canvas,a,pick(st) if st else dark,rng,True)
    im=Image.fromarray((np.clip(canvas,0,1)*255).astype('u1'),'RGBA')
    return im.crop((24*Z,76*Z,140*Z,196*Z)) if name=='bit' else im
if __name__=='__main__':
    for sym in root.iter(NS+'symbol'):
        im=paint(sym);n=sym.get('id');t=dict(face=(144,143),bit=(200,207)).get(n,(480,400));im=im.resize(t,Image.LANCZOS);im.save(GO+n+'.webp',quality=84,method=6)
