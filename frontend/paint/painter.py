import numpy as np,cairo,math,sys,os
from PIL import Image,ImageFilter
W,H,R=int(os.environ.get("PAINT_W","2600")),int(os.environ.get("PAINT_H","420")),800
A=W*H/(2600*420)
T=float(os.environ.get("PAINT_TREE",".74"))
K=int(os.environ.get("PAINT_SCALE","2"))
CRISP=os.environ.get("PAINT_CRISP")=="1"
X=lambda r:W-R-r
hexa=lambda h:np.array([int(h[i:i+2],16) for i in (1,3,5)],float)/255
def ramp(stops,t):
    t=np.clip(np.asarray(t,float),0,1);c=np.array([hexa(s) if isinstance(s,str) else s for s in stops]);p=t*(len(c)-1);i=np.minimum(p.astype(int),len(c)-2);f=(p-i)[...,None];return c[i]*(1-f)+c[i+1]*f
def noise(rng,w,h,sx,sy,octaves=4):
    out=np.zeros((h,w));amp=1;tot=0
    for _ in range(octaves):
        a=rng.random((max(2,int(h/sy)+3),max(2,int(w/sx)+3))).astype('f4')
        out+=amp*np.asarray(Image.fromarray(a).resize((w,h),Image.BICUBIC));tot+=amp;amp*=.5;sx=max(sx/2,1);sy=max(sy/2,1)
    return out/tot
def surface(rgb=None):
    s=cairo.ImageSurface(cairo.FORMAT_ARGB32,W*K,H*K)
    if rgb is not None:
        a=np.ndarray((H*K,W*K,4),np.uint8,s.get_data());b=(np.clip(rgb,0,1)*255).astype('u1');a[...,0]=b[...,2];a[...,1]=b[...,1];a[...,2]=b[...,0];a[...,3]=255;s.mark_dirty()
    c=cairo.Context(s);c.scale(K,K);c.set_line_cap(cairo.LINE_CAP_ROUND);return s,c
def pixels(s):
    s.flush();a=np.ndarray((H*K,W*K,4),np.uint8,s.get_data()).copy();return a[...,[2,1,0,3]]
ridge=lambda rng,base,amp,l:(lambda n:(lambda x:base+amp*(np.interp(x,np.linspace(-50,W+50,len(n)),n)-.5)))(noise(rng,600,2,600*l/W,2,4)[0])
def bell(x,c,w,a): return a*np.exp(-((x-c)/w)**2)
def knoll(x): r=W-R-x;return 62+bell(r,110,330,34)+5*np.sin(r/170)
def underpaint(P,rng):
    yy,xx=np.mgrid[0:H*K,0:W*K]/K
    n=noise(rng,W*K,H*K,420*K,70*K,5);f=ramp(P['sky'],yy/(H*.86)+(n-.5)*.34)
    mx,my=P['orb'];d=np.hypot(xx-mx,yy-my)
    glow=np.exp(-d/150)*.55+np.exp(-d/55)*.5;f+=glow[...,None]*(hexa(P['glow'])-f)*P['shine']
    c=noise(rng,W*K,H*K,330*K,44*K,6);band=np.clip(1-np.abs(yy-H*.42)/(H*.42),0,1)
    m=np.clip((c*.75+band*.28-.56)*5.5,0,1);up=np.clip((c-np.roll(c,-9*K,0))*9+.45,0,1)
    cl=ramp(P['cloud'],up*.7+glow*.7);f+=(m*P['cloudiness'])[...,None]*(cl-f)
    for base,amp,l,col,mist in P['far']:
        top=H-ridge(rng,base,amp,l)(xx[0]);k=np.clip((yy-top)*K/1.5,0,1);depth=np.clip((yy-top)/70,0,1)
        g=hexa(col)+(hexa(mist)-hexa(col))*(depth**1.3)[...,None]*.8;g=g+(noise(rng,W*K,H*K,60*K,24*K,4)-.5)[...,None]*.07;f+=k[...,None]*(g-f)
    if P.get('veil'):
        v=np.clip((X(380)-xx)/420,0,1);v=v*v*(3-2*v)*.62;f=f+(hexa(P['veil'])-f)*v[...,None]
    return np.clip(f,0,1)
def strokes(c,f,rng,n,l,w,alpha,angle=0,spread=.35,jit=.03):
    x=rng.uniform(0,W,n);y=rng.uniform(0,H,n);col=f[(y*K).astype(int),(x*K).astype(int)]+rng.normal(0,jit,(n,1))+rng.normal(0,jit*.4,(n,3))
    a=angle+rng.normal(0,spread,n);L=rng.uniform(.5,1.3,n)*l;Z=rng.uniform(.5,1.4,n)*w
    for i in range(n):
        c.set_source_rgba(*np.clip(col[i],0,1),alpha);c.set_line_width(Z[i]);dx,dy=math.cos(a[i])*L[i],math.sin(a[i])*L[i];c.move_to(x[i]-dx,y[i]-dy);c.curve_to(x[i]-dx*.3,y[i]-dy*.3-2,x[i]+dx*.3,y[i]+dy*.3-2,x[i]+dx,y[i]+dy);c.stroke()
def orb(c,P):
    mx,my=P['orb'];z=P['orb_size']
    g=cairo.RadialGradient(mx-z*.3,my-z*.3,z*.1,mx,my,z);a,b=hexa(P['disc'][0]),hexa(P['disc'][1]);g.add_color_stop_rgb(0,*a);g.add_color_stop_rgb(.6,*(a*.6+b*.4));g.add_color_stop_rgb(1,*b)
    for q,al in((3.2,.05),(2.3,.07),(1.65,.1),(1.25,.16)):
        h=cairo.RadialGradient(mx,my,z*.8,mx,my,z*q);h.add_color_stop_rgba(0,*hexa(P['halo']),al*2);h.add_color_stop_rgba(1,*hexa(P['halo']),0);c.set_source(h);c.arc(mx,my,z*q,0,7);c.fill()
    c.set_source(g);c.arc(mx,my,z,0,7);c.fill()
    if P.get('craters'):
        for dx,dy,q in((-.35,-.1,.2),(.2,.3,.26),(.3,-.35,.14),(-.1,.5,.12),(.02,-.05,.1)):
            g=cairo.RadialGradient(mx+dx*z,my+dy*z,0,mx+dx*z,my+dy*z,q*z);e=hexa('#d8bf98');g.add_color_stop_rgba(0,*e,.55);g.add_color_stop_rgba(.75,*e,.4);g.add_color_stop_rgba(1,*e,0);c.set_source(g);c.arc(mx+dx*z,my+dy*z,q*z,0,7);c.fill()
def stars(c,P,rng):
    for _ in range(P.get('stars',0)):
        x,y=rng.uniform(0,W),rng.uniform(0,H*.6)
        if math.hypot(x-P['orb'][0],y-P['orb'][1])<90: continue
        z=rng.choice([.5,.7,.9,1.3],p=[.45,.3,.17,.08]);c.set_source_rgba(1,.95,.84,rng.uniform(.35,.95));c.arc(x,y,z,0,7);c.fill()
def meadow(c,P,rng,tree):
    xs=np.arange(0,W+9,8);c.move_to(0,H)
    for x in xs: c.line_to(x,H-knoll(x))
    c.line_to(W,H);c.close_path();e=cairo.LinearGradient(0,H-100,0,H-20);e.add_color_stop_rgb(0,*hexa(P['grass'][3]));e.add_color_stop_rgb(1,*hexa(P['grass'][1]));c.set_source(e);c.fill()
    n=36000;x=rng.uniform(0,W,n);t=np.sort(rng.random(n)**.85);y=H-knoll(x)+t*(knoll(x)+14)
    patch=noise(rng,W,H,90,26,3)[np.clip(y,0,H-1).astype(int),x.astype(int)]
    light=.62-.42*t+(patch-.5)*1.25+rng.normal(0,.09,n)
    d=np.hypot((x-tree)/190,(y-(H-knoll(x)+22))/30);light-=.42*np.exp(-d**2);gx=np.hypot((x-P['orb'][0])/330,1);light+=.16*np.exp(-gx**2+1)
    if P.get('lamp'): light+=0
    col=ramp(P['grass'],light);z=4+t*15
    for i in range(n):
        h=z[i]*rng.uniform(.6,1.25);b=rng.normal(.12,.3)*h;c.set_source_rgba(*col[i],.95);c.set_line_width(.7+t[i]*1.1);c.move_to(x[i],y[i]+2);c.curve_to(x[i],y[i]-h*.4,x[i]+b*.4,y[i]-h*.8,x[i]+b,y[i]-h);c.stroke()
def limb(c,P,rng,pts,w0,w1):
    p=np.array(pts,float);t=np.linspace(0,1,40);q=np.array([((1-s)**3*p[0]+3*(1-s)**2*s*p[1]+3*(1-s)*s*s*p[2]+s**3*p[3]) for s in t]);d=np.gradient(q,axis=0);d/=np.linalg.norm(d,axis=1)[:,None];nrm=np.stack([-d[:,1],d[:,0]],1);w=w0+(w1-w0)*t**.8
    a,b=q+nrm*w[:,None]/2,q-nrm*w[:,None]/2;c.move_to(*a[0]);[c.line_to(*v) for v in a[1:]];[c.line_to(*v) for v in b[::-1]];c.close_path();c.set_source_rgb(*hexa(P['bark'][1]));c.fill()
    for _ in range(int(14+w0*11)):
        s=rng.uniform(0,.93);u=rng.uniform(-.5,.5);k=int(s*39);e=min(39,k+rng.integers(3,9));v=q[k]+nrm[k]*w[k]*u;o=q[e]+nrm[e]*w[e]*(u+rng.normal(0,.05));side=(nrm[k][0]*u)*-2
        c.set_source_rgba(*ramp(P['bark'],.42+side*.55+rng.normal(0,.13)),.75);c.set_line_width(rng.uniform(.6,max(1,w0*.07)));c.move_to(*v);c.line_to(*o);c.stroke()
def flower(c,x,y,z,a,col):
    c.save();c.translate(x,y);c.rotate(a);c.scale(1,.8)
    c.set_source_rgba(*np.clip(col,0,1),.96)
    for k in range(5): c.arc(math.cos(k*1.2566)*z*.62,math.sin(k*1.2566)*z*.62,z*.52,0,7);c.close_path()
    c.fill();c.restore()
def blossoms(c,P,rng,pads,density=1.):
    L=np.array(P['light'],float);L/=np.linalg.norm(L)
    for cx,cy,rx,ry,depth in pads:
        n=int(rx*ry*.62*density);v=rng.normal(size=(n,3));v/=np.linalg.norm(v,axis=1)[:,None];v[:,2]=np.abs(v[:,2]);rad=rng.uniform(.72,1.06,n)+.09*np.sin(np.arctan2(v[:,1],v[:,0])*7+cx);lump=noise(rng,64,64,12,12,2)
        px,py=cx+v[:,0]*rx*rad,cy+v[:,1]*ry*rad;lu=lump[((v[:,1]+1)*31).astype(int),((v[:,0]+1)*31).astype(int)]
        light=.46+.44*(v@L)+(lu-.5)*.85+depth+rng.normal(0,.06,n);order=np.argsort(v[:,2]+light*.25);col=ramp(P['bloom'],light);z=rng.uniform(1.5,3.1,n)
        c.save();c.translate(cx,cy);c.scale(rx*.86,ry*.84);c.arc(0,0,1,0,7);c.restore();c.set_source_rgba(*ramp(P['bloom'],.14+depth),.93);c.fill()
        for i in order: flower(c,px[i],py[i],z[i],rng.uniform(0,6.3),col[i])
def tree(c,P,rng,bx,by,s):
    A=lambda x,y:(bx+x*s,by+y*s);pad=lambda l:[(bx+x*s,by+y*s,a*s,b*s,d) for x,y,a,b,d in l]
    blossoms(c,P,rng,pad([(10,-292,96,40,-.2),(104,-258,86,42,-.2),(-80,-262,76,36,-.18),(190,-212,70,36,-.2),(30,-226,90,36,-.28),(-150,-232,50,20,-.2)]))
    limb(c,P,rng,[A(88,-150),A(120,-178),A(150,-188),A(200,-206)],13*s,4*s);limb(c,P,rng,[A(-164,-211),A(-206,-224),A(-246,-222),A(-300,-200)],9*s,2*s)
    limb(c,P,rng,[A(22,12),A(-2,-70),A(64,-110),A(112,-200)],46*s,10*s);limb(c,P,rng,[A(-8,12),A(2,-96),A(-62,-150),A(-172,-213)],50*s,8*s);limb(c,P,rng,[A(8,10),A(4,-70),A(22,-140),A(6,-240)],44*s,7*s)
    for dx,w in((-44,16),(48,18),(-16,20),(26,18)): limb(c,P,rng,[A(dx*.3,-18),A(dx*.5,-4),A(dx*.8,4),A(dx*1.35,11)],w*s,3*s)
    for x,y,l in((-196,-206,44),(-252,-204,52),(-128,-182,34),(120,-158,40),(-286,-200,26)):
        a=A(x,y);b=(a[0]-5*s,a[1]+l*s);c.set_source_rgb(*hexa(P['bark'][1]));c.set_line_width(1.3);c.move_to(*a);c.curve_to(a[0]+4,a[1]+l*s*.4,b[0]+2,b[1]-8,*b);c.stroke()
        for t in np.linspace(.2,1,9):
            for _ in range(3): flower(c,a[0]+(b[0]-a[0])*t+rng.normal(0,3.2*(1.25-t)),a[1]+(b[1]-a[1])*t+rng.normal(0,1.5),rng.uniform(2,3.2),rng.uniform(0,6),ramp(P['bloom'],rng.uniform(.45,.95)))
    blossoms(c,P,rng,pad([(140,-186,68,33,0),(-16,-240,88,36,.04),(-158,-234,50,23,.03),(-214,-228,40,18,.05),(-262,-214,27,13,.06),(74,-208,70,34,.05),(-92,-200,52,24,.04),(-30,-180,42,18,.0),(40,-274,80,34,.1),(-70,-272,60,27,.1)]),1.15)
def fallen(c,P,rng,tx):
    n=900;x=tx-60+rng.normal(0,170,n);y=H-knoll(x)+4+np.abs(rng.normal(0,26,n))
    for i in range(n):
        c.save();c.translate(x[i],y[i]);c.rotate(rng.normal(0,.5));c.scale(rng.uniform(1.6,3),rng.uniform(.7,1.2));c.arc(0,0,1,0,7);c.restore();c.set_source_rgba(*ramp(P['bloom'],rng.uniform(.25,.85)),.85);c.fill()
def finish(s,rng,grain=.02):
    a=pixels(s)[...,:3].astype(float)/255;b=np.asarray(Image.fromarray((a*255).astype('u1')).filter(ImageFilter.GaussianBlur(14*K)),float)/255
    lum=b.max(2,keepdims=True);a=1-(1-a)*(1-b*np.clip(lum-.5,0,1)*(0 if CRISP else .45));g=rng.normal(0,1,(H*K,W*K)) if CRISP else np.asarray(Image.fromarray(rng.normal(0,1,(H*K//2,W*K//2)).astype('f4')).resize((W*K,H*K),Image.BILINEAR));a+=(g*grain*(0 if CRISP else 1))[...,None]
    return Image.fromarray((np.clip(a,0,1)*255).astype('u1'))
def scene(P,seed=4,with_tree=True):
    rng=np.random.default_rng(seed);f=underpaint(P,rng);s,c=surface(f)
    strokes(c,f,rng,int(9000*A),30,11,.35,-.03,.1,.012);strokes(c,f,rng,int(26000*A),13,4.5,.42,-.03,.16,.016);stars(c,P,rng);orb(c,P);tx=X(24)
    f2=pixels(s)[...,:3].astype(float)/255
    meadow(c,P,rng,tx if with_tree else -9999)
    if with_tree: tree(c,P,rng,tx,H-knoll(tx)+6,T);fallen(c,P,rng,tx)
    return finish(s,rng)
NIGHT=dict(sky=['#14123a','#221d57','#3a2f7c','#5d4a9e','#8a68b4'],orb=(X(250),176),orb_size=36,halo='#ffe9c9',disc=('#fffdf2','#f3d9b4'),craters=True,glow='#c9a9e8',shine=.85,cloud=['#2c2566','#5b4a9c','#b493d6','#f3d3ee'],cloudiness=.6,stars=420,
 far=[(150,90,260,'#4a3f8a','#8d72bd'),(118,56,170,'#352d70','#6f5aa8'),(96,34,90,'#262157','#4c3f88')],
 grass=['#120f33','#1e1a4c','#2f2a6b','#473f93','#6b62bd','#a59be6'],bark=['#1b1233','#33234f','#54396f','#8a639c','#c79fca'],bloom=['#4b1f58','#86377f','#c25a9f','#ec8fc0','#ffc4de','#fff0f6'],light=(-.62,-.62,.48))
def bear(P,face='open',book=True):
    sleep=face=='sleep'
    BW,BH,Q=150,130,6;s=cairo.ImageSurface(cairo.FORMAT_ARGB32,BW*Q,BH*Q);c=cairo.Context(s);c.scale(Q,Q);c.translate(75,116);c.scale(.86,.86);c.set_line_cap(cairo.LINE_CAP_ROUND);rng=np.random.default_rng(2)
    L=np.array(P['light'],float);L/=np.linalg.norm(L);lamp=hexa(P['lamp']);power=P['lamp_power']
    def warm(x,y): return power*np.exp(-np.hypot(x/34,(y+44)/24)**2)
    def fur(cx,cy,rx,ry,shade=0,n=None,length=4.2,rot=0):
        c.save();c.translate(cx,cy);c.rotate(rot);c.scale(rx*.97,ry*.97);c.arc(0,0,1,0,7);c.restore();c.set_source_rgb(*ramp(P['fur'],.42+shade));c.fill()
        n=n or int(rx*ry*9);a=rng.uniform(0,6.283,n);q=np.sqrt(rng.random(n));u,v=q*np.cos(a),q*np.sin(a);w=np.sqrt(1-np.clip(u*u+v*v,0,1));light=.5+.42*(u*L[0]+v*L[1]+w*L[2])+shade-.16*q**4+rng.normal(0,.055,n)
        x=cx+u*rx*math.cos(rot)-v*ry*math.sin(rot);y=cy+u*rx*math.sin(rot)+v*ry*math.cos(rot);k=warm(x,y)[:,None]*np.clip(.5+v*.5,0,1)[:,None];col=ramp(P['fur'],light);col=col+(lamp-col)*np.clip(k,0,.7)
        for i in np.argsort(q*-1):
            d=math.atan2(v[i]*ry+ry*.35,u[i]*rx)+rng.normal(0,.3);l=length*rng.uniform(.5,1.1);c.set_source_rgba(*np.clip(col[i],0,1),.8);c.set_line_width(rng.uniform(.35,.8));c.move_to(x[i],y[i]);c.line_to(x[i]+math.cos(d)*l*q[i]**.5,y[i]+math.sin(d)*l*q[i]**.5);c.stroke()
    def soft(x,y,z,col,al):
        g=cairo.RadialGradient(x,y,0,x,y,z);g.add_color_stop_rgba(0,*hexa(col),al);g.add_color_stop_rgba(1,*hexa(col),0);c.set_source(g);c.arc(x,y,z,0,7);c.fill()
    c.save();c.scale(1,.16);g=cairo.RadialGradient(4,6,10,4,6,66);g.add_color_stop_rgba(0,*hexa(P['shade']),.75);g.add_color_stop_rgba(1,*hexa(P['shade']),0);c.set_source(g);c.arc(4,6,66,0,7);c.fill();c.restore()
    fur(0,-28,31,31,-.06)
    for k in(-1,1):
        fur(k*28,-8,15,11.5,-.02 if k<0 else -.1);soft(k*30,-6,7.5,P['pad'],.85);[soft(k*30+d,-13.5+abs(d)*.35,2.5,P['pad'],.8) for d in(-5,0,5)]
    c.save()
    if sleep: c.translate(0,-54);c.rotate(.13);c.translate(0,54)
    for k in(-1,1): fur(k*24,-103,11,11,-.04 if k<0 else -.12);soft(k*23.5,-101.5,7,P['blush'],.8)
    fur(0,-79,36,30,.03,length=4.6);fur(0,-69,15,10.5,.13,900,3)
    for k in(-1,1): soft(k*22,-69,9,P['blush'],.75)
    ink=hexa('#241631')
    if face in('sleep','joy'):
        c.set_source_rgb(*ink);c.set_line_width(2.1)
        for k in(-1,1): c.arc(k*14,-82 if sleep else -77,4.8,*((.25,2.9) if sleep else (3.4,6.02)));c.stroke()
    else:
        for k in(-1,1):
            dx,dy=(3,-3) if face=='think' else (0,0);c.save();c.translate(dx,dy);c.set_source_rgb(*ink);c.save();c.translate(k*14,-80);c.scale(3.7,4.7);c.arc(0,0,1,0,7);c.restore();c.fill();c.set_source_rgba(1,1,1,.95);c.arc(k*14-1.2,-82,1.35,0,7);c.fill();c.set_source_rgba(1,.8,.6,.6);c.arc(k*14+1.2,-78,.8,0,7);c.fill();c.restore()
    c.save();c.translate(0,-73.5);c.scale(4,2.7);c.arc(0,0,1,0,7);c.restore();c.set_source_rgb(*ink);c.fill();c.set_source_rgba(1,1,1,.6);c.arc(-1.2,-74.6,.9,0,7);c.fill()
    if face=='joy':
        c.move_to(-5.5,-68.5);c.curve_to(-4,-60,4,-60,5.5,-68.5);c.close_path();c.set_source_rgb(*hexa('#8c2f4a'));c.fill();c.arc(0,-64.2,2.6,0,7);c.set_source_rgb(*hexa('#ff9aa2'));c.fill()
    c.set_source_rgb(*ink);c.set_line_width(1.5);c.move_to(0,-71);c.line_to(0,-68.5);c.stroke();c.arc(-2.6,-68.6,2.6,.1,2.4);c.stroke();c.arc(2.6,-68.6,2.6,.7,3.04);c.stroke();c.restore()
    for t in np.linspace(-1,1,62):
        x=t*27;y=-51+6*(1-t*t);c.set_source_rgb(*ramp(P['scarf'],.62-.3*t+rng.normal(0,.07)));c.set_line_width(1.9);c.move_to(x-1.5,y-5);c.line_to(x+1.5,y+4.5);c.stroke()
    for i in range(9):
        for t in range(9): c.set_source_rgb(*ramp(P['scarf'],.5-.05*i+rng.normal(0,.06)));c.set_line_width(1.7);c.move_to(14+i*1.35,-46+t*2.4);c.line_to(15.4+i*1.35,-43+t*2.4);c.stroke()
    soft(0,-44,44,P['lamp'],.32*power);by=8 if sleep else 0
    if book:
        for k in(-1,1):
            g=cairo.LinearGradient(0,0,k*32,0);a,b=(ramp(P['book'],x) for x in((.62,.95) if k<0 else(.25,.6)));g.add_color_stop_rgb(0,*a);g.add_color_stop_rgb(1,*b);c.set_source(g);c.move_to(0,-32+by);c.curve_to(k*10,-40+by,k*22,-40+by,k*32,-37+by);c.line_to(k*31,-10+by);c.curve_to(k*21,-13+by,k*10,-12+by,0,-5+by);c.close_path();c.fill()
            c.set_source_rgb(*hexa(P['page']));c.move_to(0,-34+by);c.curve_to(k*9,-43+by,k*20,-43.5+by,k*29,-41+by);c.line_to(k*30,-37+by);c.curve_to(k*20,-39.5+by,k*10,-39+by,0,-31+by);c.close_path();c.fill()
            c.set_source_rgba(1,.9,.6,.55);c.set_line_width(.8);c.move_to(k*6,-11.5+by);c.curve_to(k*12,-15+by,k*20,-16+by,k*28,-14+by);c.stroke()
        c.set_source_rgba(1,.92,.7,.8);x,y=-16,-25+by;[c.line_to(x+math.cos(i*.6283-1.57)*(5 if i%2==0 else 2.1),y+math.sin(i*.6283-1.57)*(5 if i%2==0 else 2.1)) for i in range(10)];c.close_path();c.fill()
    for k in(-1,1): fur(k*30,-25+by,9.5,8.5,.04 if k<0 else -.06)
    s.flush();a=np.ndarray((BH*Q,BW*Q,4),np.uint8,s.get_data()).astype(float);al=a[...,3:]/255;rgb=np.where(al>0,a[...,[2,1,0]]/np.maximum(al,1e-3),0);return Image.fromarray(np.dstack([np.clip(rgb,0,255),a[...,3]]).astype('u1'),'RGBA')
NIGHT|=dict(fur=['#43356b','#8a73a8','#cdb5d0','#f4e2e4','#fffaf3'],pad='#9a7fa8',blush='#f08fa0',shade='#0c0926',scarf=['#7c1f45','#b83a5e','#e85f7c','#ff97a5'],book=['#a3601c','#d98e2b','#f6b945','#ffdb7d'],page='#fff3d2',lamp='#ffc56b',lamp_power=.75)
def friend(P,face):
    b=bear(P,face);w,h=170,150;x0=150
    o=np.zeros((h*K,w*K,4));yy,xx=np.mgrid[0:h*K,0:w*K]/K
    g=np.exp(-((xx-w/2)/50)**2-((yy-h+34)/34)**2)*.34*P['lamp_power']*np.clip((w/2-np.abs(xx-w/2))/18,0,1)*np.clip(np.minimum(yy,h-yy)/18,0,1)
    o[...,:3]=hexa(P['lamp']);o[...,3]=g;im=Image.fromarray((o*255).astype('u1'),'RGBA');z=b.resize((int(150*K*.86),int(130*K*.86)),Image.LANCZOS)
    im.alpha_composite(z,((w*K-z.width)//2,h*K-z.height-6*K));return im
