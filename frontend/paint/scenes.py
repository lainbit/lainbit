from painter import *
import os,sys,colorsys
OUT=os.path.join(os.path.dirname(os.path.abspath(__file__)),'../public/scenery/');os.makedirs(OUT,exist_ok=True)
DAYFUR=dict(fur=['#a8807f','#d9b5a6','#f2dac6','#fff1df','#fffbf3'],pad='#d9a08f',blush='#ff8f8f',shade='#1d3a2a',scarf=['#8f2444','#cf3f5e','#ee6179','#ffa0a6'],book=['#2d4f9c','#4173cf','#6fa2f0','#b5d4ff'],page='#fffaf0',lamp='#fff3d0',lamp_power=.0)
MORNING=DAYFUR|dict(sky=['#8ec9ec','#abd9f2','#cbe7f4','#e8f1ee','#fbeedd'],orb=(X(250),176),orb_size=34,halo='#fffbe0',disc=('#fffef2','#fff0b0'),glow='#fff6d8',shine=.8,cloud=['#b5d3ea','#dcecf6','#ffffff','#ffffff'],cloudiness=.9,
 far=[(150,80,260,'#9fcbe0','#d8ecec'),(118,50,170,'#86bfc0','#c2e0d4'),(94,30,90,'#6fae9a','#a9d3b8')],
 grass=['#215740','#37784c','#5a9c55','#86bd60','#b7da7c','#e6f2a8'],bark=['#3f2430','#6a4044','#93605a','#bd8b76','#e5c0a0'],bloom=['#a03d6b','#d7648f','#f28fb0','#ffb6cb','#ffd9e4','#fffafb'],light=(-.62,-.62,.48))
EVENING=DAYFUR|dict(sky=['#4a3580','#8e4a8c','#d9667c','#ff9a6c','#ffcf88'],veil='#47286b',orb=(X(262),236),orb_size=38,halo='#ffe2a0',disc=('#fff6d0','#ffd577'),glow='#ffdf9a',shine=.9,cloud=['#8d4d8f','#dd6f86','#ffae83','#ffe6b0'],cloudiness=.85,
 far=[(146,80,260,'#b25f8c','#f39a80'),(116,50,170,'#8a4a80','#d27880'),(94,30,90,'#673a70','#a85a7c')],
 grass=['#35204d','#573063','#874470','#c0616f','#ee9467','#ffd08a'],bark=['#2c1636','#512a4a','#80455a','#bd7060','#f3b37a'],bloom=['#7c2a60','#bb4778','#e96f8f','#ff9fa4','#ffcdb8','#fff0d8'],light=(-.72,-.4,.5),shade='#2a1238',
 fur=['#8d5a78','#d09a98','#f3cfb4','#ffeacb','#fffaec'],lamp='#ffd890',lamp_power=.25)
def mix(a,b,t): q=hexa(a)*(1-t)+hexa(b)*t;return '#%02x%02x%02x'%tuple(int(v*255) for v in q)
def tone(top,mid,low,hill,deep,bright): return dict(sky=[top,mix(top,mid,.5),mid,mix(mid,low,.6),low],orb=(X(330),244),orb_size=32,halo='#fff6d0',disc=('#fffef0','#fff0b8'),glow=mix(low,'#fffbe0',.6),shine=.75,cloud=[mix(top,hill,.25),mix(mid,low,.5),mix(low,'#ffffff',.45),'#fffaf0'],cloudiness=.85,
 far=[(128,70,260,mix(mid,hill,.38),mix(low,hill,.15)),(102,44,170,mix(mid,hill,.58),mix(low,hill,.32)),(80,26,90,mix(mid,hill,.85),mix(low,hill,.55))],
 grass=[mix(deep,'#120d22',.2),deep,mix(deep,hill,.6),mix(hill,bright,.35),mix(hill,bright,.8),mix(bright,'#fffbe0',.5)],light=(-.6,-.6,.5))
TONES=dict(blue=tone('#5aa5ee','#95cdf8','#ffe9cf','#4c86cf','#234a88','#9fd0f5'),yellow=tone('#ffb84d','#ffd479','#fff1bd','#d88f35','#8a4a22','#ffd76e'),coral=tone('#f97f7a','#ffa78b','#ffdca6','#cc5474','#6e2a5a','#ff9d8c'),green=tone('#55bfa6','#92dcbd','#f3f5c4','#3b9a7a','#185248','#a5e3a0'),
 orange=tone('#ff9152','#ffb771','#ffe3a6','#cf6446','#7a2d3a','#ffb565'),pink=tone('#ee86bd','#ffb0cf','#ffe2c9','#c45c9a','#6d2b64','#ffaecb'),lime=tone('#9fd05c','#cbe883','#fbf7c0','#6aa544','#265a36','#d3ec7c'),sand=tone('#d9b274','#ecd09a','#fff0cf','#b0834f','#60402f','#eccb90'))
TONES['purple']=NIGHT|dict(orb=(X(330),246),orb_size=34,far=[(128,70,260,'#4a3f8a','#8068b4'),(102,44,170,'#352d70','#6353a0'),(80,26,90,'#262157','#463a82')])
def save(im,name,small=True,q=76):
    im.resize((W*3//2,H*3//2),Image.LANCZOS).save(OUT+name+'.webp',quality=q,method=6)
    if small: im.crop(((W-R-720)*K,0,(W-R+170)*K,H*K)).resize((1335,630),Image.LANCZOS).save(OUT+name+'-small.webp',quality=70,method=6)
def job(n):
    if n in('night','morning','evening'):
        P=dict(night=NIGHT,morning=MORNING,evening=EVENING)[n];im=scene(P);save(im,n);friend(P,'open').save(OUT+n+'-friend.webp',quality=86,method=6)
        if n=='night': friend(P,'sleep').save(OUT+'late-friend.webp',quality=86,method=6)
    else:
        im=scene(TONES[n],seed=9,with_tree=False);save(im,n,q=72);im.crop((int(X(390)*K),(H-235)*K,int(X(0)*K),H*K)).resize((480,289),Image.LANCZOS).save(OUT+n+'-thumb.webp',quality=74,method=6)
if __name__=='__main__':
    from multiprocessing import Pool
    with Pool(3) as p: p.map(job,sys.argv[1:] or ['night','morning','evening',*TONES],chunksize=1)
