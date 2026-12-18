import os
os.environ.update(PAINT_SCALE="2",PAINT_CRISP="1",PAINT_W="2200",PAINT_H="900",PAINT_TREE="1.6")
from scenes import *
def tall(name,P):
    grow=T/.74;tx=X(24);ground=H-knoll(tx)+6
    moon=(W*.86,H*(.17 if name=='night' else .34))
    im=scene(P|dict(orb=moon,orb_size=P['orb_size']*grow,cloudiness=P['cloudiness']*.45))
    im.save(OUT+name+'-tall.webp',quality=90,method=6)
    im.resize((im.width//2,im.height//2),Image.LANCZOS).save(OUT+name+'-tall-small.webp',quality=86,method=6)
if __name__=='__main__':
    for name in sys.argv[1:] or ['night','evening']:
        tall(name,dict(night=NIGHT,evening=EVENING)[name])
