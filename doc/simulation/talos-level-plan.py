import json,re,math,sys
import matplotlib; matplotlib.use('Agg')
import matplotlib.pyplot as plt
a=json.load(open(sys.argv[1])); out=sys.argv[2]
X0,X1,Y0,Y1=[float(v) for v in sys.argv[3:7]]
def yaw(q):
    if not q: return 0.0
    x,y,z,w=q; return math.degrees(math.atan2(2*(w*z+x*y),1-2*(y*y+z*z)))
fig,ax=plt.subplots(figsize=(11,11))
def seg(t,yw,L,**kw):
    # length along local Y, centred on the pivot (walls, fences, windows)
    r=math.radians(yw); dx,dy=-math.sin(r)*L/2, math.cos(r)*L/2
    ax.plot([t[0]-dx,t[0]+dx],[t[1]-dy,t[1]+dy],**kw)
def door(t,yw,L,**kw):
    # plasma door: from the pivot along local -Y for its width (tested in game 2026-12-05)
    r=math.radians(yw); ux,uy=math.sin(r),-math.cos(r)
    ax.plot([t[0],t[0]+ux*L],[t[1],t[1]+uy*L],**kw)
for x in a:
    tr=x.get('ActorTransform',{}); t=tr.get('Translation')
    if not t or not(X0<t[0]<X1 and Y0<t[1]<Y1): continue
    c=x['ActorClass'].split('.')[-1]; nm=x['ActorDisplayName']; yw=yaw(tr.get('Rotation')); sc=tr.get('Scale3D') or [1,1,1]
    if 'ScheduledStatic' in c:
        m=re.search(r'(?:Wall|Fence)[ _](0 )?(\d+)x(\d+)',nm)
        if m and 'Ivy' not in nm:
            L=(0.5 if m.group(1) else float(m.group(2)))*100*sc[1]
            if m.group(1): L=50*sc[1]
            col='saddlebrown' if 'Fence' in nm else ('dimgray' if 'DB_WallSegments' in str(x['Props']) else 'orange')
            seg(t,yw,L,color=col,lw=4 if 'Fence' not in nm else 2, ls='-' if 'Fence' not in nm else '--')
        elif re.search(r'Arc|Wall',nm) and 'Ivy' not in nm:
            ax.plot(t[0],t[1],'s',color='orange',ms=5); ax.annotate(nm[:18],(t[0],t[1]),fontsize=6,color='orange')
        continue
    lab=None
    if 'PlasmaDoor' in c: door(t,yw,sc[1],color='magenta',lw=6); lab='gate %d'%x['ActorID']
    elif 'PlasmaBarrier' in c: seg(t,yw,100*sc[1],color='purple',lw=3,ls=':'); lab=x['Props'].get('Puzzle Name','barrier')
    elif 'Window' in c: seg(t,yw,600,color='cyan',lw=3); lab='window'
    elif 'Emitter' in c: ax.plot(t[0],t[1],'*',ms=16,color='red' if 'Red' in c else 'blue'); lab='T %d'%x['ActorID']
    elif 'Receiver' in c: ax.plot(t[0],t[1],'o',ms=11,mfc='none',mew=3,color='red' if 'Red' in c else 'blue'); lab='R %d'%x['ActorID']
    elif 'Connector' in c: ax.plot(t[0],t[1],'^',ms=11,color='green'); lab='C %d'%x['ActorID']
    elif 'PressurePlate' in c: ax.plot(t[0],t[1],'s',ms=11,color='gold'); lab='plate %d'%x['ActorID']
    elif 'Ladder' in c: ax.plot(t[0],t[1],'H',ms=11,color='black'); lab='ladder'
    elif 'Switch' in c or 'Tetromino_C' in c or 'Star' in c or 'LoweringFence' in c: ax.plot(t[0],t[1],'x',ms=8,color='gray'); lab=c.replace('BP_','')[:14]
    if lab: ax.annotate(lab,(t[0]+30,t[1]+30),fontsize=8)
# unmirrored top view: right = game +Y, up = game +X (the same frame as talos-level-drawio.py)
for ln in ax.lines:
    xs,ys=ln.get_xdata(),ln.get_ydata(); ln.set_data(ys,xs)
for an in ax.texts:
    x,y=an.xy; an.xy=(y,x); tx,ty=an.xyann; an.xyann=(ty,tx)
X0,X1,Y0,Y1=Y0,Y1,X0,X1
ax.set_xlabel('game Y (cm)  ->  right'); ax.set_ylabel('game X (cm)  ->  up')
ax.set_xlim(X0,X1); ax.set_ylim(Y0,Y1); ax.set_aspect('equal'); ax.grid(True,alpha=0.3)
ax.set_xticks(range(int(X0)//100*100,int(X1),200)); ax.set_yticks(range(int(Y0)//100*100,int(Y1),200))
ax.tick_params(labelsize=6); plt.xticks(rotation=90)
ax.set_title('Helios Crossroads 0.level, intersect area (game cm; top view, right = +Y, up = +X)',fontsize=9)
plt.savefig(out,dpi=110,bbox_inches='tight')
