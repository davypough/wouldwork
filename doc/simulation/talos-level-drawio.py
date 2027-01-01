"""Draw.io layout of one Talos Workshop puzzle area from a parsed level (talos-level-traits.py output).
usage: python3 talos-level-drawio.py full.json out.drawio gx0 gx1 gy0 gy1 [names.json]
Frame: diagram right = frame +Y, diagram up = frame +X, metres from (gx0, gy0).  Unmirrored top view.
names.json "frame_yaw" (degrees): the level is first turned by -frame_yaw about the game origin (the
frame); gx0..gy1 and the names.json spans are in that frame (cm), and the check list still gives true
game cm.  Convention: choose frame_yaw so that diagram up (north) is the direction the agent walks when
it first enters the puzzle through its entrance screen; the check list reports it when not.
Also writes out-checks.txt: what the file leaves unsettled (facings, gaps in wall lines,
unknown objects, names.json unknown spans), each with a check method.  names.json "open"
lists spans settled as open by inspection, so their gaps are not reported again; "settled"
maps ActorIDs to a note, and those facings and unknown objects are not reported again.
Axis scales in diagram metres run along the bottom (x) and left (y) edges, a tick every metre
(longer every 5 m) and a number every metre.  The draw.io grid is 0.1 m (2 px), so whatever is dragged snaps
to 0.1 m (D, 2026-12-21); the metre squares are drawn as a locked background picture, cell metre-grid.
An edge (names.json "edges": [gx1,gy1,gx2,gy2,name,note]) is the face between two floor levels, tech type
edge: a solid magenta line, its note in the tooltip (D, 2026-12-21).
An iron fence is a wall that selection sees through, but not beams, jamming, the agent or reach
(told, D, 2026-12-11; talos-objects.md).  A low fence piece (top 1.5 m or less) with a fence hung
upside down above it is an open window (the gap between them: the agent cannot pass but reaches
through; beams pass; D, 2026-12-13), named window<n> in the same order as the wall runs, numbered
after any window the names file names.  Wall runs (straight, one height; pieces of one height on a line
merge even when others are stacked on them) are named wall1, wall2, ... in order of their north-west
ends, north to south, then west to east (an east-west run before a north-south one at a shared corner),
name and top in the tooltip.  Fence runs (straight, one base and one top) are named fence1, fence2, ...
in the same order, drawn as a thin dotted brown line, base and top in the tooltip; a fence on top of a
wall is its own run, with the wall's top as its base, drawn over the wall's line.  A wall run lying
within a taller wall run on its line is not drawn, nor a fence run within a taller fence run of the
same base or within a wall run at least as tall.  A black diamond marks each point where two named wall
runs meet or overlap along a line (a change of height), its tooltip naming both.  The check list
reports each fence run that meets or overlaps a wall run on its line, to confirm the split, unless it
overlaps the wall with its base within 0.3 m of the wall's top, which shows it stands on the wall.
A gate or screen end that stops short of the wall or opening it spans, by under 1 m, is drawn out to
it over the post there (a post acts as a wall); the style key posts=a,b gives the post lengths in m at
the source and target ends, so talos-level-locations.py keeps them opaque.  A gate standing 1 m or more up has its base and top in its
tooltip, which talos-level-locations.py reads.  Windows and lowering fences
keep separate posts (extended, a window or a lowered fence would open them).
A screen is labelled by its names.json name (unnamed: "entrance" for the entrance screen, else "screen
<ActorID>"); the entrance screen's tooltip says "entrance screen of <Puzzle Name>", which
talos-level-locations.py reads.
Heights are not labelled on the diagram (D, 2026-12-06): they are in the tooltips, with positions to
0.1 m.  A transmitter's or receiver's facing is read from its rotation in the file (D, 2026-12-21).
No arrows (D, 2026-12-06): a transmitter's or receiver's facing and a blower's stream are in
their tooltips.  A blower's tooltip and the wiring legend give its controller (or 'always on').
Wall-mounted icons (D, 2026-12-07) lie with a flat side against their wall, 2 px clear of its drawn
line (the 10 cm line its run is drawn on): a transmitter is a half disc filled in its colour, a receiver a
white half disc rimmed in its colour, each curving toward the side it faces; a blower is an orange
triangle pointing along its stream; a ladder is a small black square on the wall face it is climbed
from, so it reads the same on a wall of either direction, its tooltip giving the one-way crossing to the
far side.  Their style key at=x,y keeps the object's own point (diagram metres, to 5 cm) for
talos-level-locations.py.  A mine is a black sun, a jammer a yellow lightning bolt, a time recorder a small white ghost (an
embedded svg image), a connector an orange hexagon.
A fan whose stream (rotated local +Z) points up is a floor blower: a plain orange circle (D, 2026-12-14), its
tooltip giving its stream, its controller and its Cover Type; other fans are wall blowers as above.  An
upward fan with no Cover Type is bare floor gears (told, D, 2026-12-13): the gears alone, a toothed ring,
blowing only with a fan mounted.  An
object of a class with no entry in talos-objects.md (switch, cube, passive mine, fan cover, ...) is an
orange diamond, and the check list reports it until names.json settles it.
A window (WindowMeshActor) is Grate Size m long times its Scale3D Y, centred (D, 2026-12-13).
A pedestal (platform, or an extra of kind platform) is a 1 m translucent orange diamond, and an object
resting on it (an extra "on" it, or one standing at its point) is drawn inside it (D, 2026-12-13).
A sigil (collectible) is a small grey circle drawn on top of everything, so a plate under it does not
hide it (D, 2026-12-13).
A gate is a 2 px blue line, thin enough that two gates 0.2 m apart show as parallel lines (D, 2026-12-13).
A tree (PineDestruction) is a green triangle: while it stands it blocks a buzzer and a beam in its path;
an axe (TalosAxe) is an orange diamond (told, D, 2026-12-13).  names.json "ignore" maps ActorIDs of wall
and fence pieces not to draw (accessories, lintels lying along a wall line) to a note; "windows" lists
spans drawn as windows ([gx1,gy1,gx2,gy2,name,note]); an "extra" object standing by itself gives
"at": [gx,gy] (frame cm) instead of "on".
A transmitter wired to a receiver in the file (Actor Links) is a fixed beam: a thin line in its colour
between the two, beneath everything, its height in the tooltip, and a legend line.  Where it crosses a gate
it is solid up to the first gate and dashed beyond, since it reaches the receiver only while they are open.
A controller is "not <name>" when the file inverts it (Invert Activations), and the whole expression is
"not ..." when the file inverts that (Invert Expression): such a gate opens while its controller is off.
talos-level-locations.py adds its candidate locations to this same diagram."""
import json,re,math,sys
from xml.sax.saxutils import escape
from talos_labels import place_labels,canonical,kept_object_labels
import os,base64
a=json.load(open(sys.argv[1])); out=sys.argv[2]
GX0,GX1,GY0,GY1=[float(v) for v in sys.argv[3:7]]
names=json.load(open(sys.argv[7])) if len(sys.argv)>7 else {}
FY=math.radians(names.get('frame_yaw',0))   # puzzle built at this yaw: turn the level by -FY so its walls lie on the frame axes
for x in a:
    tr=x.get('ActorTransform') or {}; t=tr.get('Translation')
    if not t or not FY: continue
    t[0],t[1]=t[0]*math.cos(FY)+t[1]*math.sin(FY),-t[0]*math.sin(FY)+t[1]*math.cos(FY)
    qx,qy,qz,qw=tr.get('Rotation') or [0,0,0,1]; s2,c2=math.sin(-FY/2),math.cos(-FY/2)
    tr['Rotation']=[c2*qx-s2*qy,c2*qy+s2*qx,c2*qz+s2*qw,c2*qw-s2*qz]
def game(p): return (p[0]*math.cos(FY)-p[1]*math.sin(FY),p[0]*math.sin(FY)+p[1]*math.cos(FY))   # frame cm -> game cm
PX=20; M=40; W=(GY1-GY0)/100; H=(GX1-GX0)/100
def P(gx,gy): return (M+(gy-GY0)/100*PX, M+(H-(gx-GX0)/100)*PX)   # game -> drawio px
def mtr(gx,gy): return ((gy-GY0)/100,(gx-GX0)/100)                 # game -> diagram metres
def yaw(q):
    if not q: return 0.0
    x,y,z,w=q; return math.degrees(math.atan2(2*(w*z+x*y),1-2*(y*y+z*z)))
inside=lambda t: GX0-15<=t[0]<=GX1+15 and GY0-15<=t[1]<=GY1+15
def ends_centred(t,yw,L):
    r=math.radians(yw); dx,dy=-math.sin(r)*L/2, math.cos(r)*L/2
    return (t[0]-dx,t[1]-dy),(t[0]+dx,t[1]+dy)
def ends_door(t,yw,L):
    r=math.radians(yw); return (t[0],t[1]),(t[0]+math.sin(r)*L,t[1]-math.cos(r)*L)
cells=[]; nid=[0]; lines=[]; checks=[]; openings=[]; fields=[]; ontop=[]   # sigils, drawn last so a plate beneath does not hide them
def cid():
    nid[0]+=1; return 'c%d'%nid[0]
def edge(p,q,style,label='',tip=''):
    (x1,y1),(x2,y2)=P(*p),P(*q)
    cells.append(f'<mxCell id="{cid()}" value="{escape(label)}" tooltip="{escape(tip)}" style="{style}" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint x="{x1:.1f}" y="{y1:.1f}" as="sourcePoint"/><mxPoint x="{x2:.1f}" y="{y2:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
def vertex(gx,gy,w,h,style,label='',tip=''):
    x,y=P(gx,gy)
    cells.append(f'<mxCell id="{cid()}" value="{escape(label)}" tooltip="{escape(tip)}" style="{style}" vertex="1" parent="1"><mxGeometry x="{x-w/2:.1f}" y="{y-h/2:.1f}" width="{w}" height="{h}" as="geometry"/></mxCell>')
def axes():
    """Metre scales: x along the bottom edge, y along the left edge."""
    tick='endArrow=none;html=1;strokeWidth=1;strokeColor=#999999;'
    num='text;html=1;fontSize=7;fontColor=#777777;spacing=0;'
    y0=M+H*PX
    svg=f"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 {W*PX:g} {H*PX:g}'><path d='"+''.join(f'M{i*PX} 0V{H*PX:g}' for i in range(int(W)+1))+''.join(f'M0 {H*PX-j*PX:g}H{W*PX:g}' for j in range(int(H)+1))+"' stroke='#E4E4E4' stroke-width='1' fill='none'/></svg>"
    cells.append(f'<mxCell id="metre-grid" value="" tooltip="" style="shape=image;imageAspect=0;locked=1;pointerEvents=0;connectable=0;image=data:image/svg+xml,{base64.b64encode(svg.encode()).decode()};" vertex="1" parent="1"><mxGeometry x="{M}" y="{M}" width="{W*PX:g}" height="{H*PX:g}" as="geometry"/></mxCell>'); cells.insert(0,cells.pop())   # the metre squares, beneath everything
    cells.append(f'<mxCell id="ax-x" value="" tooltip="x axis, m" style="{tick}" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint x="{M}" y="{y0:.1f}" as="sourcePoint"/><mxPoint x="{M+W*PX:.1f}" y="{y0:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
    cells.append(f'<mxCell id="ax-y" value="" tooltip="y axis, m" style="{tick}" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint x="{M}" y="{M}" as="sourcePoint"/><mxPoint x="{M}" y="{y0:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
    for i in range(int(W)+1):
        x=M+i*PX; L=7 if i%5==0 else 4
        cells.append(f'<mxCell id="ax-xt{i}" value="" tooltip="x {i} m" style="{tick}" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint x="{x}" y="{y0:.1f}" as="sourcePoint"/><mxPoint x="{x}" y="{y0+L:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
        cells.append(f'<mxCell id="ax-xn{i}" value="{i}" style="{num}align=center;verticalAlign=top;" vertex="1" parent="1"><mxGeometry x="{x-10}" y="{y0+8:.1f}" width="20" height="10" as="geometry"/></mxCell>')
    cells.append(f'<mxCell id="ax-xl" value="x, m" style="{num}align=left;verticalAlign=top;" vertex="1" parent="1"><mxGeometry x="{M+W*PX+12:.1f}" y="{y0+8:.1f}" width="30" height="10" as="geometry"/></mxCell>')
    for j in range(int(H)+1):
        y=y0-j*PX; L=7 if j%5==0 else 4
        cells.append(f'<mxCell id="ax-yt{j}" value="" tooltip="y {j} m" style="{tick}" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint x="{M}" y="{y:.1f}" as="sourcePoint"/><mxPoint x="{M-L}" y="{y:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
        cells.append(f'<mxCell id="ax-yn{j}" value="{j}" style="{num}align=right;verticalAlign=middle;" vertex="1" parent="1"><mxGeometry x="{M-30}" y="{y-5:.1f}" width="21" height="10" as="geometry"/></mxCell>')
    cells.append(f'<mxCell id="ax-yl" value="y, m" style="{num}align=right;verticalAlign=bottom;" vertex="1" parent="1"><mxGeometry x="{M-34}" y="{M-20}" width="25" height="10" as="geometry"/></mxCell>')
def text(x,y,s,size=10,col='#666666',w=600,h=20):
    cells.append(f'<mxCell id="{cid()}" value="{escape(s)}" style="text;html=1;align=left;verticalAlign=top;fontSize={size};fontColor={col};whiteSpace=wrap;" vertex="1" parent="1"><mxGeometry x="{x}" y="{y}" width="{w}" height="{h}" as="geometry"/></mxCell>')
byid={x['ActorID']:x for x in a}
def nm(x,default):
    return names.get(str(x['ActorID']),default)
def at(p,q=None):  # position text for the check list: diagram metres, then game cm
    if q is None: return '(%.1f,%.1f) m [game %.0f, %.0f]'%(mtr(p[0],p[1])+game(p))
    return '(%.1f,%.1f)-(%.1f,%.1f) m [game %.0f, %.0f to %.0f, %.0f]'%(mtr(p[0],p[1])+mtr(q[0],q[1])+game(p)+game(q))
# ---- walls and fences: collect axis-aligned segments, then merge runs
segs=[]
for x in a:
    tr=x.get('ActorTransform',{}); t=tr.get('Translation')
    if not t or not inside(t) or 'ScheduledStatic' not in x['ActorClass']: continue
    n=x['ActorDisplayName']
    if 'Ivy' in n or 'Painted' in n or 'Ruined' in n or str(x['ActorID']) in names.get('ignore',{}): continue   # names.json "ignore": accessories and pieces that are not standing walls
    m=re.search(r'^(Wall|Fence)[ _](0 )?(\d+)x(\d+)',n)
    if not m: continue
    sc=tr.get('Scale3D') or [1,1,1]
    L=(50 if m.group(2) else int(m.group(3))*100)*sc[1]
    h=int(m.group(4))*sc[2]+t[2]/100
    if L<60: continue                      # 0.5 m pillars: drop, the runs join through them
    p,q=ends_centred(t,yaw(tr.get('Rotation')),L)
    kind='fence' if m.group(1)=='Fence' else 'wall'
    r=tr.get('Rotation') or [0,0,0,1]
    if kind=='fence' and math.hypot(r[0],r[1])>0.7: kind,h='hung',t[2]/100   # upside down: hangs from its translation
    segs.append([kind,p,q,h,x['ActorID'],t[2]/100])   # last: base, read only for a fence
for g in segs:   # a low fence with a fence hung above it is an open window (told, leap-of-faith); any other fence stays one
    if g[0]!='fence': continue
    axis=0 if abs(g[1][0]-g[2][0])<5 else 1
    lo,hi=sorted((g[1][1-axis],g[2][1-axis]))
    g[0]='window' if g[3]<=1.5 and any(u[0]=='hung' and abs(u[1][axis]-u[2][axis])<5 and abs(u[1][axis]-g[1][axis])<30 and min(u[1][1-axis],u[2][1-axis])<=lo+1 and max(u[1][1-axis],u[2][1-axis])>=hi-1 for u in segs) else 'fence'
def runs(segs):
    out=[]
    for kind in ('wall','fence','window'):
        for axis in (0,1):
            s=[g for g in segs if g[0]==kind and abs(g[1][axis]-g[2][axis])<5]
            s=[(round((g[1][axis]+g[2][axis])/2/10)*10,min(g[1][1-axis],g[2][1-axis]),max(g[1][1-axis],g[2][1-axis]),g[3],g[5] if kind=='fence' else 0) for g in s]
            s.sort(key=lambda g:(g[0],round(g[4],1),round(g[3],1),g[1],g[2]))   # by base and height before position, so stacked pieces still merge
            cur=None
            for c,lo,hi,h,b in s:
                if cur and cur[0]==c and lo<=cur[2]+60 and abs(h-cur[3])<0.1 and abs(b-cur[4])<0.1:
                    cur[2]=max(cur[2],hi)
                else:
                    if cur: out.append((kind,axis)+tuple(cur))
                    cur=[c,lo,hi,h,b]
            if cur: out.append((kind,axis)+tuple(cur))
    return out
rr=[]
for kind,axis,c,lo,hi,h,b in runs(segs):
    lo,hi=max(lo,(GY0 if axis==0 else GX0)),min(hi,(GY1 if axis==0 else GX1))
    if hi-lo>=30: rr.append((kind,axis,c,lo,hi,round(h,1),round(b,1)))
named=[]   # (name,axis,c,lo,hi,h) of each drawn wall run, for the junction markers
fences=[]  # the same, plus its base, for each drawn fence run, for the fence-wall checks
nwin=[max([int(m[1]) for v in names.values() if isinstance(v,str) for m in [re.match(r'window(\d+)$',v)] if m]+[0])]   # windows built from fences continue the names file's window numbers
for kind,axis,c,lo,hi,h,b in sorted(rr,key=lambda r:(-round((r[2] if r[1]==0 else r[4])/10),round((r[3] if r[1]==0 else r[2])/10),r[1])):   # by north-west end: north to south, then west to east
    p=(c,lo) if axis==0 else (lo,c); q=(c,hi) if axis==0 else (hi,c)
    (m1,m2),(m3,m4)=mtr(*p),mtr(*q)
    if kind=='window':
        nwin[0]+=1; wn='window%d'%nwin[0]
        edge(p,q,'endArrow=none;html=1;strokeWidth=3;strokeColor=#00AACC;dashed=1;fontSize=9;labelBackgroundColor=#FFFFFF;',wn,f'{wn} (open): ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m, the gap between a low fence (top {h:g} m) and a fence hung above; the agent cannot pass but reaches through; beams pass')
        lines.append((p,q)); continue
    if kind=='fence':
        if any(r[1]==axis and abs(r[2]-c)<30 and r[3]<=lo+1 and r[4]>=hi-1 and ((r[0]=='fence' and r[6]==b and r[5]>h) or (r[0]=='wall' and r[5]>=h)) for r in rr): continue   # a taller fence of its base, or a wall as tall, spans it
        name='fence%d'%(len(fences)+1); fences.append((name,axis,c,lo,hi,h,b))
        edge(p,q,'endArrow=none;html=1;strokeWidth=2;strokeColor=#8B4513;dashed=1;dashPattern=1 2;fontSize=8;fontColor=#8B4513;labelBackgroundColor=#FFFFFF;','',f'{name}: ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m, base {b:g} m, top {h:g} m; iron fence: passes selection sight, not beams, jamming, the agent or reach')
        lines.append((p,q)); continue
    if any(r[0]=='wall' and r[1]==axis and abs(r[2]-c)<30 and r[3]<=lo+1 and r[4]>=hi-1 and r[5]>h for r in rr): continue   # a taller run on the same line spans it
    name='wall%d'%(len(named)+1); named.append((name,axis,c,lo,hi,h))
    edge(p,q,'endArrow=none;html=1;strokeWidth=4;strokeColor=#555555;fontSize=8;fontColor=#555555;labelBackgroundColor=#FFFFFF;','',f'{name}: ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m, top {h:g} m')   # name and top only in the tooltip (D, 2026-12-06)
    lines.append((p,q))
for i,(n1,a1,c1,lo1,hi1,h1) in enumerate(named):   # junctions: two named runs meeting or overlapping along one line
    for n2,a2,c2,lo2,hi2,h2 in named[i+1:]:
        if a1!=a2 or abs(c1-c2)>=30 or lo2>hi1+60 or lo1>hi2+60: continue
        s=(max(lo1,lo2)+min(hi1,hi2))/2   # middle of the gap or overlap between them
        t=((c1+c2)/2,s) if a1==0 else (s,(c1+c2)/2); jx,jy=mtr(*t)
        vertex(t[0],t[1],7,7,'rhombus;fillColor=#000000;strokeColor=#000000;','',f'junction of {n1} (top {h1:g} m) and {n2} (top {h2:g} m) at ({jx:.1f},{jy:.1f}) m')
for n1,a1,c1,lo1,hi1,h1,b1 in fences:   # a fence meeting a wall on its line: on top of it, or beside it?
    for n2,a2,c2,lo2,hi2,h2 in named:
        if a1!=a2 or abs(c1-c2)>=30 or lo2>hi1+60 or lo1>hi2+60: continue
        s0,s1=max(lo1,lo2),min(hi1,hi2)
        if s1>s0 and abs(b1-h2)<=0.3: continue   # its base at the wall's top: it stands on the wall (file)
        p,q=((c1,s0),(c1,s1)) if a1==0 else ((s0,c1),(s1,c1))
        checks.append(f"fence and wall: {n1} (top {h1:g} m) {'overlaps' if s1>s0 else 'meets'} {n2} (top {h2:g} m) at {at(p,q) if s1>s0 else at(p)}.  A fence on top of the wall, or beside it?  Selection sees through a fence's height, not the wall's.  Check: photo-mode camera.")
# ---- devices
wallsegs=[(g[1],g[2]) for g in segs]+[((u[0],u[1]),(u[2],u[3])) for u in names.get('edges',[])]   # a fixture can hang on an edge's face too (to-the-fortress wall-gears1)
def facing(t):  # -> (unit vector away from the nearest wall, its distance, distance of the nearest wall in another direction)
    ds=[]
    for p,q in wallsegs:
        px,py=p; qx,qy=q; dx,dy=qx-px,qy-py; L2=dx*dx+dy*dy or 1
        u=max(0,min(1,((t[0]-px)*dx+(t[1]-py)*dy)/L2)); cx,cy=px+u*dx,py+u*dy
        d=math.hypot(t[0]-cx,t[1]-cy); n=d or 1
        ds.append((d,(t[0]-cx)/n,(t[1]-cy)/n))
    if not ds: return (1,0),1e9,1e9   # every wall of the file replaced by hand
    ds.sort(); d1,vx,vy=ds[0]
    d2=next((d for d,ux,uy in ds if ux*vx+uy*vy<0.7),1e9)
    return (vx,vy),d1,d2
def stored(tr):   # the way a transmitter or receiver faces: its rotated local +Z axis, level part (agrees with every facing checked in game and every wired beam; approved by D, 2026-12-21)
    qx,qy,qz,qw=tr.get('Rotation') or [0,0,0,1]; return (2*(qx*qz+qw*qy),2*(qy*qz-qw*qx))
CARD={'north':(1,0),'south':(-1,0),'east':(0,1),'west':(0,-1)}   # compass word -> frame vector (up = +X)
PIE={'east':(0,0.5),'south':(0.25,0.75),'west':(0.5,1),'north':(0.75,0.25)}   # half pie curving toward that side (angles clockwise from up)
def on_wall(t,depth):
    """Centre of an icon of the given depth (px) whose flat side lies against its wall, just clear of the
    drawn wall line (2 px); the wall is the nearest one behind t, on the 10 cm line its run is drawn on.
    -> (gx, gy, side it faces)."""
    v,d1,_=facing(t); f=comp(v); n=CARD[f]; k=(2+depth)*100/PX
    w=[t[0],t[1]]; ax=0 if n[0] else 1; w[ax]=round((t[ax]-v[ax]*d1)/10)*10
    return w[0]+n[0]*k,w[1]+n[1]*k,f
def at_key(t):  # style key at=x,y: the object's own point in diagram metres to 5 cm, read by talos-level-locations.py
    mx,my=mtr(t[0],t[1]); return 'at=%g,%g;'%(round(mx*20)/20,round(my*20)/20)
def comp(v):  # game direction -> compass word in diagram frame (up = +X = 'north')
    vx,vy=v
    return ('north' if vx>0 else 'south') if abs(vx)>abs(vy) else ('east' if vy>0 else 'west')
legend=[]
for x in sorted(a,key=lambda x:x['ActorID']):
    tr=x.get('ActorTransform',{}); t=tr.get('Translation')
    if not t or not inside(t): continue
    c=x['ActorClass'].split('.')[-1]; pr=x.get('Props',{}); yw=yaw(tr.get('Rotation')); sc=tr.get('Scale3D') or [1,1,1]
    i=x['ActorID']; mx,my=mtr(t[0],t[1])
    def ctrl():   # the controller expression; "not" marks an inverted controller or expression
        acts=pr.get('Activators') or []; inv=pr.get('Invert Activations') or []
        nmz=[('not ' if k<len(inv) and inv[k] else '')+nm(byid[r[1]],'%s %d'%(re.sub(r'BP_|_C|Energy|Editor','',byid[r[1]]['ActorClass'].split('.')[-1]).lower(),r[1])) for k,r in enumerate(acts) if isinstance(r,list)]
        op=' AND ' if 'AND' in str(pr.get('Boolean Operator','AND')) else ' OR '
        e=op.join(nmz)
        if e and pr.get('Invert Expression'): e=e[4:] if len(nmz)==1 and e.startswith('not ') else ('not (%s)'%e if len(nmz)>1 else 'not '+e)
        return e
    if 'PlasmaDoor' in c:
        p,q=ends_door(t,yw,sc[1]); (m1,m2),(m3,m4)=mtr(*p),mtr(*q)
        lab=nm(x,'gate %d'%i); lines.append((p,q))
        cw=ctrl()
        fields.append([p,q,'endArrow=none;html=1;strokeWidth=2;strokeColor=#3366FF;fontSize=10;labelBackgroundColor=#FFFFFF;',lab,lab,(f'; base {t[2]/100:g} m, top {(t[2]+sc[2])/100:g} m' if t[2]>=100 else '')+(f'; open when {cw}' if cw else '; no controller in the file')])   # drawn below, over its posts
        legend.append(f"{lab} <- {cw or 'no controller in the file'}")
    elif 'PlasmaBarrier' in c:
        p,q=ends_door(t,yw,100*sc[1]); lines.append((p,q))
        lab=nm(x,'entrance' if pr.get('Puzzle Name') else 'screen %d'%i)
        fields.append([p,q,'endArrow=none;html=1;strokeWidth=3;strokeColor=#9933CC;dashed=1;fontSize=9;',lab,f"{lab} (entrance screen of {pr['Puzzle Name']})" if pr.get('Puzzle Name') else f'{lab} (screen)','; agent passes, objects do not'])   # drawn below, over its posts
        if pr.get('Puzzle Name'):   # convention: entering the puzzle walks diagram-north
            mx2,my2=(p[0]+q[0])/2,(p[1]+q[1])/2; nx,ny=-(q[1]-p[1]),q[0]-p[0]
            if nx*((GX0+GX1)/2-mx2)+ny*((GY0+GY1)/2-my2)<0: nx,ny=-nx,-ny
            if comp((nx,ny))!='north':
                checks.append(f"frame: entering through the entrance at {at(p,q)} walks diagram-{comp((nx,ny))}, not north.  Add a multiple of 90 to names.json frame_yaw (and turn the rectangle with it).")
    elif 'WindowMesh' in c:
        L=100*int(pr.get('Grate Size',6))*sc[1]; p,q=ends_centred(t,yw,L); lab=nm(x,'window %d'%i); lines.append((p,q)); openings.append((p,q))   # Grate Size m, times Scale3D Y
        (m1,m2),(m3,m4)=mtr(*p),mtr(*q)
        edge(p,q,'endArrow=none;html=1;strokeWidth=3;strokeColor=#00AACC;dashed=1;fontSize=9;labelBackgroundColor=#FFFFFF;',lab,f'{lab} (grated): ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m; passes beams, not the agent or reach')
    elif 'Emitter' in c or 'Receiver' in c:
        red='Red' in c; col='#E02020' if red else '#2050E0'; v=stored(tr); (wx0,wy0),d1,_=facing(t)
        kind='transmitter' if 'Emitter' in c else 'receiver'
        lab=nm(x,'%s %d'%(kind,i))
        if (math.hypot(*v)<0.5 or d1<=50 and v[0]*wx0+v[1]*wy0<-0.7) and str(i) not in names.get('settled',{}):
            checks.append(f'facing: {lab} at {at(t)}; the file has it facing {comp(v)}, but '+('it points up or down' if math.hypot(*v)<0.5 else f'a wall stands {d1:.0f} cm in front of it')+'.  Which way does it face?  Check: console readout (stand in front of it, read the yaw).')
        a1,a2=PIE[comp(v)]; wx,wy=on_wall(t,0)[:2] if d1<=50 and v[0]*wx0+v[1]*wy0>0.7 else (t[0],t[1])   # at its own point when no wall stands right behind it.  A half disc: its flat side (through the box centre) against the wall
        shape=f'shape=mxgraph.basic.pie;startAngle={a1};endAngle={a2};'+('fillColor=%s;strokeColor=%s;'%(col,col) if kind=='transmitter' else 'fillColor=#FFFFFF;strokeWidth=2;strokeColor=%s;'%col)
        vertex(wx,wy,14,14,shape+at_key(t)+'fontSize=9;labelPosition=right;align=left;',lab,f"{lab}: {'red' if red else 'blue'}, at ({mx:.1f},{my:.1f}) m, height {t[2]/100:.1f} m, faces {comp(v)}")
        legend.append(f"{lab}: {'red' if red else 'blue'} {kind}, faces {comp(v)}")
    elif 'EnergyConnector' in c:
        lab=nm(x,'connector %d'%i)
        vertex(t[0],t[1],12,12,'shape=hexagon;perimeter=hexagonPerimeter2;fillColor=#FF9900;strokeColor=#CC6600;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} at ({mx:.1f},{my:.1f}) m'+(' (stationary)' if 'Stationary' in c else ''))
    elif 'PressurePlate' in c:
        lab=nm(x,'plate %d'%i); vertex(t[0],t[1],14,14,'rounded=0;fillColor=#FFD700;strokeColor=#AA8800;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} at ({mx:.1f},{my:.1f}) m')
    elif 'Ladder' in c:
        lab=nm(x,'ladder %d'%i); v=facing(t)[0]   # v points from its wall to the face it is climbed from
        wx,wy,_=on_wall(t,4)
        vertex(wx,wy,8,8,at_key(t)+'shape=mxgraph.basic.rect;fillColor=#000000;fontSize=9;labelPosition=right;align=left;',lab,f"{lab} at ({mx:.1f},{my:.1f}) m, {pr.get('Num Of Segments','?')} segments, top at {t[2]/100:.1f} m; one-way crossing to the {comp((-v[0],-v[1]))}")   # top only in the tooltip (D, 2026-12-06)
    elif any(k in c for k in ('Switch','Fan','Jammer','Cube','TimeRecorder','AutoTurret','Mine','Platform','PineDestruction','TalosAxe')):
        kd={'pinedestruction':'tree','talosaxe':'axe'}.get(re.sub(r'BP_|_C|Editor','',c).lower(),re.sub(r'BP_|_C|Editor','',c).lower()); lab=nm(x,'%s %d'%(kd,i))   # the kind in the tooltip lets talos-level-locations.py tell renamed objects apart
        if kd=='fan' and math.hypot(*(lambda q:(2*(q[0]*q[2]+q[3]*q[1]),2*(q[1]*q[2]-q[3]*q[0])))(tr.get('Rotation') or [0,0,0,1]))<0.5:   # stream (rotated local +Z) points up: a floor blower
            cw=ctrl(); kd='floorblower'; cv=pr.get('Cover Type','').split('::')[-1].lower()
            if not cv:   # no Cover Type: bare floor gears, blowing only with a fan mounted (told, D, 2026-12-13)
                vertex(t[0],t[1],12,12,'shape=image;imageAspect=0;image=data:image/svg+xml,PHN2ZyB4bWxucz0naHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmcnIHZpZXdCb3g9JzAgMCAyMCAyMCc+PGNpcmNsZSBjeD0nMTAnIGN5PScxMCcgcj0nNy41JyBmaWxsPSdub25lJyBzdHJva2U9JyM1NTU1NTUnIHN0cm9rZS13aWR0aD0nMycgc3Ryb2tlLWRhc2hhcnJheT0nMi40IDEuNicvPjxjaXJjbGUgY3g9JzEwJyBjeT0nMTAnIHI9JzUuMicgZmlsbD0nbm9uZScgc3Ryb2tlPScjNTU1NTU1JyBzdHJva2Utd2lkdGg9JzEuNScvPjxjaXJjbGUgY3g9JzEwJyBjeT0nMTAnIHI9JzEuOCcgZmlsbD0nIzU1NTU1NScvPjwvc3ZnPg==;fontSize=9;labelPosition=right;align=left;',lab,f"{lab} (floorgears) at ({mx:.1f},{my:.1f}) m, floor gears: blows up {pr.get('Stream Size',[0])[0]/100:g} m only with a fan mounted; gears turn {'when '+cw if cw else 'always'}")   # the gears alone, a toothed ring (svg; D, 2026-12-14)
                legend.append(f"{lab}: floor gears, blows only with a fan mounted; turns {'when '+cw if cw else 'always'}"); continue
            vertex(t[0],t[1],12,12,'ellipse;fillColor=#FF9900;strokeColor=#CC6600;fontSize=9;labelPosition=right;align=left;',lab,f"{lab} ({kd}) at ({mx:.1f},{my:.1f}) m, blows up, stream {pr.get('Stream Size',[0])[0]/100:g} m; {'on when '+cw if cw else 'always on'}; cover {cv or 'not set in the file (default)'}")   # an orange square with a fan ring (svg)   # a plain orange circle (D, 2026-12-14)
            legend.append(f"{lab} <- {cw}" if cw else f"{lab}: always on")
        elif kd=='fan':   # a triangle, base against its wall, pointing along the stream (the rotated local +Z)
            qx,qy,qz,qw=tr.get('Rotation') or [0,0,0,1]; v=(2*(qx*qz+qw*qy),2*(qy*qz-qw*qx))
            cw=ctrl(); wx,wy,_=on_wall(t,6)
            vertex(wx,wy,12,12,f'triangle;direction={comp(v)};{at_key(t)}fillColor=#FF9900;strokeColor=#CC6600;fontSize=9;labelPosition=right;align=left;',lab,f"{lab} ({kd}) at ({mx:.1f},{my:.1f}) m, height {t[2]/100:.1f} m, blows {comp(v)}, stream {pr.get('Stream Size',[0])[0]/100:g} m; {'on when '+cw if cw else 'always on'}")
            legend.append(f"{lab} <- {cw}" if cw else f"{lab}: always on")
        elif kd=='mine': vertex(t[0],t[1],14,14,'shape=mxgraph.basic.sun;perimeter=ellipsePerimeter;fillColor=#000000;strokeColor=#000000;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} ({kd}) at ({mx:.1f},{my:.1f}) m')
        elif kd=='timerecorder': vertex(t[0],t[1],10,11,'shape=image;imageAspect=0;image=data:image/svg+xml,PHN2ZyB4bWxucz0naHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmcnIHZpZXdCb3g9JzAgMCAyMCAyMic+PHBhdGggZD0nTTIgMjFWOWE4IDggMCAwIDEgMTYgMFYyMWwtMy0yLjUtMi41IDIuNS0yLjUtMi41LTIuNSAyLjUtMi41LTIuNXonIGZpbGw9JyNGRkZGRkYnIHN0cm9rZT0nIzMzMzMzMycgc3Ryb2tlLXdpZHRoPScxLjUnIHN0cm9rZS1saW5lam9pbj0ncm91bmQnLz48Y2lyY2xlIGN4PSc3LjUnIGN5PSc5JyByPScxLjYnIGZpbGw9JyMzMzMzMzMnLz48Y2lyY2xlIGN4PScxMi41JyBjeT0nOScgcj0nMS42JyBmaWxsPScjMzMzMzMzJy8+PC9zdmc+;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} ({kd}) at ({mx:.1f},{my:.1f}) m')   # a white ghost (svg)
        elif kd=='tree': vertex(t[0],t[1],12,14,'triangle;direction=north;fillColor=#2E8B57;strokeColor=#1E5E3A;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} ({kd}) at ({mx:.1f},{my:.1f}) m; while it stands it blocks a buzzer, as a gate does, and a beam in its path, not the agent or objects; cut down with an axe')   # a green triangle (told, D, 2026-12-13)
        elif kd=='platform': vertex(t[0],t[1],20,20,'rhombus;fillColor=#FF9900;opacity=45;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} ({kd}) at ({mx:.1f},{my:.1f}) m; a pedestal: what rests on it is drawn inside it')   # a 1 m translucent diamond (D, 2026-12-13)
        elif kd=='jammer': vertex(t[0],t[1],8,13,'shape=mxgraph.basic.flash;fillColor=#FFE600;strokeColor=#AA8800;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} ({kd}) at ({mx:.1f},{my:.1f}) m')
        else:
            vertex(t[0],t[1],10,10,'rhombus;fillColor=#FF9900;fontSize=9;labelPosition=right;align=left;',lab,f'{lab} ({kd}) at ({mx:.1f},{my:.1f}) m')
            if kd!='platform' and str(i) not in names.get('settled',{}):   # a class with no entry in talos-objects.md (a platform has one)
                checks.append(f"new class: {lab} ({c}, ActorID {i}) at {at(t)}.  How does it look and work, and does it block walking, reach or beams?  Ask D, or check: photo-mode camera.")
    elif 'LoweringFence' in c:
        p,q=ends_centred(t,yw,400); lab=nm(x,'lowering fence %d'%i); lines.append((p,q)); openings.append((p,q))
        edge(p,q,'endArrow=none;html=1;strokeWidth=4;strokeColor=#FF9900;dashed=1;fontSize=9;labelBackgroundColor=#FFFFFF;',lab,f'{lab}: lowers when {ctrl()}; 4 m, centred (column to column)')
        legend.append(f'{lab} <- {ctrl()}')
    elif any(k in c for k in ('Tetromino_C','Star')):
        lab=nm(x,'%s %d'%(re.sub(r'BP_|_C|Editor|PuzzleEditor','',c).lower(),i))
        opens=[nm(y,y['ActorDisplayName']) for y in a if any(isinstance(r,list) and r[1]==i for r in (y.get('Props') or {}).get('Activators') or [])]
        vertex(t[0],t[1],8,8,'ellipse;fillColor=#CCCCCC;strokeColor=#999999;fontSize=8;fontColor=#999999;labelPosition=right;align=left;',lab,f"{lab}: the puzzle's goal; collecting it works {', '.join(opens)}" if opens else 'collectible / secret, not part of the puzzle')
        ontop.append(cells.pop())
    elif not any(k in c for k in ('ScheduledStatic','WireMarker','DestructableIvy','DetectorArea')) and str(i) not in names.get('settled',{}):
        checks.append(f"unknown object: {x['ActorDisplayName']} ({c}, ActorID {i}) at {at(t)}.  What is it, and does it block walking, reach or beams?  Check: photo-mode camera.")
# ---- gates and screens: an end that stops short of the wall or opening it spans, by under 1 m, is drawn
# out to it over the post there; posts=a,b in the style gives the post lengths (m) at each end
def closest(e,p,q):
    dx,dy=q[0]-p[0],q[1]-p[1]; L2=dx*dx+dy*dy or 1
    u=max(0,min(1,((e[0]-p[0])*dx+(e[1]-p[1])*dy)/L2)); c=(p[0]+u*dx,p[1]+u*dy)
    return math.dist(e,c),c
def cross(p,q,a,b):   # fraction along p->q where it crosses segment a-b, or None
    d=(q[0]-p[0])*(b[1]-a[1])-(q[1]-p[1])*(b[0]-a[0])
    if abs(d)<1e-9: return None
    s1=((a[0]-p[0])*(b[1]-a[1])-(a[1]-p[1])*(b[0]-a[0]))/d; s2=((a[0]-p[0])*(q[1]-p[1])-(a[1]-p[1])*(q[0]-p[0]))/d
    return s1 if 0<s1<1 and 0<=s2<=1 else None


for x in a:   # fixed beams: a transmitter wired to a receiver in the file (Actor Links), drawn beneath everything
    c=x['ActorClass'].split('.')[-1]; t=(x.get('ActorTransform') or {}).get('Translation')
    if 'Emitter' not in c or not t or not inside(t): continue
    for r in (x.get('Props') or {}).get('Actor Links') or []:
        y=byid.get(r[1]) if isinstance(r,list) else None; u=y and (y.get('ActorTransform') or {}).get('Translation')
        if not u or not inside(u) or 'Receiver' not in y['ActorClass']: continue
        red='Red' in c; tn,rn=nm(x,'transmitter %d'%x['ActorID']),nm(y,'receiver %d'%y['ActorID']); bs='endArrow=none;html=1;strokeWidth=1;strokeColor=%s;'%('#E02020' if red else '#2050E0')
        gs=sorted((k,g[3]) for g in fields if 'strokeColor=#3366FF' in g[2] for k in [cross(t[:2],u[:2],g[0],g[1])] if k is not None)   # gates it crosses, nearest first
        tip=f"fixed beam {tn} -> {rn}: {'red' if red else 'blue'}, height {t[2]/100:.1f} m; wired in the file (Actor Links)"
        if gs:   # solid up to the first gate, dashed beyond it: the beam reaches the receiver only while the gates are open
            k,gn=gs[0]; m=(t[0]+(u[0]-t[0])*k,t[1]+(u[1]-t[1])*k); gl=', '.join(g for _,g in gs)
            edge(t[:2],m,bs,'',f'{tip}; stopped at {gn} while it is closed'); cells.insert(0,cells.pop())
            edge(m,u[:2],bs+'dashed=1;','',f'{tip}; beyond {gn}: reaches {rn} only while {gl} {"is" if len(gs)==1 else "are"} open'); cells.insert(0,cells.pop())
            legend.append(f'fixed beam: {tn} -> {rn}, blocked by {gl} while closed')
        else:
            edge(t[:2],u[:2],bs,'',tip); cells.insert(0,cells.pop()); legend.append(f'fixed beam: {tn} -> {rn}')
lines+=[((u[0],u[1]),(u[2],u[3])) for u in names.get('walls',[])+names.get('windows',[])+names.get('edges',[])]   # settled walls and windows, so gates extend to them too
for p,q,st,lab,head,tail in fields:
    d=(q[0]-p[0],q[1]-p[1]); n=math.hypot(*d) or 1; ends=[]
    for e in (p,q):
        best=(0,e)
        for r,s2 in lines:
            if {r,s2}=={p,q}: continue
            dist,c=closest(e,r,s2)
            if 3<dist<100 and abs((c[0]-e[0])*d[1]-(c[1]-e[1])*d[0])/n<25 and abs((c[0]-e[0])*d[0]+(c[1]-e[1])*d[1])/n>=3 and (best[0]==0 or dist<best[0]): best=(dist,c)   # within 25 cm of its line (a double gate stands 10 cm off its wall's line), and lengthening it
        u=((best[1][0]-e[0])*d[0]+(best[1][1]-e[1])*d[1])/n   # along its own line only, so it stays straight
        ends.append((abs(u),(e[0]+d[0]/n*u,e[1]+d[1]/n*u)))
    (pa,p2),(pb,q2)=ends
    lines[lines.index((p,q))]=(p2,q2)
    (m1,m2),(m3,m4)=mtr(*p2),mtr(*q2)
    edge(p2,q2,st+f'posts={pa/100:.2f},{pb/100:.2f};',lab,f"{head}: ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m{f' over posts of {pa/100:.1f} m and {pb/100:.1f} m at its ends' if pa or pb else ''}{tail}")
# ---- posts: a window or lowering fence whose end stops short of the wall or opening it spans, by under
# 1 m, gets a wall-style post to it (talos-level-locations.py closes the same gaps)
for p,q in openings:
    d=(q[0]-p[0],q[1]-p[1]); n=math.hypot(*d) or 1
    for e in (p,q):
        best=None
        for r,s2 in lines:
            if {r,s2}=={p,q}: continue
            dist,c=closest(e,r,s2)
            if 3<dist<100 and abs((c[0]-e[0])*d[1]-(c[1]-e[1])*d[0])/n<10 and (best is None or dist<best[0]): best=(dist,c)
        if best:
            edge(e,best[1],'endArrow=none;html=1;strokeWidth=4;strokeColor=#555555;','',f'post, {best[0]/100:.1f} m')
            lines.append((e,best[1]))
# ---- objects with no actor in the file (names.json "extra": [{"name","kind","on": ActorID,"note"}]): drawn beside their host
for e in names.get('extra',[]):   # "at": [gx,gy] frame cm instead of "on" for an object standing by itself
    if 'at' in e: t=tuple(e['at']); mx,my=mtr(*t)
    else: ht=byid[e['on']]['ActorTransform']['Translation']; t=(ht[0],ht[1]); mx,my=mtr(*t)   # on its host's point, so it shows inside a pedestal's diamond
    if e['kind']=='platform':   # a pedestal with no actor: the same 1 m diamond, beneath what rests on it
        vertex(t[0],t[1],20,20,'rhombus;fillColor=#FF9900;opacity=45;fontSize=9;labelPosition=right;align=left;',e['name'],f"{e['name']} ({e['kind']}) at ({mx:.1f},{my:.1f}) m; a pedestal: what rests on it is drawn inside it; {e.get('note','')}"); cells.insert(0,cells.pop()); continue
    vertex(t[0],t[1],10,6,'rounded=1;fillColor=#A0522D;strokeColor=#5C2E0E;fontSize=9;labelPosition=right;align=left;',e['name'],f"{e['name']} ({e['kind']}) at ({mx:.1f},{my:.1f}) m{'' if 'at' in e else ', on '+nm(byid[e['on']],str(e['on']))}; {e.get('note','')}")
# ---- windows settled by inspection (names.json "windows": [gx1,gy1,gx2,gy2,name,note]): drawn as windows
for u in names.get('windows',[]):
    (m1,m2),(m3,m4)=mtr(u[0],u[1]),mtr(u[2],u[3])
    edge((u[0],u[1]),(u[2],u[3]),'endArrow=none;html=1;strokeWidth=3;strokeColor=#00AACC;dashed=1;fontSize=9;labelBackgroundColor=#FFFFFF;',u[4],f'{u[4]}: ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m; {u[5]}')
# ---- extra walls settled by inspection (names.json "walls": [gx1,gy1,gx2,gy2,label] or [..., label, note])
for u in names.get('walls',[]):
    (m1,m2),(m3,m4)=mtr(u[0],u[1]),mtr(u[2],u[3])
    edge((u[0],u[1]),(u[2],u[3]),'endArrow=none;html=1;strokeWidth=4;strokeColor=#555555;fontSize=8;fontColor=#555555;',u[4],f'{u[4]}: ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m'+(f'; {u[5]}' if len(u)>5 else ''))   # an optional note goes in the tooltip only (D, 2026-12-14)
# ---- edges between floor levels (names.json "edges": [gx1,gy1,gx2,gy2,name,note]; D, 2026-12-21)
for u in names.get('edges',[]):
    (m1,m2),(m3,m4)=mtr(u[0],u[1]),mtr(u[2],u[3])
    edge((u[0],u[1]),(u[2],u[3]),'endArrow=none;html=1;strokeWidth=3;strokeColor=#CC0066;fontSize=9;fontColor=#CC0066;labelBackgroundColor=#FFFFFF;',u[4],f'{u[4]} (edge): ({m1:.1f},{m2:.1f})-({m3:.1f},{m4:.1f}) m; {u[5]}')
    cells[-1]=cells[-1].replace('<mxGeometry relative','<mxGeometry x="0.7" relative')   # its label toward one end, clear of what stands at the middle
# ---- unknown openings (from names.json "unknown" list: [gx1,gy1,gx2,gy2,label])
for u in names.get('unknown',[]):
    edge((u[0],u[1]),(u[2],u[3]),'endArrow=none;html=1;strokeWidth=3;strokeColor=#FF0000;dashed=1;fontSize=9;fontColor=#FF0000;',u[4],u[4])
    lines.append(((u[0],u[1]),(u[2],u[3])))
    checks.append(f'unsettled span: {u[4]}, {at((u[0],u[1]),(u[2],u[3]))}.  Check as noted in names.json.')
title=names.get('title','Talos level layout')
axes()
text(M,8,f"{title}: generated from the Workshop level file. Up (north) = the direction of entry; 1 drawn square = 1 m; draw.io grid 0.1 m; origin (0,0) = game ({GX0:g}, {GY0:g}) cm{f' in the puzzle frame (level turned by {-math.degrees(FY):g} degrees)' if FY else ''}. Hover an item for coordinates. Walls (iron fences included) solid grey, windows dashed cyan, gates blue, ? = unsettled. Heights are in the tooltips.",10,'#444444',int(W*PX),40)
text(M+int(W*PX)+20,M,'Wiring and apparatus<br>'+'<br>'.join(legend),10,'#222222',260,int(14*len(legend)+30))
cells+=ontop
xml=f'''<mxfile host="Claude"><diagram id="level" name="{escape(title)}"><mxGraphModel dx="800" dy="600" grid="1" gridSize="2" guides="1" page="1" pageWidth="{int(W*PX+2*M+300)}" pageHeight="{int(H*PX+2*M)}" math="0" shadow="0"><root><mxCell id="0"/><mxCell id="1" parent="0"/>{"".join(cells)}</root></mxGraphModel></diagram></mxfile>'''
xml,label_overlaps=place_labels(xml,kept_object_labels(canonical(open(out).read())) if os.path.exists(out) else {})   # labels moved by hand in the diagram as last saved stay where they were put
open(out,'w').write(xml)
print(len(cells),'cells')
# ---- check list: gaps in wall lines (collinear runs, gates, windows, barriers with an uncovered stretch between), then write the file
for u in names.get('open',[]):  # spans settled as open by inspection (names.json "open": [gx1,gy1,gx2,gy2,label]); not drawn
    lines.append(((u[0],u[1]),(u[2],u[3])))
spans={}
for p,q in lines:
    if abs(p[0]-q[0])<5: axis,c,lo,hi=0,(p[0]+q[0])/2,min(p[1],q[1]),max(p[1],q[1])
    elif abs(p[1]-q[1])<5: axis,c,lo,hi=1,(p[1]+q[1])/2,min(p[0],q[0]),max(p[0],q[0])
    else: continue
    key=next((k for k in spans if k[0]==axis and abs(k[1]-c)<30),(axis,c))
    spans.setdefault(key,[]).append((lo,hi))
statics=[x for x in a if 'ScheduledStatic' in x['ActorClass'] and x.get('ActorTransform',{}).get('Translation') and inside(x['ActorTransform']['Translation'])]
for (axis,c),iv in sorted(spans.items()):
    iv.sort(); merged=[list(iv[0])]
    for lo,hi in iv[1:]:
        if lo<=merged[-1][1]+60: merged[-1][1]=max(merged[-1][1],hi)
        else: merged.append([lo,hi])
    for (_,g0),(g1,_) in zip(merged,merged[1:]):
        if g1-g0>800: continue
        p,q=((c,g0),(c,g1)) if axis==0 else ((g0,c),(g1,c))
        inner=[x['ActorDisplayName'] for x in statics if abs(x['ActorTransform']['Translation'][axis]-c)<80 and g0-30<=x['ActorTransform']['Translation'][1-axis]<=g1+30 and not re.search('Ivy|Trim|Canopy|Curb|Floor|Tiles',x['ActorDisplayName'])]
        checks.append(f"gap in a wall line: {at(p,q)}, {(g1-g0)/100:.1f} m; meshes in it: {', '.join(inner) or 'none'}.  Open, or does something there block walking or beams?  Check: photo-mode camera.")
path=re.sub(r'\.drawio$','',out)+'-checks.txt'
open(path,'w').write(f"{title}: unsettled items in {'frame' if FY else 'game'} rectangle x {GX0:g}..{GX1:g}, y {GY0:g}..{GY1:g} cm (diagram metres from the origin there).\n\n"+(''.join(f'{n}. {s}\n' for n,s in enumerate(checks,1)) or 'No unsettled items.\n')
                 +(f"\nLabel overlaps left in the diagram (layout only, not a level check): {'; '.join(label_overlaps)}.\n" if label_overlaps else ''))
if label_overlaps: print('label overlaps left:','; '.join(label_overlaps))
print(len(checks),'checks ->',path)
