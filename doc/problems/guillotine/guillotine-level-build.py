"""Build guillotine's level diagram, check list and candidate locations.
usage (in a working folder): python3 guillotine-level-build.py full.json <simulation dir> <problem dir>
full.json comes from talos-level-actors.py and talos-level-traits.py on 1.level.  Why a build script: the two shared
scripts do not cover this level's sizeless castle walls, floors joined by stairs, a horizontal screen, a gate that
hangs, or a room above another.  It writes the names file, runs talos-level-drawio.py, adds what that script does not
draw (floors, stairs, fences, the tower's upper floor), and runs talos-level-locations.py with sight worked out from
the walls' real heights.  Neither shared script is changed.
Below, points are (right, up) in metres of the frame: right = -game y, up = -game x.  Diagram = (right-20, up-21)."""
import json,re,sys,os,math,subprocess,html
full,sim,out=sys.argv[1:4]; sys.path.insert(0,sim)
R0,U0,R1,U1=20,21,88,69
A=json.load(open(full)); OUT=os.path.join(out,'guillotine-level.drawio'); NAMES=os.path.join(out,'guillotine-level-names.json')
TODAY='2026-12-24'; SEEN=f'(A, photo-mode camera with its position readout, {TODAY})'; FILE=f'(A, file, {TODAY})'
UP=30   # the tower's upper floor is drawn 30 m east of its true place
T5,SLAB=6.85,6.6   # terrace5: its surface, and the middle of its slab, 0.49 m thick (A, console setting, 2026-12-24)
LF1=2.2   # base of lowering-fence1 while up: it hangs, and the agent passes under it (told, D, 2026-12-25; base from the file)
NAME={397:'screen1',746:'screen2',2012:'screen3',345:'gate1',342:'gate2',790:'gate3',1503:'gate4',1500:'gate5',536:'transmitter1',346:'receiver1',
 344:'switch1',505:'lowering-fence1',1491:'lowering-fence2',1475:'pressure-plate1',1474:'pressure-plate2',1472:'pressure-plate3',745:'floor-blower1',
 747:'jammer1',183:'recorder1',793:'tray1',108:'gun1',1448:'gun2',1720:'gun3',605:'sigil1',774:'window2',773:'window3',785:'window4',764:'window5'}
# walls: right1,up1,right2,up2,base,top,note
W=[(30.1,23,30.1,25.7,0,9,'side of the entrance passage'),(32.9,23,32.9,25.7,0,9,'side of the entrance passage'),
 (22,25.7,30.1,25.7,0,12,'south castle towers'),(32.9,25.7,37.4,25.7,0,12,'south castle towers'),(37.4,24.5,37.4,25.7,0,12,'south castle towers'),
 (37.4,24.5,43.5,24.5,0,9,'south castle wall'),(43.5,23,43.5,24.5,0,12,'south castle wall'),(43.5,23,54.3,23,0,9,'south castle wall'),(54.3,23,58.5,27.2,0,12,'south-east castle wall'),
 (58.5,27.2,58.5,30.4,0,12,'foot of the south-east tower'),
 (22,25.7,22,32.4,0,8,'west castle wall'),(22,32.4,24.2,32.4,0,12,'recorder building'),(24.2,32.4,24.2,40,0,12,'recorder building; its arch is barred'),(22,40,24.2,40,0,12,'recorder building'),
 (22,40,22,56.8,0,8,'west castle wall'),(22,56.8,31,65.8,0,8,'north-west castle wall'),(31,65.8,55.6,65.8,0,12,'north castle wall'),(55.6,65.8,60.8,60.6,0,12,'north-east castle wall, holding gun2'),
 (60.8,37.5,60.8,60.6,0,12,'east castle wall'),(60.8,37.5,65.7,37.5,0,12,'side of the gatehouse passage'),(65.7,37.5,65.7,38.5,0,12,'gatehouse'),(65.7,38.5,84,38.5,0,9.2,'low side wall of terrace6, a fence on it'),
 (84,32.6,84,38.5,0,12,'second gatehouse, barred'),(79.45,32.6,84,32.6,0,9.2,'low side wall of terrace6, a fence on it'),(65.7,32.6,77.05,32.6,0,9.2,'low side wall of terrace6, a fence on it'),
 (65.7,32.6,65.7,33.5,0,12,'gatehouse'),(60.8,33.5,65.7,33.5,0,12,'side of the gatehouse passage'),(60.8,32.2,60.8,33.5,0,12,'gatehouse'),(56.7,32.2,60.8,32.2,0,12,'foot of the south-east tower, holding gun3'),
 (22,48,29.58,48,0,5.5,'north wall of the courtyard'),(33.58,48,39.5,48,0,5.5,'north wall of the courtyard'),(43.5,24.5,43.5,44,0,6,'east wall of the courtyard'),
 (39.5,44,39.5,48,0,6.5,'jammer tower, ground floor'),(39.5,44,43.5,44,0,6.5,'jammer tower, ground floor'),(39.5,48,40.4,48,0,6.5,'jammer tower, beside its north doorway'),(42.6,48,43.5,48,0,6.5,'jammer tower, beside its north doorway'),
 (43.5,44,43.5,44.9,0,6.5,'jammer tower, beside its east doorway'),(43.5,47.1,43.5,48,0,6.5,'jammer tower, beside its east doorway'),
 (30.5,37.05,30.5,41,0,4.1,'body of the guillotine'),(32.5,37.05,32.5,41,0,4.1,'body of the guillotine'),(30.5,41,32.5,41,0,4.1,'body of the guillotine'),
 (30.5,37.05,30.96,37.05,0,4.1,'body of the guillotine, beside window1'),(31.96,37.05,32.5,37.05,0,4.1,'body of the guillotine, beside window1'),(30.5,37.5,32.5,37.5,0,4.1,'back of the niche that holds switch1'),
 (45.9,57.4,45.9,60.6,0,8.5,'cross wall of gate4'),(45.9,64.5,45.9,65.8,0,8.5,'cross wall of gate4'),(51.9,49.5,55.83,49.5,0,8.5,'cross wall of gate5'),(59.73,49.5,60.8,49.5,0,8.5,'cross wall of gate5'),
 (45.9,57.4,51.4,57.4,0,4.7,'retaining wall of terrace3'),(51.4,57.4,53,55.8,0,4.7,'retaining wall of terrace3'),(53,35.9,53,55.8,0,4.7,'retaining wall of terrace3'),(53,35.9,58.5,30.4,0,4.7,'retaining wall of terrace3')]
# iron fences on those walls
F=[(45.9,57.4,51.4,57.4,4.7,6.7),(51.4,57.4,53,55.8,4.7,6.7),(53,35.9,53,55.8,4.7,6.7),(53,35.9,58.5,30.4,4.7,8)]
# the tower's upper floor, at its true place: base, top, and openings in its four walls
TW=[('S',39.5,44,43.5,44),('W',39.5,44,39.5,48),('N',39.5,48,43.5,48),('E',43.5,44,43.5,48)]
WIN={'S':('window3',40.9,42.1,7.1,8.9),'N':('window4',39.9,43.1,6.9,8.8),'E':('window5',44.4,47.6,6.9,8.8),'W':('fence',45.4,46.6,7.3,8.9)}
HOLES=[(39.5,44,41.5,46),(41.5,46,43.5,48)]
FLOORS=[('terrace1',39.5,24.5,43.5,29.5,0.9,'floor of the tray room'),('terrace2',30.55,35.3,32.4,37.05,1.1,'step before switch1'),
 ('terrace3',34.2,57.4,60.8,65.8,3.5,'the raised walkway'),('terrace3',31,60.4,34.2,65.8,3.5,'the raised walkway'),('terrace3',28.4,63,31,65.8,3.5,'the raised walkway'),('terrace3',53,42.1,60.8,57.4,3.5,'the raised walkway'),
 ('terrace3',53,36.2,57.2,42.1,3.5,'the raised walkway'),('terrace3',55,34.2,57.2,36.2,3.5,'the raised walkway'),
 ('terrace4',57.2,32.2,60.8,38.7,5.7,'upper landing'),('terrace4',60.8,33.5,65.7,37.5,5.7,'upper landing, through the gatehouse'),
 ('terrace5',39.5,44,43.5,48,T5,'upper floor of the jammer tower'),('terrace6',68.4,32.6,84,38.5,8,'the bridge with sigil1')]
STAIRS=[('stairs1',39.2,29.5,43.4,31.1,'north','the ground',0,'terrace1',0.9),('stairs2',30.55,33.5,32.4,35.3,'south','the ground',0,'terrace2',1.1),
 ('stairs3',57.2,38.7,60.8,42.1,'north','terrace3',3.5,'terrace4',5.7),('stairs4',65.7,32.6,68.4,38.5,'west','terrace4',5.7,'terrace6',8.0)]
# the outline of terrace3, whose boxes only approximate it
T3=[(28.2,63),(34.2,57.4),(51.4,57.4),(53,55.8),(53,35.9),(56.7,32.2),(57.2,32.2),(57.2,38.7),(60.8,38.7),(60.8,60.6),(55.6,65.8),(31,65.8)]
EDGES=[(28.2,63,34.2,57.4,'edge1','ground (0) to terrace3 (3.5 m): a ledge at 3.4 m, then a parapet at 4.2 m; the agent drops down it, not up'),
 (34.2,57.4,45.9,57.4,'edge2','ground (0) to terrace3 (3.5 m), battlements: a parapet at 4.1 m between merlons of about 5.5 m; the agent drops down it, not up'),
 (57.2,32.2,57.2,38.7,'edge3','terrace3 (3.5 m) to terrace4 (5.7 m), no parapet; the agent drops down it, not up')]
cm=lambda r,u:(round(u*100),round(r*100)); X=lambda r:round(r-R0,2); Y=lambda u:round(u-U0,2)
box=lambda r1,u1,r2,u2:f'({X(r1):g},{Y(u1):g})-({X(r2):g},{Y(u2):g}) m'


def names():
    ign={}; settled={}
    for a in A:
        t=(a.get('ActorTransform') or {}).get('Translation'); 
        if not t or not(U0-.2<-t[0]/100<U1+.2 and R0-.2<-t[1]/100<R1+.2): continue
        c=a['ActorClass'].split('.')[-1]; i=a['ActorID']
        if 'ScheduledStatic' in c and re.match(r'(Wall|Fence)[ _](0 )?\d+x\d+',a['ActorDisplayName']): ign[str(i)]='wall or fence piece of the level file, replaced by the simplified walls and fences '+FILE
        elif any(k in c for k in('Checkpoint','LightSource','QRCode','InvisibleWall','Torch','TetrominoSign')): settled[str(i)]='accessory or marker: not part of the puzzle '+FILE
        elif 'AutoTurret' in c:
            p=a['Props']; settled[str(i)]=f"gun: turns {p['Min Yaw']:g} to {p['Max Yaw']:g} degrees, fires within {p['Fire Range']/100:g} m, kills within {p['Max Kill Range']/100:g} m by its settings {FILE}"
        elif 'Switch' in c: settled[str(i)]='switch in a niche of the guillotine, reached through window1 '+SEEN
    d={'title':'guillotine (A5: Guillotine, World A: Island Stronghold, Enter the Void)','frame_yaw':180,**{str(k):v for k,v in NAME.items()},'unknown':[],
       'walls':[[*cm(r1,u1),*cm(r2,u2),'',f'{n}; {"base %g m, "%b if b else ""}top about {t:g} m {SEEN}'] for r1,u1,r2,u2,b,t,n in W],
       'edges':[[*cm(r1,u1),*cm(r2,u2),n,t] for r1,u1,r2,u2,n,t in EDGES],
       'windows':[[*cm(30.96,37.05),*cm(31.96,37.05),'window1','open: the agent reaches switch1 through it while gate1, just in front, is open; it does not walk through; 1.7 to 2.7 m up '+SEEN]],
       'open':[[*cm(40.4,48),*cm(42.6,48),'north doorway of the jammer tower: open '+SEEN],[*cm(43.5,44.9),*cm(43.5,47.1),'east doorway of the jammer tower: open '+SEEN],
         [*cm(30.1,25.7),*cm(32.9,25.7),'mouth of the entrance passage: open '+SEEN],[*cm(22,32.4),*cm(22,40),'the recorder building stands forward of this line '+SEEN],
         [*cm(60.8,33.5),*cm(60.8,37.5),'west mouth of the gatehouse passage: open up to lowering-fence2 '+SEEN],[*cm(65.7,33.5),*cm(65.7,37.5),'east mouth of the gatehouse passage: open '+SEEN]],
       'settled':settled,'ignore':ign,
       'floors':[dict(name=n,box=[r1-R0,u1-U0,r2-R0,u2-U0],level=l,note=t) for n,r1,u1,r2,u2,l,t in FLOORS],
       'stairs':[dict(name=s[0],box=[round(s[1]-R0,2),round(s[2]-U0,2),round(s[3]-R0,2),round(s[4]-U0,2)],foot=s[5],bottom=s[7],top=s[9]) for s in STAIRS]}
    json.dump(d,open(NAMES,'w'),indent=1)


def level_copy():
    """A working copy of the level: the hanging gate stood upright on its span, the horizontal screen left out (drawn as two
    holes), and what stands on the tower's upper floor moved to where that floor is drawn."""
    B=json.loads(json.dumps(A)); keep=[]
    for a in B:
        i,T=a['ActorID'],a.get('ActorTransform') or {}
        if i==342: T.clear(); T.update(Translation=[-4059,-3079,439.5],Scale3D=[1,150,220])
        if i in (746,773,785,764): continue   # drawn below
        if i==747: T['Translation'][1]-=UP*100
        keep.append(a)
    json.dump(keep,open('level-copy.json','w'))


def cell(i,kind,val,tip,style,geo):
    return f'<mxCell id="{i}" value="{html.escape(val)}" tooltip="{html.escape(tip)}" style="{style}" {kind}="1" parent="1">{geo}</mxCell>'
P=lambda r,u:(40+(r-R0)*20,40+(U1-u)*20)
def line(i,r1,u1,r2,u2,val,tip,style):
    (a,b),(c,d)=P(r1,u1),P(r2,u2)
    return cell(i,'edge',val,tip,style,f'<mxGeometry relative="1" as="geometry"><mxPoint x="{a:.1f}" y="{b:.1f}" as="sourcePoint"/><mxPoint x="{c:.1f}" y="{d:.1f}" as="targetPoint"/></mxGeometry>')
def area(i,r1,u1,r2,u2,val,tip,style):
    a,b=P(r1,u2); return cell(i,'vertex',val,tip,style,f'<mxGeometry x="{a:.1f}" y="{b:.1f}" width="{(r2-r1)*20:.1f}" height="{(u2-u1)*20:.1f}" as="geometry"/>')


def finish():
    """Add to the diagram what the shared script does not draw."""
    s=open(OUT).read(); under=[]; over=[]; seen=set()
    st='rounded=0;html=1;fillColor=%s;strokeColor=%s;verticalAlign=top;align=left;spacingLeft=3;fontSize=8;fontColor=#887755;'
    col={0.9:'#F7F1E3',1.1:'#F7F1E3',3.5:'#F3EBD8',5.7:'#E6D6B4',T5:'#E0CCA4',8:'#D9C294'}
    for k,(n,r1,u1,r2,u2,l,t) in enumerate(FLOORS):
        d=UP if n=='terrace5' else 0
        tip=f'{n}: {box(r1+d,u1,r2+d,u2)}'+(f', truly {box(r1,u1,r2,u2)}, directly above the ground floor of the jammer tower' if d else '')+f'; floor {l:g} m up; {t}'
        under.append(area(f'fl{k}',r1+d,u1,r2+d,u2,'' if n in seen else n,tip,st%(('none','none') if n=='terrace3' else (col[l],col[l] if n=='terrace4' else '#BBAA88')))); seen.add(n)
    for n,r1,u1,r2,u2,foot,a,za,b,zb in STAIRS:
        tip=f'{n}: {box(r1,u1,r2,u2)}; from {a} at its {foot} end up to {b}, {zb:g} m' if za==0 else f'{n}: {box(r1,u1,r2,u2)}; stairs from {a} ({za:g} m) at the {foot} end to {b} ({zb:g} m)'
        under.append(area('st-'+n,r1,u1,r2,u2,n,tip,st%('#EEEEEE','#BBAA88')))
    for k,(r1,u1,r2,u2) in enumerate(HOLES):
        w='floor-blower1 stands beneath it' if k==0 else 'a drop to the ground floor'
        over.append(area(f'hole{k+1}',r1+UP,u1,r2+UP,u2,'screen2',f'screen2 (horizontal): hole {box(r1+UP,u1,r2+UP,u2)} in terrace5, truly {box(r1,u1,r2,u2)}, filled by screen2 lying flat at 6.5 m; {w}; the agent passes empty-handed, objects do not','rounded=0;html=1;fillColor=#E8D5F5;strokeColor=#9933CC;dashed=1;fontSize=8;fontColor=#660099;'))
    ws='endArrow=none;html=1;strokeWidth=4;strokeColor=#555555;fontSize=8;fontColor=#555555;'; fs='endArrow=none;html=1;strokeWidth=2;strokeColor=#8B4513;dashed=1;dashPattern=1 2;fontSize=8;fontColor=#8B4513;labelBackgroundColor=#FFFFFF;'; gs='endArrow=none;html=1;strokeWidth=3;strokeColor=#00AACC;dashed=1;fontSize=9;labelBackgroundColor=#FFFFFF;'
    for k,(r1,u1,r2,u2,b,t) in enumerate(F,1):
        over.append(line(f'fence{k}',r1,u1,r2,u2,'',f'fence{k}: {box(r1,u1,r2,u2)}, base {b:g} m, top {t:g} m, on the retaining wall of terrace3; iron fence: passes selection sight, not beams, jamming, the agent or reach',fs))
    for side,r1,u1,r2,u2 in TW:
        n,a,b,z0,z1=WIN[side]; h=side in 'SN'
        q=[(r1,u1,a,u1),(a,u1,b,u1),(b,u1,r2,u1)] if h else [(r1,u1,r1,a),(r1,a,r1,b),(r1,b,r1,u2)]
        for j,g in enumerate(q):
            g2=(g[0]+UP,g[1],g[2]+UP,g[3])
            if j!=1: over.append(line(f'tw{side}{j}',*g2,'',f'{box(*g2)}, truly {box(*g)}; wall of the jammer tower, upper floor, top about 11.5 m {SEEN}',ws))
            elif n=='fence': over.append(line('fence5',*g2,'',f'fence5: {box(*g2)}, truly {box(*g)}, base {z0:g} m, top {z1:g} m; iron fence in the arched opening of the jammer tower: passes selection sight, not beams, jamming, the agent or reach',fs))
            else: over.append(line(n,*g2,n,f'{n} (grated): {box(*g2)}, truly {box(*g)}, {z0:g} to {z1:g} m up; passes beams, not the agent or reach',gs))
    (r1,u1,r2,u2)=(39.5,24.5,39.5,29.5)
    s=s.replace('<mxCell id="1" parent="0"/>','<mxCell id="1" parent="0"/>'+''.join(under),1)
    g=re.search(r'<mxCell id="metre-grid".*?</mxCell>',s)[0]; s=s.replace(g,'',1).replace('<mxCell id="1" parent="0"/>','<mxCell id="1" parent="0"/>'+g,1)
    s=s.replace('</root>',''.join(over)+'</root>',1)
    def tip(name,f):
        nonlocal s
        c=re.search(rf'<mxCell id="[^"]*" value="{name}" tooltip="([^"]*)"',s); s=s.replace(c[0],c[0].replace(c[1],html.escape(f(html.unescape(c[1])))),1)
    z=lambda b,t:(lambda x:re.sub(r'; base [\d.]+ m, top [\d.]+ m','',x)+f'; base {b:g} m, top {t:g} m')
    tip('lowering-fence1',lambda x:x+f'; while up it hangs overhead, base {LF1:g} m: the agent and the ghost pass under it; lowered, it closes the lower half of the archway and leaves the upper half open')
    tip('gate3',lambda x:z(0.9,3.5)(x)+'; opens only while jammed; jammer1 jams it at the start (JammableActor in the file; seen open)')
    for n in('gate4','gate5'): tip(n,lambda x:z(3.5,7.5)(x)+'; opens only while jammed')
    tip('gate1',lambda x:z(1.7,2.7)(x)+'; a small field in front of window1: it covers switch1; no way through for walking')
    tip('gate2',lambda x:z(4.4,6.6)(x)+"; the guillotine's blade: a hanging field across the beam from transmitter1; nobody walks here")
    tip('jammer1',lambda x:f'jammer1 (jammer) at ({X(41.85+UP):.1f},{Y(44.65):.1f}) m, truly ({X(41.85):.1f},{Y(44.65):.1f}) m, on terrace5; at the start it jams gate3 through window3')
    tip('sigil1',lambda x:"sigil1: the puzzle's goal, on terrace6, height 9 m")
    tip('tray1',lambda x:f'tray1 (tray) at ({X(41.5):.1f},{Y(26):.1f}) m, lying on the floor of terrace1')
    c=re.search(r'<mxCell id="[^"]*" value="tray1".*?</mxCell>',s)[0]
    c2=re.sub(r'rhombus;fillColor=#FF9900;opacity=45;','rounded=1;fillColor=#A0522D;strokeColor=#5C2E0E;',c); m=re.search(r'x="([\d.]+)" y="([\d.]+)" width="20" height="20"',c2)
    c2=c2.replace(m[0],f'x="{float(m[1])+3:g}" y="{float(m[2])+5:g}" width="14" height="10"'); s=s.replace(c,'',1).replace('</root>',c2+'</root>',1)
    face={'gun1':'north','gun2':'south-west','gun3':'north-west'}; rng={'gun1':(4.5,6,4),'gun2':(9.2,7.5,6),'gun3':(9.5,10,6)}
    inside={'gun1':(41.5,24.85),'gun2':(57.9,62.6),'gun3':(59.1,32.7)}   # a gun hangs over the enclosure, so it is drawn just inside its wall (D, 2026-12-24)
    for n,(r,u) in inside.items():
        c=re.search(rf'<mxCell id="[^"]*" value="{n}".*?</mxCell>',s)[0]; g=re.search(r'x="[-\d.]+" y="[-\d.]+" width="(\d+)" height="(\d+)"',c); a,b=P(r,u); w,h=int(g[1]),int(g[2])
        s=s.replace(c,c.replace(g[0],f'x="{a-w/2:.1f}" y="{b-h/2:.1f}" width="{w}" height="{h}"'),1)
    for n,f in face.items(): tip(n,lambda x:x.replace('(autoturret)','(gun)')+f', height {rng[n][0]:g} m, faces {f}; drawn just inside its wall, its mount at the point given; fires within {rng[n][1]:g} m, kills within {rng[n][2]:g} m (settings in the file); no controller; a jammer disarms it')
    s=s.replace('Wiring and apparatus',"Wiring and apparatus&lt;br&gt;gate3, gate4, gate5: opened only by a jammer&lt;br&gt;gun1, gun2, gun3: always armed, disarmed by a jammer&lt;br&gt;screen2: lies flat in the two holes of terrace5&lt;br&gt;lowering-fence1: hangs until lowered; the way under it is open&lt;br&gt;terrace5 (6.85 m) is drawn 30 m east of its true place,&lt;br&gt;above the ground floor of the jammer tower&lt;br&gt;",1)
    open(OUT,'w').write(s)


def locations():
    """Run talos-level-locations.py with sight worked out from real heights."""
    import importlib.util
    sp=importlib.util.spec_from_file_location('L',os.path.join(sim,'talos-level-locations.py')); L=importlib.util.module_from_spec(sp); sp.loader.exec_module(L)
    solid=[((X(r1),Y(u1)),(X(r2),Y(u2)),b,t) for r1,u1,r2,u2,b,t,_ in W]; iron=[((X(r1),Y(u1)),(X(r2),Y(u2)),b,t) for r1,u1,r2,u2,b,t in F]; wins=[]
    for side,r1,u1,r2,u2 in TW:
        n,a,b,z0,z1=WIN[side]; p,q=((a,u1),(b,u1)) if side in 'SN' else ((r1,a),(r1,b)); p,q=(X(p[0]),Y(p[1])),(X(q[0]),Y(q[1])); e,f=(X(r1),Y(u1)),(X(r2),Y(u2))
        solid+=[(e,p,6.5,11.5),(q,f,6.5,11.5),(p,q,6.5,z0),(p,q,z1,11.5)]
        if n=='fence': iron.append((p,q,z0,z1))
        else: wins.append((n,p,q))
    w2=((X(39.5),Y(24.5)),(X(39.5),Y(29.5))); solid+=[(*w2,0,1.3),(*w2,2.6,3.4)]; wins.append(('window2',*w2))
    low=[((X(29.58),Y(48)),(X(33.58),Y(48)),LF1,8.3),((X(63),Y(33.5)),(X(63),Y(37.5)),0,12)]   # the raised lowering fences, with the wall over each
    span={'gate4':((X(45.9),Y(60.6)),(X(45.9),Y(64.5))),'gate5':((X(55.83),Y(49.5)),(X(59.73),Y(49.5)))}   # up to their cross walls: the locations script reads a gate to 5 cm, which leaves a crack beside it
    dz=[(X(a),Y(b),X(c),Y(d)) for a,b,c,d in HOLES]; off=X(39.5+UP)-0.1
    def sight(self,p,q,opaque,clear,hz,faces,up):
        a,b=self.true(p),self.true(q); za,zb=self.z(p,up),self.z(q,up); d=math.dist(a,b)
        if d<1e-6: return ([],[])
        if faces and (a[0]-b[0])*L.DIRS[faces][0]+(a[1]-b[1])*L.DIRS[faces][1]<=0: return None
        at=lambda e0,e1:za+(zb-za)*L.where(a,b,e0,e1)
        for e0,e1,z0,z1 in solid+low:
            if L.cross(a,b,e0,e1) and z0<at(e0,e1)<z1: return None
        jam=any(s[0]=='fence' for s in opaque); via=[]
        for e0,e1,z0,z1 in iron:
            if L.cross(a,b,e0,e1) and z0<=at(e0,e1)<=z1:
                if jam: return None
                via.append(('fence','a fence'))
        for f in self.floors:
            c=L.clip(a,b,f['true'])
            if not c or (c[1]-c[0])*d<=0.05: continue
            if f['level']==T5:   # a slab with two holes
                if (za-SLAB)*(zb-SLAB)<0:
                    t=(SLAB-za)/(zb-za); x=(a[0]+(b[0]-a[0])*t,a[1]+(b[1]-a[1])*t)
                    if L.inbox(x,f['true']) and not any(L.inbox(x,h) for h in dz): return None
                continue
            z0=min(za+(zb-za)*c[0],za+(zb-za)*c[1])
            if z0<f['level']-0.02: return None
        for s in clear:
            if s[0] in('window','screen') and min(s[2][0],s[3][0])>=off and Y(43.9)<=s[2][1]<=Y(48.1) and s[2][0]<X(43.7+UP): continue
            if s[0]=='window' and s[1]=='window2': continue
            e=span.get(s[1],(s[2],s[3]))
            if not L.cross(a,b,*(self.edges[s[1]]['line'] if s[0]=='edge' else e)): continue
            z=at(*e)
            if s[0]=='edge':
                top=self.edges[s[1]]['top']
                if z<top: return None
                if z<top+0.5: via.append((s[0],s[1]))
            elif s[0]=='gate':
                if s[1] not in self.gates or self.gates[s[1]][0]<=z<=self.gates[s[1]][1]: via.append((s[0],s[1]))
            elif s[1]=='window1':
                if 1.7<=z<=2.7: via.append((s[0],s[1]))
            elif s[1]=='screen1' and z<=3 or s[1]=='screen3' and z<=11.3: via.append((s[0],s[1]))
        via+=[('window',n) for n,e0,e1 in wins if L.cross(a,b,e0,e1) and (n!='window2' or 1.3<=at(e0,e1)<=2.6) and (n=='window2' or at(e0,e1)>6.5)]
        ends=[e for e0,e1,z0,z1 in solid if L.cross(a,b,e0,e1) is False for e in(e0,e1) if L.near(e,a,b)[0]<0.3 and z0<za+(zb-za)*min(1,math.dist(a,e)/d)<z1 and math.dist(e,a)>0.6 and math.dist(e,b)>0.6]
        return (via,sorted(set(ends)))
    L.Heights.sight=sight
    lev=L.Heights.level
    def level(self,p):
        for n,r1,u1,r2,u2,foot,_,za,_,zb in STAIRS:
            x1,y1,x2,y2=X(r1),Y(u1),X(r2),Y(u2)
            if L.inbox(p,(x1,y1,x2,y2)) and not any(L.inbox(p,f['box']) for f in self.floors):
                u={'west':(p[0]-x1)/(x2-x1),'south':(p[1]-y1)/(y2-y1),'north':(y2-p[1])/(y2-y1)}[foot]; return za+(zb-za)*u
        v=lev(self,p); c=False; x,y=p[0]+R0,p[1]+U0
        if v: return v
        for (a,b),(d,e) in zip(T3,T3[1:]+T3[:1]):
            if (b>y)!=(e>y) and x<a+(y-b)/(e-b)*(d-a): c=not c
        return 3.5 if c else 0.0
    L.Heights.level=level; ons=L.Heights.on_stairs
    L.Heights.on_stairs=lambda self,p:any(L.inbox(p,(X(s[1]),Y(s[2]),X(s[3]),Y(s[4]))) for s in STAIRS)
    grid=L.grid
    def grid2(*a):   # no standing over a hole
        g=grid(*a); return {k:v for k,v in g.items() if not any(L.inbox((k[0]/2-UP,k[1]/2),h) for h in dz)}
    L.grid=grid2; outside=L.outside
    def outside2(lv,pts,ar):   # nor inside the guillotine's body, behind the corner walls, or in the recess under gun3
        o=outside(lv,pts,ar)
        for k in pts:
            r,u=k[0]/2+R0,k[1]/2+U0
            if 30.5<r<32.5 and 37.1<u<41 or u-r>34.9 and r<31 and u>57 or r+u>89.2 and r<60.8 and 28.5<u<32.2 and r>56.8 or r+u>121.6 and r<60.8 and u<65.8: o.add(ar[k])
        return o
    L.outside=outside2; jt=L.jam_targets
    def targets(lv,clear):   # the guns as well, aimed at just in front of their mounts; gate1 and gate2 are the switch's, not worth a jammer's place
        t=[g for g in jt(lv,clear) if g['name'] not in('gate1','gate2')]
        for n,r,u,z in(('gun1',41.5,24.9,4.2),('gun2',58.0,62.8,8.9),('gun3',59.1,32.6,9.2)): t.append({'name':n,'pts':[(X(r),Y(u),z)],'clear':clear})
        return t
    L.jam_targets=targets; an=L.anchors
    def anchors2(lv,pts,ar,op,o):   # one place on the step serves both window1 and switch1
        lv['reach']=[]; res=an(lv,pts,ar,op,o)
        for l in res:
            if 'anchor: switch1' in l['why']: l['key']=(23,30); l['area']=ar[(23,30)]; l['why'].append('reaches it through window1')
        return res
    L.anchors=anchors2; cf=L.cover_floors
    def floors2(pts,ar,o,locs):   # a floor drawn in several pieces needs one location, not one a piece
        keep=L.HT.floors; big={}
        for f in keep:
            n=f['name']; has=any(L.inbox((l['key'][0]/2,l['key'][1]/2),g['box']) for g in keep if g['name']==n for l in locs); s=(f['box'][2]-f['box'][0])*(f['box'][3]-f['box'][1])
            if not has and (n not in big or s>big[n][0]): big[n]=(s,f)
        L.HT.floors=[f for _,f in big.values()]; cf_floor=list(L.HT.floors)
        for f in cf_floor: f.setdefault('pedestal',False)
        lv_all=L.HT.floors
        cf(pts,ar,o,locs); L.HT.floors=keep
    L.cover_floors=floors2
    sys.argv=['',OUT,NAMES]; L.main()


def outline():
    """Draw terrace3's true outline beneath everything but the metre squares (last, so the locations script does not move it)."""
    s=open(OUT).read(); r1,r2=min(p[0] for p in T3),max(p[0] for p in T3); u1,u2=min(p[1] for p in T3),max(p[1] for p in T3)
    pc='['+','.join(f'[{(r-r1)/(r2-r1):.4f},{(u2-u)/(u2-u1):.4f}]' for r,u in T3)+']'
    c=area('t3shape',r1,u1,r2,u2,'','terrace3, the raised walkway: 3.5 m above the ground',f'verticalLabelPosition=bottom;verticalAlign=top;html=1;shape=mxgraph.basic.polygon;polyCoords={pc};polyline=0;fillColor=#F3EBD8;strokeColor=none;locked=1;')
    g=re.search(r'<mxCell id="metre-grid".*?</mxCell>',s)[0]; s=s.replace(g,g+c,1)
    for h in re.findall(r'<mxCell id="hole\d".*?</mxCell>',s): s=s.replace(h,'',1).replace('<mxCell id="loc1"',h+'<mxCell id="loc1"',1)   # screen2's holes beneath the location squares
    s=s.replace(' grid="1"',' grid="0"',1)   # draw.io's own grid off, as D saved it (2026-12-24)
    open(OUT,'w').write(s)


names(); level_copy()
print(subprocess.run([sys.executable,os.path.join(sim,'talos-level-drawio.py'),'level-copy.json',OUT,str(U0*100),str(U1*100),str(R0*100),str(R1*100),NAMES],capture_output=True,text=True))
finish(); locations(); outline()
