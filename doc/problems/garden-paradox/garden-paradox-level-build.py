"""Build garden-paradox's level diagram, check list and candidate locations.
usage (in a working folder outside wouldwork): python garden-paradox-level-build.py full.json <simulation dir> <problem dir>
full.json comes from talos-level-actors.py and talos-level-traits.py on 2.level.  Why a build script: most of this
level's walls are ruined-wall meshes with no size in the file, and talos-level-drawio.py does not draw patrol paths.
It writes the names file, runs talos-level-drawio.py, adds the two patrol paths, and runs talos-level-locations.py with
the locations D approved.  It overwrites the diagram.
Points below are diagram metres (x east, y north)."""
import json,subprocess,sys,os,re,importlib.util
full,sim,out=sys.argv[1:4]
P='garden-paradox-level'; X0,X1,Y0,Y1=2850,7250,2100,5850   # frame rectangle, cm
DAY='2026-12-27'; FILE=f'(A, file, {DAY})'; SEEN=f'(A, photo-mode camera with its position readout, {DAY})'; TOLD=f'(told, D, {DAY})'
def span(x1,y1,x2,y2,*rest): return [round(y1*100+X0),round(x1*100+Y0),round(y2*100+X0),round(x2*100+Y0),*rest]
def line(note,*pts): return [span(*a,*b,'',note+' '+SEEN) for a,b in zip(pts,pts[1:])]
names={'title':'garden-paradox (B4: Garden Paradox, World B: Coastal Villa, Enter the Void)','frame_yaw':180,
 '1842':'screen1','2724':'screen2','980':'transmitter1','1540':'receiver1','1613':'receiver2',
 '1446':'gate1','1662':'gate2','1663':'gate3','1193':'gate4','1612':'gate5','1592':'gate6',
 '1545':'locked-gate1','1546':'key1','1448':'connector1','1670':'jammer1','1150':'recorder1',
 '1615':'mine1','990':'mine2','1529':'gun1','2419':'ladder1','1518':'sigil1'}
acc='accessory or marker: not part of the puzzle '
names['settled']={**{k:acc+FILE for k in ('1654','1655','2387','5537','1843')},'8220':'paint bucket: decoration '+TOLD,
 '1530':"south end of mine1's patrol path "+FILE,'1538':"north end of mine1's patrol path "+FILE,
 '1617':"east end of mine2's patrol path "+FILE,'1658':"west end of mine2's patrol path "+FILE,
 '1545':'locked gate of iron bars, opened by key1 (file: Gate Key 1546) '+TOLD,'1546':'key1: leaves the hands free, used up when it opens locked-gate1 '+TOLD,
 '1529':'gun on the wall over the arch, facing south; turns 30 degrees each way, fires within 12 m '+FILE}
slab='slab laid flat inside the stone block, not a standing wall '+SEEN
outside='wall outside the puzzle, or inside the solid stone block '+SEEN
names['ignore']={**{k:slab for k in ('1597','1598','1593')},**{k:outside for k in ('3070','1594','1601','3038')},
 **{k:'iron fence on top of the wall over transmitter1: accessory '+SEEN for k in ('1508','1509')},
 **{k:'part of the wall at y 8.2, which stops beams '+TOLD for k in ('989','982')}}
W=[span(a,b,c,d,'','iron fence of the jammer enclosure, top 2 m '+FILE) for a,b,c,d in ((14.3,2.9,16.5,2),(16.5,2,18.4,3),(14.3,7.1,16.5,8),(16.5,8,18.4,7))]
W+=line('west side of the garden, two arched recesses with statues',(0.5,8.4),(0.5,16.5))
W+=line('west side of the strip, closed throughout; niches only',(0.5,16.5),(0.5,34.4))
W+=line('wall between transmitter1 and receiver1, top 2.4 m',(0.5,8.2),(1.5,8.2)); W+=line('wall between transmitter1 and receiver1, top 2.4 m',(4.5,8.2),(6.3,8.2))
W+=[span(1.5,8.2,4.5,8.2,'','iron bars in the wall between transmitter1 and receiver1, 0.95 to 1.95 m '+SEEN)]
W+=line('thick east end of the wall between transmitter1 and receiver1; its west side is approximate',(6.3,8.2),(6.3,7.65),(7.8,7.65),(7.8,8.85),(6.3,8.85),(6.3,8.2))
W+=line('stone block, solid, walls about 3 m',(6,28.6),(6,15.3),(10.9,15.3),(10.9,16.8),(16.7,16.8),(16.7,15.5),(20.5,15.5),(20.5,14.1))
W+=line('stone block, solid: south side of the north court',(6,28.6),(23.2,28.6))
W+=line('north side of the north court, solid',(6.4,34.4),(6.4,33.6),(23.2,33.6))
W+=line('arch that holds gate5 and gate6',(23.2,28.6),(23.2,29.3),(27.6,29.3),(27.6,27.2))
W+=line('arch that holds gate5 and gate6',(23.2,33.6),(23.2,32.7),(27.6,32.7),(27.6,34.7))
W+=line('wall of the sigil garden',(27.6,27.2),(36.5,27.2),(36.5,34.7),(27.6,34.7))
W+=line('side of the way out',(28.5,38.5),(28.5,40.5)); W+=line('side of the way out',(32,38.5),(32,40.5))
W+=line('arch at the north end of the strip, 4 m high',(0.5,34.4),(2,34.4),(2,38.1),(0.9,38.1),(0.9,43.1),(6.1,43.1),(6.1,38.1),(5.2,38.1),(5.2,34.4),(6.4,34.4))
W+=line('gatehouse of locked-gate1',(14.3,2.9),(14.3,3.9)); W+=line('gatehouse of locked-gate1',(14.3,5.9),(14.3,7.1))
W+=line('solid stone block east of jammer1',(20.5,0),(20.5,2.8),(18.2,2.8),(18.2,7.4),(20.5,7.4))
W+=line('south wall under the tower',(19.3,0),(20.5,0))
W+=line('stone pier against the east wall',(20.5,8.3),(18.8,8.3),(18.8,10),(20.5,10))
names['walls']=W
names['open']=[span(2,34.4,5.2,34.4,'arch at the north end of the strip: open '+SEEN),span(23.2,29.3,23.2,32.7,'arch before gate5: open '+SEEN),
 span(2,38.1,5.2,38.1,'north mouth of the arch: open '+SEEN),span(27.6,29.3,27.6,32.7,'arch behind gate6: open '+SEEN),
 span(10.9,15.3,16.7,15.3,'recess in the front of the stone block, open to the garden '+SEEN),
 span(14.3,3.9,14.3,5.9,'locked-gate1, drawn below'),
 span(20.5,2.8,20.5,6.9,'inside the solid stone block '+SEEN)]
names['extra']=[{'name':'key1','kind':'key','at':[6926,2450],'note':'opens locked-gate1, and is used up '+TOLD}]
actors=json.load(open(full)); rows=actors if isinstance(actors,list) else actors['actors']
rows[:]=[x for x in rows if x.get('ActorID')!=1460]   # a grated window in the file; there is no window in the puzzle (told, D, 2026-12-27)
full='puzzle-actors.json'; json.dump(actors,open(full,'w'))
nf=os.path.join(out,P+'-names.json'); df=os.path.join(out,P+'.drawio')
json.dump(names,open(nf,'w'),indent=1)
subprocess.run([sys.executable,os.path.join(sim,'talos-level-drawio.py'),full,df,*map(str,(X0,X1,Y0,Y1)),nf],check=True)
def patrol(i,x1,y1,x2,y2,tip):   # thin dotted black line, beneath the icons
    q=lambda x,y:f'x="{40+x*20:.1f}" y="{40+((X1-X0)/100-y)*20:.1f}"'
    return f'<mxCell id="{i}" value="" tooltip="{tip}" style="endArrow=none;html=1;strokeWidth=1;strokeColor=#000000;dashed=1;dashPattern=1 4;" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint {q(x1,y1)} as="sourcePoint"/><mxPoint {q(x2,y2)} as="targetPoint"/></mxGeometry></mxCell>'
s=open(df,encoding='utf-8').read(); k=s.index('<mxCell id="c')
def move_icon(s,name,x):   # against its mounting wall (told, D, 2026-12-27): that wall is a mesh with no size in the file, so the drawing script cannot find it
    i=s.index(f'tooltip="{name}: red'); g=s.index('<mxGeometry x="',i)+15; e=s.index('"',g)
    return s[:g]+f'{40+x*20-7:.1f}'+s[e:]
LOCKED='locked-gate1: (14.3,3.9)-(14.3,5.9) m; iron bars, 3.2 m high; opened by key1, which is used up; closed, it stops beams, jamming and selection (told, D, 2026-12-27)'
def locked_gate():   # in the colour of a gate, so talos-level-locations.py reads it as one
    q=lambda y:f'x="{40+14.3*20:.1f}" y="{40+((X1-X0)/100-y)*20:.1f}"'
    return (f'<mxCell id="locked-gate-1" value="locked-gate1" tooltip="{LOCKED}" style="endArrow=none;html=1;strokeWidth=2;strokeColor=#3366FF;fontSize=9;labelBackgroundColor=#FFFFFF;noLabel=1;" edge="1" parent="1">'
            f'<mxGeometry relative="1" as="geometry"><mxPoint {q(3.9)} as="sourcePoint"/><mxPoint {q(5.9)} as="targetPoint"/></mxGeometry></mxCell>'
            f'<mxCell id="lbl-locked-gate-1" value="locked-gate1" tooltip="label of locked-gate1" style="text;html=1;fontSize=9;fontColor=#000000;align=center;verticalAlign=middle;labelBackgroundColor=#FFFFFF;spacing=0;resizable=0;rotatable=0;" vertex="1" parent="1" connectable="0">'
            f'<mxGeometry x="260" y="{40+((X1-X0)/100-4.9)*20-6.6:.1f}" width="60" height="13.2" as="geometry"/></mxCell>')
s=s[:k]+locked_gate()+patrol('patrol-1',3.5,9.3,3.5,33.5,'patrol path of mine1; it kills within 5 m, and gun1 shoots it within 5 m; it turns back at a closed gate')+patrol('patrol-2',22.5,31,3,31,'patrol path of mine2; it kills within 5 m, and gun1 shoots it within 5.5 m; it turns back at a closed gate')+s[k:]
s=move_icon(move_icon(s,'receiver1',0.6),'receiver2',5.9)
def fences(s):   # the drawing script draws every settled span as a wall: give the jammer enclosure's four, and the bars in the garden wall, the style of a fence
    n=iter(range(1,6))
    s,k=re.subn(r'tooltip=": (\([^"]*?\) m); iron fence of the jammer enclosure, top 2 m [^"]*" style="[^"]*"',
        lambda m:f'tooltip="fence{next(n)}: {m[1]}, base 0 m, top 2 m; iron fence: passes selection sight, not beams, jamming, the agent or reach" style="endArrow=none;html=1;strokeWidth=2;strokeColor=#8B4513;dashed=1;dashPattern=1 2;fontSize=8;fontColor=#8B4513;labelBackgroundColor=#FFFFFF;"',s)
    assert k==4
    s,k=re.subn(r'tooltip=": (\([^"]*?\) m); iron bars in the wall between transmitter1 and receiver1[^"]*" style="[^"]*"',
        lambda m:f'tooltip="fence{next(n)}: {m[1]}, base 0.95 m, top 1.95 m; iron bars in the garden wall: they pass selection sight, not beams (seen, A, {DAY}), jamming, the agent or reach" style="endArrow=none;html=1;strokeWidth=2;strokeColor=#8B4513;dashed=1;dashPattern=1 2;fontSize=8;fontColor=#8B4513;labelBackgroundColor=#FFFFFF;"',s)
    assert k==1; return s
s=fences(s)
i=s.index('tooltip="ladder1 at'); j=s.index('</mxCell>',i); c=s[i:j]   # the drawing script took a side wall for the ladder's: it stands on the north wall
g=c.index('<mxGeometry x="')+15; c=c[:g]+f'{40+30.1*20-4:.1f}'+c[c.index('"',g):]; assert 'crossing to the west' in c
s=s[:i]+c.replace('crossing to the west','crossing to the north')+s[j:]
i=s.index('tooltip="label of ladder1"'); g=s.index('<mxGeometry x="',i)+15; s=s[:g]+f'{40+30.1*20-22:.1f}'+s[s.index('"',g):]
open(df,'w',encoding='utf-8').write(s)

# Candidate locations.  talos-level-locations.py has no jammer coverage in a level that also has a connector, and does not
# know the key, the gun or the patrols, so the locations D approved are added to its own, and the jam lines to its report.
DROP=[(19.5,9),(16,7),(3,30),   # inside the solid stone pier; in the jammer enclosure, for selecting receiver1 only (left out by D); moved to (4.5,30)
 (30,33.5),(30,35.5),   # foot and landing of ladder1: used only after the goal (D, 2026-12-27)
 (10.5,1),(3.5,9.5)]    # beside screen1: (13,5) does the same work (approved by D, 2026-12-27); mine1's start: put back last in ADD, so that the other numbers stay
ADD=[((3.5,41),"starting place of key1; out of range of mine1 and mine2, and behind gun1"),
 ((13,5),"outside locked-gate1, where key1 is used"),
 ((12,8),"sees transmitter1 and receiver1; a connector there passed the beam on (seen, A, 2026-12-27)"),
 ((4.5,30),"sees receiver2, and receiver1 through gate1 and gate2; gate3"),
 ((3,14),"in front of gate1; receiver2 and gate3 through gate1 and gate2"),
 ((2,20),"south of the strip, beyond gun1's 12 m; receiver2 and gate3"),
 ((8,31),"west end of the north court; gate4 and gate5"),
 ((25,31),"between gate5 and gate6, 1 m apart; gate6 while gate5 is closed"),
 ((3.5,33),"where mine1 stops, 1.4 m in front of gun1: gun1 shoots it there and both are destroyed (rule told, D, 2026-12-28; place from the game's log)"),
 ((3,31),"west end of mine2's patrol path: where jammer1 at (2,20) stops it, clear of gate3 (D, 2026-12-28: every object has a location)"),
 ((3.5,9.5),"starting place of mine1 (D, 2026-12-28: every object has a location)"),
 ((2,26.5),"proposed by A, 2026-12-28: across the strip from receiver2: where the ghost stood in trial 3, 4.6 m from the west end of mine2's path"),
 ((3.5,12),"proposed by A, 2026-12-28: on mine1's path, straight in front of receiver1: a connector there turns mine1 back and feeds receiver1 and receiver2"),
 ((5,14),"proposed by A, 2026-12-28: in front of gate1, 1.5 m beside mine1's path: a connector there feeds receiver1 and receiver2 and leaves mine1 free"),
 ((9,14.5),"proposed by A, 2026-12-28: at the stone block's wall east of gate1, 5.5 m from mine1's path: where the agent waits to pass gate1")]
REMOVED=[(4.5,30),(2,26.5),(3.5,12)]   # location9, location17, location18: not needed in the solution (D, 2026-12-28); dropped after numbering, so that the other numbers stay
HIDDEN=[((2,20),'receiver1'),((3.5,41),'receiver1'),((3.5,33),'receiver1'),((3,31),'receiver1'),((2,26.5),'receiver1')]   # behind gate1's west post, which is thicker than in the file (seen from (2,20), calculated from (3.5,41), A, 2026-12-27, and from (3.5,33), (3,31) and (2,26.5), 2026-12-28)
sys.path.insert(0,sim)
spec=importlib.util.spec_from_file_location('locations',os.path.join(sim,'talos-level-locations.py'))
loc=importlib.util.module_from_spec(spec); spec.loader.exec_module(loc)
hover,report,draw=loc.hover,loc.write_report,loc.write_drawio
def approved(lv,pts,area,excl,locs,*rest):
    hover(lv,pts,area,excl,locs,*rest)
    drop=[loc.snap(p,pts) for p in DROP]; assert all(any(L['key']==k for L in locs) for k in drop)
    locs[:]=[L for L in locs if L['key'] not in drop]
    for p,why in ADD:
        k=loc.snap(p,pts); assert (k[0]/2,k[1]/2)==p and not any(L['key']==k for L in locs)
        locs.append({'key':k,'area':area[k],'why':[why if why.startswith('proposed') else 'approved by D: '+why]})
def jamming(lv):   # as in the script's jammer mode; locked-gate1 is not a target, since key1 opens it
    walk=lv['segs']+loc.bridges(lv['segs']); opaque=[g for g in walk if g[0] in loc.OPAQUE]; clear=[g for g in walk if g[0] not in loc.OPAQUE]
    targets=[t for t in loc.jam_targets(lv,clear) if t['name']!='locked-gate1']; hz=loc.hazards(walk)
    return (lambda k:loc.jams((k[0]/2,k[1]/2),targets,opaque,hz),targets)
def hide(vis):
    for p,name in HIDDEN: vis[(round(p[0]*2),round(p[1]*2))].pop(name,None)
def report_with_jams(path,names,lv,*rest):
    hide(rest[5]); rest[6][:]=[L for L in rest[6] if (L['key'][0]/2,L['key'][1]/2) not in REMOVED]
    report(path,names,lv,*rest[:-2],jamming(lv),rest[-1])
    f=re.sub(r'\.drawio$','',path)+'-locations.txt'; t=open(f).read(); a=t.index('Jammer mode'); b=t.index('\n',a)
    open(f,'w').write(t[:a]+'Connector mode, with the jam lines added and D\'s approved locations.  A mine is read at its starting place only, not along its patrol.'+t[b:])
loc.hover,loc.write_report=approved,report_with_jams
def draw_with_jams(path,lv,locs,vis,jam): hide(vis); draw(path,lv,locs,vis,jamming(lv))
loc.write_drawio=draw_with_jams
sys.argv=['talos-level-locations.py',df.replace('\\','/'),nf]; loc.main()
