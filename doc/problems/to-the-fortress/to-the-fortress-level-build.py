"""Build to-the-fortress's level diagram and check list.
usage (in a working folder outside wouldwork): python to-the-fortress-level-build.py full.json <simulation dir> <problem dir>
full.json comes from talos-level-actors.py and talos-level-traits.py on 0.level of Workshop episode 3542495881.  Why a build
script: heights are counted from the courtyard floor (game Z 8184.3), the file's wall pieces overlap and are mixed with trim,
and talos-level-drawio.py does not draw raised floors, stairs, a patrol path, bars lying flat or a blower that blows at an angle.
No candidate locations are drawn: D does not need them for this puzzle.  It overwrites the names file, the check list and the diagram; labels moved by hand stay.
In-game checks done 2027-01-01 (photo mode and position readout): what they settled is marked SEEN.
Points below are diagram metres (x east, y north), heights metres above the courtyard floor."""
import json,math,os,re,subprocess,sys,xml.dom.minidom
full,sim,out=sys.argv[1:4]
P='to-the-fortress-level'; X0,X1,Y0,Y1=-187,2313,6699,9699; YAW=-45; FLOOR=8184.3   # frame rectangle and courtyard floor, cm
DAY='2027-01-01'; FILE=f'(A, file, {DAY})'; SEEN=f'(A, file, and seen in the game, {DAY})'
def frame(x,y): return [round(y*100+X0),round(x*100+Y0)]
def span(x1,y1,x2,y2,*rest): return [*frame(x1,y1),*frame(x2,y2),*rest]
names={'title':'to-the-fortress (C0: To the Fortress, World C: Mountain Fortress, Enter the Void)','frame_yaw':YAW,
 '3497':'screen1','735':'screen2','2853':'transmitter1','2862':'receiver1','2860':'receiver2','3222':'gate1','2861':'gate2',
 '3218':'connector1','3219':'connector2','3220':'pressure-plate1','2854':'wall-gears1','2858':'angled-gears1',
 '2855':'buzzer1','3221':'lowering-fence1','3491':'sigil1','3605':'window3','3610':'window4'}
names['settled']={'2855':'buzzer: patrols between its two path markers '+FILE+'; seen held at the east one by the stream '+SEEN}
EDGE='ground (0) to terrace3 (2.3 m), its top a low parapet at 2.5 m; the agent drops down it, not up (an edge: told, D, 2027-01-01; heights: A, file and seen)'
names['edges']=[span(13,6,13,20,'edge1',EDGE),span(13,20,19,20,'edge2',EDGE),span(19,20,19,24,'edge3',EDGE)]
names['open']=[span(17,6,21,6,'arch from the entrance hall into the courtyard: open '+SEEN),
 span(21,10,25,10,'east end of the fence at y 10: open '+SEEN),span(13,16,17,16,'west end of the fence at y 16: open '+SEEN),
 span(9,6,9,10,'from terrace3 down stairs1 into the anteroom: open '+SEEN),span(13,1,13,6,'from the entrance hall up stairs2: open '+SEEN),
 span(19,20,25,20,'from the north strip into the north yard: open '+SEEN),span(9,10,13,10,'terrace3 goes on: open '+SEEN)]
WALLS=[   # x1,y1,x2,y2,top: the lines of the file's wall pieces, simplified
 (5,1,9,1,5),(9,1,13,1,6),(13,1,17,1,5),(21,1,29,1,5),(29,1,29,6,5),
 (1,6,2,6,6),(4,6,9,6,6),(9,6,17,6,6),(21,6,29,6,6),(1,6,1,18,6),(5,10,9,10,6),(1,18,9,18,6),
 (9,10,9,12,6),(9,16,9,24,6),
 (25,6,25,20,6),(9,24,25,24,6),(25,20,25,24,6)]   # the last: the side of a tower standing there
FENCES=[(13,10,21,10,2.55),(17,16,25,16,2.55),(0,1,5,1,2.9),(0,6,1,6,2.9),   # x1,y1,x2,y2,height[,base]; the last two here: the sides of the bridge
 (9,12,9,16,1.3,3.0),(2,6,4,6,1.2,1.5)]   # barred openings in a wall: fence pieces (file) that stop beams (told, D, 2027-01-01), so fences, not windows
def piece(kind,n,x1,y1,x2,y2,h,base=0):   # one straight wall or fence, in game cm, as an actor the drawing script reads
    (a,b),(c,d)=frame(x1,y1),frame(x2,y2); L=math.dist((a,b),(c,d))/100
    f=math.radians(YAW); r=(math.atan2(-(c-a),d-b)+f)/2; u,v=(a+c)/2,(b+d)/2
    return {'ActorClass':'fortress.ScheduledStatic_C','ActorDisplayName':f'{kind} 1x1','ActorID':900000+n,'Props':{},
            'ActorTransform':{'Translation':[u*math.cos(f)-v*math.sin(f),u*math.sin(f)+v*math.cos(f),base*100],
                              'Rotation':[0,0,math.sin(r),math.cos(r)],'Scale3D':[1,L,h]}}
rows=[]
for x in json.load(open(full)):
    t=(x.get('ActorTransform') or {}).get('Translation')
    if t and str(x['ActorID']) in names: t[2]-=FLOOR; rows.append(x)
assert len(rows)==17
rows+=[piece('Wall',n,*w) for n,w in enumerate(WALLS)]+[piece('Fence',100+n,*w) for n,w in enumerate(FENCES)]
json.dump(rows,open('puzzle-actors.json','w'))
nf=os.path.join(out,P+'-names.json'); df=os.path.join(out,P+'.drawio'); cf=os.path.join(out,P+'-checks.txt')
json.dump(names,open(nf,'w'),indent=1)
subprocess.run([sys.executable,'-B',os.path.join(sim,'talos-level-drawio.py'),'puzzle-actors.json',df,*map(str,(X0,X1,Y0,Y1)),nf],check=True)
s=open(df,encoding='utf-8').read()
H=(X1-X0)/100
def area(i,x1,y1,x2,y2,label,tip,fill,stroke,extra=''):
    return (f'<mxCell id="{i}" value="{label}" tooltip="{tip}" style="rounded=0;html=1;fillColor={fill};strokeColor={stroke};{extra}verticalAlign=top;align=left;spacingLeft=3;fontSize=8;fontColor=#887755;" vertex="1" parent="1">'
            f'<mxGeometry x="{40+x1*20:.1f}" y="{40+(H-y2)*20:.1f}" width="{(x2-x1)*20:.1f}" height="{(y2-y1)*20:.1f}" as="geometry"/></mxCell>')
box=lambda a,b,c,d:f'({a:g},{b:g})-({c:g},{d:g}) m'
ABOUT='from the file, measured in game'
FLOORS=[('terrace1',1,6,9,18,0.7,'floor of the anteroom and the sigil room'),('terrace2',0,1,12.2,6,1.1,'the way out and the bridge, which goes on to the west'),
 ('terrace3',9,6,13,24,2.3,'the raised walkway'),('terrace3',13,20,19,24,2.3,'the raised walkway, north arm')]
STAIRS=[('stairs1',6.3,6.2,9,9.8,'west','terrace1',0.7,'terrace3',2.3),('stairs2',12.2,1.2,13.6,5.8,'east','the ground',0,'terrace2',1.1)]
under=[]; seen=set()
for k,(n,a,b,c,d,z,note) in enumerate(FLOORS):
    under.append(area(f'fl{k}',a,b,c,d,'' if n in seen else n,f'{n}: {box(a,b,c,d)}; floor {z:g} m up, {note} ({ABOUT})','#F3EBD8','none' if n=='terrace3' else '#BBAA88')); seen.add(n)
for k,(n,a,b,c,d,foot,lo,zl,hi,zh) in enumerate(STAIRS):
    under.append(area(f'st{k}',a,b,c,d,n,f'{n}: {box(a,b,c,d)}; from {lo} at its {foot} end up to {hi}, {zh:g} m ({ABOUT})','#EEEEEE','#BBAA88'))
under.append(area('flat1',13,6,15.6,10,'flat-fence1',f'flat-fence1: {box(13,6,15.6,10)}; iron bars lying flat 2.2 m above the ground, over transmitter1; they stop beams (told, D) ({ABOUT})','none','#8B4513','dashed=1;dashPattern=1 2;'))
q=lambda x,y:f'x="{40+x*20:.1f}" y="{40+(H-y)*20:.1f}"'
under.append(f'<mxCell id="patrol-1" value="" tooltip="patrol path of buzzer1, (14.5,13)-(23.5,13) m; the stream of wall-gears1 runs along the same line" style="endArrow=none;html=1;strokeWidth=1;strokeColor=#000000;dashed=1;dashPattern=1 4;" edge="1" parent="1"><mxGeometry relative="1" as="geometry"><mxPoint {q(14.5,13)} as="sourcePoint"/><mxPoint {q(23.5,13)} as="targetPoint"/></mxGeometry></mxCell>')
k=s.index('<mxCell id="c'); s=s[:k]+''.join(under)+s[k:]
def tip(name,text):   # replace the tooltip of the object of this name, not of its label
    global s
    s,n=re.subn(rf'tooltip="{name}[ :][^"]*"',lambda m:f'tooltip="{text}"',s); assert n==1,(name,n)
tip('angled-gears1','angled-gears1 at (22.6,19.5) m: bare gears, blows only with a fan mounted; turns when receiver1; stream 4 m, tilted 45 degrees up, 15 degrees north of west, lands an agent on terrace3 just past edge3 (told, D)')
tip('wall-gears1','wall-gears1 at (13.3,13.0) m, height 1.5 m, with fan1 mounted on it, which can be taken off (seen: the game offers Detach Fan); turns always; blows east, stream 12 m, 2 m wide')
tip('sigil1',"sigil1: the puzzle's goal, in the sigil room; collecting it lowers lowering-fence1")
for n,y in (('window3',12.2),('window4',13.8)):
    tip(n,f'{n} (grated): (23,{y})-(25,{y}) m; passes beams (told, D), not the agent or reach; side of the small house over the east end of the patrol path of buzzer1; the house is open to the west only (seen)')
s,n=re.subn(r'angled-gears1: floor gears, blows only with a fan mounted; turns when receiver1','angled-gears1 &lt;- receiver1; needs a fan',s); assert n==1,n
s,n=re.subn(r'wall-gears1: always on','wall-gears1: always turns; holds fan1',s); assert n==1,n
s=s.replace('origin (0,0) =','heights count from the courtyard floor (game Z 8184.3 cm); origin (0,0) =')
open(df,'w',encoding='utf-8').write(s); xml.dom.minidom.parse(df)   # stops here if a note has broken the file
SETTLED='. fence and wall: '   # every fence here ends where the wall on its line begins (seen), so beside it, not on top
lines=open(cf).read().rstrip().split('\n'); kept=[l for l in lines if SETTLED not in l and l.strip()]
open(cf,'w').write('\n\n'.join(kept+['No unsettled items.']*(len(kept)==1))+'\n')
