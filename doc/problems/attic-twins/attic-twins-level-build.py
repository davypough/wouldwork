"""Build attic-twins's level diagram and check list.
usage (in a working folder outside wouldwork): python attic-twins-level-build.py full.json <simulation dir> <problem dir>
full.json comes from talos-level-actors.py and talos-level-traits.py on 2.level.  Why a build script: the puzzle stands
22.5 m above the ground on the roof of other rooms, its walls are many overlapping pieces, its windows are wall meshes
that talos-level-drawio.py does not know, and four gates are placed on their side in the file.  The script gives
talos-level-drawio.py clean walls at the file's coordinates, with heights counted from the attic floor.
No candidate locations are drawn (D, 2026-12-30).  It overwrites the names file, the check list and the diagram.
Points below are diagram metres (x east, y north)."""
import json,math,os,re,subprocess,sys
full,sim,out=sys.argv[1:4]
P='attic-twins-level'; X0,X1,Y0,Y1=-600,3000,-7000,-4600; FLOOR=2254.4   # frame rectangle and attic floor, cm
DAY='2026-12-30'; FILE=f'(A, file, {DAY})'; SEEN=f'(A, photo-mode camera with its position readout, {DAY})'; TOLD=f'(told, D, {DAY})'
def frame(x,y): return [round(y*100+X0),round(x*100+Y0)]
def span(x1,y1,x2,y2,*rest): return [*frame(x1,y1),*frame(x2,y2),*rest]
names={'title':'attic-twins (B5: The Attic Twins, World B: Coastal Villa, Enter the Void)','frame_yaw':0,
 '975':'screen1','955':'screen2','1114':'screen3','222':'transmitter1','255':'transmitter2',
 '540':'receiver1','327':'receiver2','544':'receiver3','542':'receiver4','541':'receiver5','543':'receiver6',
 '389':'gate1','188':'gate2','391':'gate3','545':'gate4','546':'gate5','221':'gate6',
 '3086':'gate7','3087':'gate8','3089':'gate9','3088':'gate10','1202':'switch1',
 '172':'connector1','392':'connector2','318':'connector3','1129':'connector4',
 '3090':'pressure-plate1','1205':'pressure-plate2','1139':'lowering-fence1','959':'lowering-fence2',
 '8203':'pressure-plate1 has been pressed once','8204':'both plates have been pressed together once',
 '256':'ladder1','949':'ladder2','161':'sigil1','1140':'star1'}
names['settled']={'1202':'wall switch at the south-east corner: works gate7 to gate10 '+FILE}
bars='barred: passes beams and sight, not the agent, reach or objects '+TOLD
W=[]
for x,first in ((17,1),(7,4)):
    W+=[span(x,a,x,a+5,f'window{first+i}',bars) for i,a in enumerate((2.5,10.5,18.5))]
W+=[span(14,25,16.8,25,'window7',bars),span(7,25,10,25,'window8',bars),span(14,25,14,28,'window9',bars),span(10,25,10,28,'window10',bars),
 span(14,28,16,28,'window11',bars),span(8,28,10,28,'window12',bars),span(14,28.5,14,31.5,'window13',bars),span(10,28.5,10,31.5,'window14',bars)]
names['windows']=W
names['walls']=[span(*c,'',note+' '+FILE) for note,*c in (('back of the south-east corner niche: switch1 stands in the niche, reached from the north-west (told, D, 2026-12-30)',21.1,1,23,2.9),('south-west corner niche',1,3.8,3.7,1),
 ('north-east corner niche',20.2,33,23,30.3),('north-west corner niche',1,30.3,3.7,33))]
names['open']=[span(10.3,25,13.7,25,'north mouth of the hall: open '+SEEN),span(10.2,3,13.8,3,'the hall, between the two cages: open '+SEEN),
 span(10,33,14,33,'mouth of the alcove of star1, under a lintel; lowering-fence2 closes it '+SEEN),
 span(2.5,13.8,2.5,20.2,'open floor between two receiver blocks '+SEEN),span(21.5,13.8,21.5,20.2,'open floor between two receiver blocks '+SEEN)]
names['extra']=[{'name':'agent2','kind':'agent','at':frame(6.2,5.5),'note':'the second body, called Attic Clone in the file; control passes between agent1 and agent2 whenever they see each other '+TOLD}]
WALLS=[   # x1,y1,x2,y2,height: the lines of the file's wall pieces, simplified; each receiver is on a stone block 1.6 m wide (seen, 2026-12-30)
 (1,1,11.1,1,3),(12.9,1,23,1,3),(1,1,1,33,3),(23,1,23,33,3),(1,33,10,33,3),(14,33,23,33,3),
 *((x,a,x,b,3) for x in (7,17) for a,b in ((1,2.5),(7.5,10.5),(15.5,18.5),(23.5,25))),(17,4.7,17,5.3,3),
 *((20.6,y,23,y,3) for y in (9,17,25)),*((1,y,3.3,y,3) for y in (9,17,25)),
 (16,28,16,28.4,3),(8,28,8,28.4,3),(16.2,32.1,16.2,33,3),(7.8,32.1,7.8,33,3),
 (14,31.5,14,32,3),(10,31.5,10,32,3),(13.9,28,14.5,28,3),(9.5,28,10.1,28,3),
 *((21.5,y-.8,21.5,y+.8,3) for y in (13,21)),*((2.5,y-.8,2.5,y+.8,3) for y in (13,21)),(17.7,31.5,19.3,31.5,3),(4.7,31.5,6.3,31.5,3),
 *((a,y+d,b,y+d,3) for a,b in ((21.5,23),(1,2.5)) for y in (13,21) for d in (-.8,.8)),*((x+d,31.5,x+d,33,3) for x in (18.5,5.5) for d in (-.8,.8)),
 (13.7,25,14.3,25,3),(9.7,25,10.3,25,3)]   # the last two: posts at the hall's north mouth; ladder2 is on the east one
FENCES=[(9,1,9,3,2),(14.9,1,14.9,3,2),(10,32,10,35,3),(14,32,14,35,3),(10,35,14,35,3)]   # the cages of the transmitters, and the alcove of star1
def piece(kind,n,x1,y1,x2,y2,h):   # one straight wall or fence, as an actor the drawing script reads
    (a,b),(c,d)=frame(x1,y1),frame(x2,y2); L=math.dist((a,b),(c,d))/100; r=math.atan2(c-a,d-b)/-2
    return {'ActorClass':'attic.ScheduledStatic_C','ActorDisplayName':f'{kind} 1x1','ActorID':900000+n,'Props':{},
            'ActorTransform':{'Translation':[(a+c)/2,(b+d)/2,0],'Rotation':[0,0,math.sin(r),math.cos(r)],'Scale3D':[1,L,h]}}
KEEP='Emitter|Receiver|PlasmaDoor|PlasmaBarrier|Connector_C|PressurePlate|LoweringFence|Ladder|Switch|Tetromino_C|EditorStar'
rows=[]
for x in json.load(open(full)):
    t=(x.get('ActorTransform') or {}).get('Translation')
    if not t or not re.search(KEEP,x['ActorClass']) or str(x['ActorID']) not in names: continue
    t[2]-=FLOOR; rows.append(x)
lying={3086:(-300,-5628,180,120),3087:(-470,-5622,90,180),3088:(-470,-5985,90,180),3089:(-300,-5979,0,120)}   # gates placed on their side: the same span, upright
for x in rows:
    if x['ActorID'] in lying:
        a,b,yaw,L=lying[x['ActorID']]; r=math.radians(yaw/2)
        x['ActorTransform']={'Translation':[a,b,0],'Rotation':[0,0,math.sin(r),math.cos(r)],'Scale3D':[1,L,190]}
rows+=[piece('Wall',n,*w) for n,w in enumerate(WALLS)]+[piece('Fence',100+n,*w) for n,w in enumerate(FENCES)]
json.dump(rows,open('puzzle-actors.json','w'))
nf=os.path.join(out,P+'-names.json'); df=os.path.join(out,P+'.drawio')
json.dump(names,open(nf,'w'),indent=1)
subprocess.run([sys.executable,os.path.join(sim,'talos-level-drawio.py'),'puzzle-actors.json',df,*map(str,(X0,X1,Y0,Y1)),nf],check=True)
s=open(df,encoding='utf-8').read()
def change(old,new,count=1):
    global s; assert s.count(old)==count,(old,s.count(old)); s=s.replace(old,new)
for i,note in (('sigil1','first goal, behind lowering-fence1'),('star1','second goal, behind lowering-fence2')):
    k=s.index(f'value="{i}"'); a=s.rfind('<mxCell',0,k); b=s.index('>',k); cell=s[a:b]
    s=s[:a]+re.sub(r'tooltip="[^"]*"',f'tooltip="{i}: {note} {TOLD}"',cell,count=1)+s[b:]
for i,to in (('ladder1','east, from the hall into the east corridor'),('ladder2','south-west, from the bay into the north end of the hall')):
    s,k=re.subn(rf'(tooltip="{i} at [^"]*one-way crossing to the )\w+',lambda m:m[1]+to,s); assert k==1
open(df,'w',encoding='utf-8').write(s)
import xml.dom.minidom; xml.dom.minidom.parse(df)   # stops here if a note has broken the file, for example with a double quote
