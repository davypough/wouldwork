"""Candidate standing locations for a -topo spec, proposed from a Talos level diagram.
usage: python3 talos-level-locations.py level.drawio [names.json]
Reads the diagram written by talos-level-drawio.py (cells told apart by style; positions in
diagram metres to 5 cm: the level diagram's frame, up = the direction of entry; a wall-mounted icon's
point is its style key at=x,y, since the icon is drawn against its wall).  Writes <level>-locations.txt beside it
and adds the location markers to the level diagram itself (replacing any from an earlier run;
run it again after talos-level-drawio.py rewrites the diagram).
The entrance is the screen whose tooltip says "entrance screen" (or, in an older diagram, the one
labelled entrance).  Positions in the report and the location tooltips are given to 0.1 m.
Walkable areas: flood fill of a half-metre grid with every gate closed.  Walls, fences,
windows, gates, raised lowering fences, screens, edges and unsettled spans block walking;
a gap under 1 m between barrier ends is closed as a post (gate posts, columns); the report lists
those of 0.1 m or more (smaller ones are seams at the diagram's 5 cm resolution).  A gate or screen
drawn over its end posts (style posts=a,b, the post lengths in m) is read as its field with a wall
post at each end.
Sightlines: blocked by walls, fences, lowering fences, unsettled spans and posts; windows and
screens pass; a sightline through a gate is tagged (visible while the gate is open).  Selection
sight alone passes a fence (told, D, 2026-12-11): what a location sees, the fixture coverage
below and the locations it sees are read with fences passing, tagged "through fence<n>"; beams
(the gated-transmitter and fed-receiver rules) and jamming stop at fences.  A
fixture is seen only from its facing side.  An edge (the face between two floor levels; D, 2026-12-21)
separates areas and is listed among their joins.
Floor heights (D, 2026-12-21) are used when the diagram has a raised floor, and only then.  They are read from
the tooltips: a floor box ("floor X m up"), a pedestal footprint ("top X m; solid"), stairs ("from the ground at
its west end up to terrace1, X m"), an edge ("a parapet at X m"; else its upper level), a gate ("base X m, top
Y m"; else full height), a fixture ("height X m").  A floor or edge drawn off its true place gives it ("truly
(x1,y1)-(x2,y2) m", "True place: y N"), and sight and drops use the true place.  Then: walking joins
neighbouring grid points only when their levels differ by at most 0.5 m; an agent's sight starts 1.5 m above its
floor and a connector's or jammer's 1 m above (the tech/ heights); a line is blocked by a solid floor it passes
through (an upper floor over another is taken as a slab 1 m thick) and by an edge it passes below the top of,
except through a gate's opening; it meets a gate only between the gate's base and top; a line that clears an edge
by under 0.5 m is tagged "over edge<n>".  Walls count as full height, and stairs block no sight.  A lowering fence
whose tooltip says "overhead" is left out.  A fixture keeps its own point.  A hover location's height includes
that of the pedestal its blower stands on.  The report adds the floor levels, the drop at each edge with where it
lands, each fixed beam's height over every floor and the locations where a standing body cuts it, and gives a
location's level in its spec line.  Each raised floor but a pedestal's top gets at least one location (D,
2026-12-21).
Edge pairs (D, 2026-12-22): after the anchors and the fixed-beam rule, and before the coverage rules, each edge gets
two locations facing each other across it, one on each floor, for each pair of areas it joins.  They are measured
at their true places, at most REACH (2.5 m, tech/'s *horizontal-reach-limit*) apart, each 0.35 to 2 m from the edge,
and the line between them crosses no other edge and no wall.  A point on a plate or a blower, on a pedestal or a
staircase, or where a standing body cuts a fixed beam serves no pair.  Order of preference: fewest new locations,
points that can serve another edge's pair too, points under a fixed beam overhead (a stack there may reach it), at
least 0.5 m from barriers and whole metres, about 1 m from the edge, nearest the edge's middle.  The report lists
each pair with its distance, rise and jump clause, and a reach line where the spec's coordinates are too far
apart (an edge drawn off its true place).  A sightline passing within 0.3 m of a barrier
end is flagged.  Fixture coordinates for the spec: wall line (whole metre, as walls stand on
the 100 cm grid) plus 1/10 on the facing side.
Locations: anchors first (the entrance's inside, a screen's side where a wall-blower stream stops
an object (the agent passes a screen empty-handed, so no other screen side is an anchor; D,
2026-12-13), plate, ladder foot and landing, connector starting places), leaving out any area south of the entrance (outside the puzzle), then grid points added area by area, most newly seen fixtures first, until every
fixture seen directly from the area is seen from one of its locations.  Then gated
transmitters: each transmitter the area sees through exactly one gate must be seen through
that gate from one of its locations (counted per route, so a sightline through a window
does not stand in for one through the gate): a beam through an open gate can cut beams on
the far side (corner-topo: location4 -> transmitter1 through gate1).  Other sightlines
through gates are listed but add no location.  Then fed receivers: a receiver is fed at a location
that sees a transmitter of its colour, or sees another location that does (not through a
gate); each receiver an area sees must be seen fed from one of its locations when some point
there could see it fed, preferring a feeding location that lights the most receivers of that
colour; repeated until nothing changes.  Ties: fewer flags, whole metres, at least 1 m from barriers, nearer
the area's middle.  An area with neither gets its most interior point.
Jammer mode (the level has jammers and no connectors, so its only beams are fixed): the targets are
gates and mines, jammed along a sightline that windows and screens pass (told, leap-of-faith); a
gate is jammed if the sightline reaches any point of its span (sampled every 0.5 m), and a jam
line through another gate is tagged as through a gate.  Coverage: whole-metre points added area by
area until every gate and mine the area can jam directly is jammed from one of its locations; the
fixture and fed-receiver rules are not used.  Anchors also include jammer starting places and time
recorders.  Each fixed beam gets a location on it in every area it crosses (a body there blocks
it), placed before the jamming coverage: on the beam, the point jamming the most targets with the
fewest flagged lines.  The same fixed-beam rule runs in a level with neither jammers nor connectors (D,
2026-12-22), and with floor heights only where a standing body reaches the beam.  Mine starting places are anchors (a mine can be blown elsewhere).  In every mode
the starting places of boxes, fans, axes and trays, trees (cut down there), floor blowers and floor gears, and for a wall blower
the point in front of it and the end of its stream (cut short 0.5 m before the first wall) are anchors
(D, 2026-12-13), and so are a switch (1 m out from its wall, on its facing side) and each side of a window
the agent reaches through (1 m out from its middle, unless another anchor lies within 1 m; a grated window says "not the agent or reach").
A location holds the objects within 1 m of its point, a ladder and a switch included (not a wall blower).
Areas reaching the frame's edge are outside, and areas under 0.5 m across (between
twin gates) get no location.  In every mode the puzzle's sigil (the collectible that works a device) and platforms
(pedestals) are anchors too.
Hover locations (D, 2026-12-14): each floor blower and floor gears also gets a location in the air
above its point, at its stream's height from the level file (floor gears blow only with a fan
mounted).  They are numbered after every ground location, get no sightlines (the floor-level sight
rules do not apply in the air; check in game if a plan needs one), take a has-elevation spec line,
and are drawn as an ordinary location region set 2.5 m beside their point (north first, else
south, east, west: the first clear of barriers, objects and other locations), with a dashed grey
callout line to the point, labelled with the height.  The names file's `hover` (object -> [blower,
note]) names objects that start in the air above a blower (escort-mission: box1 held by an always-on
stream, sigil2 floating above its blower): each is drawn in its hover location's square, with its
own point kept as style key at=x,y, and its starting-place anchor moves to the hover location.  Its
`hover-height` (blower -> [height of the agent's feet above the ground, note]) replaces the file's height by a
measured one (D, 2026-12-22)."""
import re,sys,math,json,html
from talos_labels import place_labels,canonical,kept_object_labels
from fractions import Fraction
PX=20; M=40
KIND={'#555555':'wall','#8B4513':'fence','#00AACC':'window','#3366FF':'gate','#9933CC':'screen','#FF9900':'lowering','#FF0000':'unknown','#CC0066':'edge'}
OPAQUE=('wall','fence','lowering','unknown','post')
EYE,HAND=1.5,1.0   # heights above the floor: an agent's sight, and a connector's or jammer's (tech/ heights of agent and connector)
HALF=0.6   # half the side of a location's square, m (0.7 until D, 2026-12-24: smaller, so as to hide less of what is near)
REACH=2.5   # greatest distance between the two locations of an edge pair (*horizontal-reach-limit*)
HT=None   # the Heights of a diagram with raised floors, else None
DIRS={'north':(0,1),'south':(0,-1),'east':(1,0),'west':(-1,0)}


def main():
    path=sys.argv[1]; names=json.load(open(sys.argv[2])) if len(sys.argv)>2 else {}
    global HT
    lv=read_level(path); HT=Heights(lv) if lv['floors'] else None
    posts=bridges(lv['segs'])
    walk=lv['segs']+posts
    opaque=[s for s in walk if s[0] in OPAQUE]
    clear=[s for s in walk if s[0] not in OPAQUE]
    sel_opaque=[s for s in opaque if s[0]!='fence']   # selection sees through a fence; beams and jamming do not
    sel_clear=clear+[s for s in opaque if s[0]=='fence']
    hz=hazards(walk)
    pts=grid(lv['W'],lv['H'],walk)
    if HT:   # no location on a staircase, and a pedestal's sides count as barriers for clearance
        sides=[side for f in HT.floors if f['pedestal'] for x1,y1,x2,y2 in [f['box']] for side in (((x1,y1),(x2,y1)),((x2,y1),(x2,y2)),((x2,y2),(x1,y2)),((x1,y2),(x1,y1)))]
        for k in pts:
            if HT.on_stairs((k[0]/2,k[1]/2)): pts[k]=min(pts[k],0.3)
            pts[k]=min([pts[k]]+[near((k[0]/2,k[1]/2),*side)[0] for side in sides])
    area,groups=flood(pts,walk)
    out=outside(lv,pts,area)
    excl=out|{a for a,g in enumerate(groups) if max(pts[k] for k in g)<0.25}   # and areas too narrow to stand in (under 0.5 m across), e.g. between twin gates
    fix=fixtures_for_spec(lv['fixtures'])
    vis={k:{f['name']:r for f in fix for r in [sight((k[0]/2,k[1]/2),f['spec'],sel_opaque,sel_clear,hz,f['faces'])] if r} for k in pts}
    bvis={k:{f['name']:r for f in fix for r in [sight((k[0]/2,k[1]/2),f['spec'],opaque,clear,hz,f['faces'],HAND)] if r} for k in pts}
    locs=anchors(lv,pts,area,opaque,excl)
    jam=None; pairs=[]
    if any(o['kind']=='jammer' for o in lv['objs']) and not any(o['kind']=='connector' for o in lv['objs']):
        targets=jam_targets(lv,clear); cache={}
        jv=lambda k: cache[k] if k in cache else cache.setdefault(k,jams((k[0]/2,k[1]/2),targets,opaque,hz))
        jam=(jv,targets)
        block_beams(fix,pts,area,groups,locs,opaque,clear,hz,excl,jv)
        pairs=edge_pairs(lv,pts,area,excl,locs,opaque)
        for a,g in enumerate(groups):
            if len(g)>=8 and a not in excl: cover_jam(a,g,pts,jv,locs)
    else:
        if not any(o['kind'] in ('jammer','connector') for o in lv['objs']): block_beams(fix,pts,area,groups,locs,opaque,clear,hz,excl,lambda k:{})   # every beam is fixed here too (D, 2026-12-22)
        pairs=edge_pairs(lv,pts,area,excl,locs,opaque)
        tra={f['name'] for f in fix if f['kind']=='transmitter'}
        for a,g in enumerate(groups):
            if len(g)>=8 and a not in excl: cover(a,g,pts,vis,bvis,locs,tra)
        feed(groups,pts,bvis,locs,fix,opaque,clear,hz,excl)
    if HT: cover_floors(pts,area,excl,locs)
    hover(lv,pts,area,excl,locs,names.get('hover',{}),names.get('hover-height',{}))
    for n,L in enumerate(locs,1): L['name']='location%d'%n
    for L in locs:
        for f,k in L.get('fed',[]):
            L['why'].append(f"fed {f} (by {'itself' if k==L['key'] else next(F['name'] for F in locs if F['key']==k)})")
    write_report(path,names,lv,posts,pts,area,groups,fix,vis,locs,sel_opaque,sel_clear,hz,out,jam,pairs)
    overlaps=write_drawio(path,lv,locs,vis,jam)
    if overlaps:
        open(re.sub(r'\.drawio$','',path)+'-locations.txt','a').write(f"\nLabel overlaps left in the diagram (layout only): {'; '.join(overlaps)}.\n")
        print('label overlaps left:','; '.join(overlaps))


def outside(lv,pts,area):
    """Areas outside the puzzle: south of the entrance screen (the diagram's up is the direction of
    entry), and any area touching the frame's edge, since the frame lies just outside the enclosing
    walls (D, 2026-12-13)."""
    out={area[k] for k in pts if k[0]==0 or k[1]==0 or k[0]==int(lv['W']*2) or k[1]==int(lv['H']*2)}
    for s in lv['segs']:
        if s[0]=='screen' and s[1] in lv['entrances']:
            p=((s[2][0]+s[3][0])/2,(s[2][1]+s[3][1])/2-0.75)
            if 0<p[0]<lv['W'] and 0<p[1]<lv['H']: out.add(area[snap(p,pts)])
    return out


def edge_pairs(lv,pts,area,out,locs,opaque):
    """Give each edge a pair of locations facing each other across it, one on each floor, close enough to reach
    between, for each pair of areas it joins (D, 2026-12-22).  Returns the pairs for the report."""
    if not HT: return []
    at=lambda k:(k[0]/2,k[1]/2); true={k:HT.true(at(k)) for k in pts}; level={k:HT.level(at(k)) for k in pts}
    taken=[o['pos'] for o in lv['objs'] if o['kind'] in ('plate','floorblower','floorgears')]
    def free(k):
        if area[k] in out or pts[k]<0.35 or HT.on_stairs(at(k)) or any(f['pedestal'] and inbox(at(k),f['box']) for f in HT.floors): return False
        if any(math.dist(at(k),q)<0.5 for q in taken): return False
        return not any(near(at(k),b['p'],b['q'])[0]<0.3 and level[k]<=b['z']<=level[k]+EYE for b in HT.beams)
    overhead=lambda k:any(near(at(k),b['p'],b['q'])[0]<0.3 and b['z']>level[k]+EYE for b in HT.beams)
    ks=[k for k in pts if free(k)]; found={}   # (edge, areas and levels joined) -> its possible pairs
    for name,e in sorted(HT.edges.items()):
        a,b=e['line']; by=[(k,near(true[k],a,b)[0]) for k in ks]; by=[(k,d) for k,d in by if 0.35-1e-6<=d<=2]
        for lo,d0 in by:
            for hi,d1 in by:
                if level[hi]-level[lo]<=0.5 or math.dist(true[lo],true[hi])>REACH+1e-6 or not cross(true[lo],true[hi],a,b): continue
                if any(cross(true[lo],true[hi],s[2],s[3]) for s in opaque) or any(n!=name and cross(true[lo],true[hi],*f['line']) for n,f in HT.edges.items()): continue
                found.setdefault((name,area[lo],area[hi],round(level[lo],1),round(level[hi],1)),[]).append((lo,hi,d0,d1))
    res=[]
    for key,cand in found.items():
        name=key[0]; a,b=HT.edges[name]['line']; mid=((a[0]+b[0])/2,(a[1]+b[1])/2)
        have={L['key'] for L in locs}; others={k for n,c in found.items() if n!=key and n not in [r['key'] for r in res] for p in c for k in p[:2]}
        def score(p):
            lo,hi,d0,d1=p; new=[k for k in (lo,hi) if k not in have]
            return (len(new),-sum(k in others for k in new),-sum(overhead(k) for k in new),sum(pts[k]<0.5 for k in new),sum(k[0]%2+k[1]%2 for k in new),
                    round(abs(d0-1)+abs(d1-1),2),round(math.dist(true[lo],mid)+math.dist(true[hi],mid),2),lo,hi)
        lo,hi,d0,d1=min(cand,key=score); g=[s[1] for s in lv['segs'] if s[0]=='gate' and cross(true[lo],true[hi],s[2],s[3]) and not (s[1] in HT.gates and HT.gates[s[1]][1]<=level[hi])]   # a gate below the upper floor is not in the way
        for k,side in ((lo,'lower'),(hi,'upper')):
            why=f'pair across {name}, {side} side'; old=next((L for L in locs if L['key']==k),None)
            if old: old['why'].append(why)
            else: locs.append({'key':k,'area':area[k],'why':[why]})
        res.append({'key':key,'edge':name,'lo':lo,'hi':hi,'dist':math.dist(true[lo],true[hi]),'drawn':math.dist(at(lo),at(hi)),'rise':level[hi]-level[lo],'gates':g})
    res+=[{'edge':n,'lo':None} for n in sorted(HT.edges) if not any(r['edge']==n for r in res)]
    return res


def cover_floors(pts,area,out,locs):
    """Give each raised floor (not a pedestal's top) that holds no location one, nearest its middle, whole
    metres and 1 m from barriers preferred: a floor joined to another by stairs shares its area, so the
    other rules can leave it empty (D, 2026-12-21)."""
    for f in HT.floors:
        x1,y1,x2,y2=f['box']; mid=((x1+x2)/2,(y1+y2)/2)
        if f['pedestal'] or any(inbox((L['key'][0]/2,L['key'][1]/2),f['box']) for L in locs): continue
        ks=[k for k in pts if inbox((k[0]/2,k[1]/2),f['box']) and area[k] not in out]
        if not ks: continue
        k=min(ks,key=lambda k:(0 if pts[k]>=1 else 1,0 if k[0]%2==0 and k[1]%2==0 else 1,math.dist((k[0]/2,k[1]/2),mid)))
        locs.append({'key':k,'area':area[k],'why':['on '+f['name']+' (no other location there)']})


def hover(lv,pts,area,out,locs,aloft,measured):
    """Append a hover location above each floor blower and floor gears, at its stream's height
    (D, 2026-12-14), after every ground location so their numbers stand.  It holds the objects the
    names file's `hover` puts above its blower, and takes over their starting-place anchors."""
    for o in lv['objs']:
        if o['kind'] not in ('floorblower','floorgears'): continue
        m=re.search(r'stream ([\d.]+) m',o['tip']) or re.search(r'blows up ([\d.]+) m',o['tip'])
        k=snap(o['pos'],pts)
        if area[k] in out: continue
        h=measured[o['name']][0] if o['name'] in measured else float(m[1])+(HT.level(o['pos']) if HT else 0); x,y=k[0]/2,k[1]/2
        side=next(((dx,dy) for dx,dy in ((0,2.5),(0,-2.5),(2.5,0),(-2.5,0))
                   if (j:=(round((x+dx)*2),round((y+dy)*2))) in pts and pts[j]>=1.0 and (HT and area[j] not in out or area[j]==area[k])
                   and not any(math.dist(q['pos'],(x+dx,y+dy))<1.2 for q in lv['objs'])
                   and not any(math.dist((L['key'][0]/2+L.get('draw',(0,0))[0],L['key'][1]/2+L.get('draw',(0,0))[1]),(x+dx,y+dy))<1.5 for L in locs)),(0,2.5))
        held=[n for n,(b,_) in aloft.items() if b==o['name']]
        why=[f"anchor: hover above {o['name']} ({fm(h)} m)"]
        for n in held:
            w='anchor: starting place of '+n
            for L in locs:
                if w in L['why']: L['why'].remove(w)
            why.append(w)
        locs.append({'key':k,'area':area[k],'elev':h,'draw':side,'holds':held,'why':why})


def label(L):
    """A location's label: its name, with its height when in the air."""
    return L['name']+(f" ({fm(L['elev'])} m)" if 'elev' in L else '')


def cover(a,g,pts,vis,bvis,locs,tra):
    """Add grid points of area a until every fixture it sees directly (vis, selection sight), and
    every transmitter whose beam reaches it through exactly one gate (bvis, beam sight; by that
    gate), is seen from one of them."""
    cx=sum(k[0] for k in g)/len(g); cy=sum(k[1] for k in g)/len(g)
    pool=[k for k in g if pts[k]>=0.5] or g
    need={f for k in g for f,r in vis[k].items() if not gated(r)}
    while True:
        have={f for L in locs if L['area']==a for f,r in vis[L['key']].items() if not gated(r)}
        left=need-have
        if not left: break
        def score(k):
            new=[f for f,r in vis[k].items() if f in left and not gated(r)]
            return (-len(new),sum(1 for f in new if vis[k][f][1]),0 if k[0]%2==0 and k[1]%2==0 else 1,0 if pts[k]>=1 else 1,(k[0]-cx)**2+(k[1]-cy)**2)
        k=min(pool,key=score)
        if score(k)[0]==0: break
        locs.append({'key':k,'area':a,'why':['sees '+', '.join(sorted(f for f,r in vis[k].items() if f in left and not gated(r)))]})
    need={route(f,r) for k in g for f,r in bvis[k].items() if f in tra and len(route(f,r)[1])==1}
    while True:
        have={route(f,r) for L in locs if L['area']==a for f,r in bvis[L['key']].items()}
        left=need-have
        if not left: break
        def score(k):
            new=[r for f,r in bvis[k].items() if route(f,r) in left]
            return (-len(new),sum(1 for r in new if r[1]),0 if k[0]%2==0 and k[1]%2==0 else 1,0 if pts[k]>=1 else 1,(k[0]-cx)**2+(k[1]-cy)**2)
        k=min(pool,key=score)
        if score(k)[0]==0: break
        why='sees '+', '.join(sorted(f+' via '+gs[0] for f,gs in (route(f,r) for f,r in bvis[k].items()) if (f,gs) in left))
        old=next((L for L in locs if L['key']==k),None)
        if old: old['why'].append(why)
        else: locs.append({'key':k,'area':a,'why':[why]})
    if not any(L['area']==a for L in locs):
        k=min(g,key=lambda k:(-min(pts[k],3),0 if k[0]%2==0 and k[1]%2==0 else 1,(k[0]-cx)**2+(k[1]-cy)**2))
        locs.append({'key':k,'area':a,'why':['most interior point (no fixture or anchor)']})


def cover_jam(a,g,pts,jv,locs):
    """Jammer mode: add whole-metre points of area a until every gate and mine it can jam directly
    is jammed from one of its locations."""
    cx=sum(k[0] for k in g)/len(g); cy=sum(k[1] for k in g)/len(g)
    pool=[k for k in g if pts[k]>=0.5 and k[0]%2==0 and k[1]%2==0] or [k for k in g if pts[k]>=0.5] or g
    need={f for k in pool for f,r in jv(k).items() if not gated(r)}
    while True:
        have={f for L in locs if L['area']==a for f,r in jv(L['key']).items() if not gated(r)}
        left=need-have
        if not left: break
        def score(k):
            new=[f for f,r in jv(k).items() if f in left and not gated(r)]
            return (-len(new),sum(1 for f in new if jv(k)[f][1]),0 if pts[k]>=1 else 1,(k[0]-cx)**2+(k[1]-cy)**2)
        k=min(pool,key=score)
        if score(k)[0]==0: break
        why='jams '+', '.join(sorted(f for f,r in jv(k).items() if f in left and not gated(r)))
        old=next((L for L in locs if L['key']==k),None)
        if old: old['why'].append(why)
        else: locs.append({'key':k,'area':a,'why':[why]})
    if not any(L['area']==a for L in locs):
        k=min(g,key=lambda k:(-min(pts[k],3),0 if k[0]%2==0 and k[1]%2==0 else 1,(k[0]-cx)**2+(k[1]-cy)**2))
        locs.append({'key':k,'area':a,'why':['most interior point (nothing to jam, no anchor)']})


def block_beams(fix,pts,area,groups,locs,opaque,clear,hz,out,jv):
    """Levels with no connectors: each fixed beam (a transmitter and a receiver of its colour facing each other on
    a clear line, gates allowed) gets a location on the beam in every area it crosses, unless one is
    there already: the agent or a jammer standing there blocks it (told, leap-of-faith).  Among the
    points on the beam in an area: most targets jammed, then fewest flagged jam lines, then whole
    metres, at least 1 m from barriers, nearest the beam's middle there.  With floor heights, only
    where a standing body reaches the beam."""
    for t in [f for f in fix if f['kind']=='transmitter']:
        for r in [f for f in fix if f['kind']=='receiver' and f['color']==t['color']]:
            if not sight(r['spec'],t['spec'],opaque,clear,hz,t['faces']) or not sight(t['spec'],r['spec'],opaque,clear,hz,r['faces']): continue
            on={}
            for k in pts:
                if near((k[0]/2,k[1]/2),t['spec'],r['spec'])[0]<0.05 and pts[k]>=0.5 and area[k] not in out and not (HT and not HT.level((k[0]/2,k[1]/2))<=t['z']<=HT.level((k[0]/2,k[1]/2))+EYE): on.setdefault(area[k],[]).append(k)
            for a,ks in on.items():
                if any(L['area']==a and near((L['key'][0]/2,L['key'][1]/2),t['spec'],r['spec'])[0]<0.3 for L in locs): continue
                mid=(sum(k[0] for k in ks)/len(ks),sum(k[1] for k in ks)/len(ks))
                k=min(ks,key=lambda k:(-len(jv(k)),sum(len(r[1]) for r in jv(k).values()),0 if k[0]%2==0 and k[1]%2==0 else 1,0 if pts[k]>=1 else 1,(k[0]-mid[0])**2+(k[1]-mid[1])**2))
                why=f"blocks {t['name']} -> {r['name']}"
                old=next((L for L in locs if L['key']==k),None)
                if old: old['why'].append(why)
                else: locs.append({'key':k,'area':a,'why':[why]})


def jam_targets(lv,clear):
    """Gates (points every 0.5 m along the span) and mines, each with the clear segments a jam line
    may pass (the target gate itself left out)."""
    t=[]
    for s in lv['segs']:
        if s[0]=='gate':
            n=max(1,int(math.dist(s[2],s[3])/0.5))
            ps=[(s[2][0]+(s[3][0]-s[2][0])*(i+0.5)/n,s[2][1]+(s[3][1]-s[2][1])*(i+0.5)/n) for i in range(n)]
            if HT and s[1] in HT.gates: b,tp=HT.gates[s[1]]; ps=[q+(z,) for q in ps for z in (b+0.5,(b+tp)/2,tp-0.5)]   # any part of the gate, at three heights
            t.append({'name':s[1],'pts':ps,'clear':[c for c in clear if c is not s]})
    for o in lv['objs']:
        if o['kind']=='mine': t.append({'name':o['name'],'pts':[o['pos']],'clear':clear})
    return t


def jams(p,targets,opaque,hz):
    """Targets jammed from p: name -> best sightline (not through a gate first, then fewest flags)."""
    res={}
    for t in targets:
        best=None
        for q in t['pts']:
            r=sight(p,q,opaque,t['clear'],hz,None,HAND)
            if r and (best is None or (gated(r),len(r[1]))<(gated(best),len(best[1]))): best=r
            if best and not gated(best) and not best[1]: break
        if best: res[t['name']]=best
    return res


def feed(groups,pts,vis,locs,fix,opaque,clear,hz,out):
    """Add locations until each receiver an area could see fed is seen fed from one of its locations."""
    col={f['name']:f['color'] for f in fix}
    rec=[f['name'] for f in fix if f['kind']=='receiver']
    tra=[f['name'] for f in fix if f['kind']=='transmitter']
    los={}
    changed=True
    while changed:
        changed=False
        for a,g in enumerate(groups):
            if len(g)<8 or a in out: continue
            cx=sum(k[0] for k in g)/len(g); cy=sum(k[1] for k in g)/len(g)
            pool=[k for k in g if pts[k]>=0.5] or g
            mine=[L['key'] for L in locs if L['area']==a]
            seen=[f for f in rec if any(direct(vis,k,f) for k in g)]
            left=[f for f in seen if not any(feeder(k,f,locs,vis,col,rec,tra,opaque,clear,hz,los) for k in mine)]
            left=[f for f in left if any(feeder(k,f,locs,vis,col,rec,tra,opaque,clear,hz,los) for k in pool)]
            if not left: continue
            def score(k):
                fb=[feeder(k,f,locs,vis,col,rec,tra,opaque,clear,hz,los) for f in left]
                return (-sum(1 for b in fb if b),-sum(b[0] for b in fb if b),0 if k[0]%2==0 and k[1]%2==0 else 1,0 if pts[k]>=1 else 1,(k[0]-cx)**2+(k[1]-cy)**2)
            k=min(pool,key=score)
            fed=[(f,feeder(k,f,locs,vis,col,rec,tra,opaque,clear,hz,los)[1]) for f in left if feeder(k,f,locs,vis,col,rec,tra,opaque,clear,hz,los)]
            old=next((L for L in locs if L['key']==k),None)
            if old: old.setdefault('fed',[]).extend(fed)
            else: locs.append({'key':k,'area':a,'why':[],'fed':fed})
            changed=True


def feeder(k,f,locs,vis,col,rec,tra,opaque,clear,hz,los):
    """If point k sees receiver f fed: (receivers of f's colour its feeder lights, feeder key); else None."""
    if not direct(vis,k,f): return None
    c=col[f]
    feeds=[L['key'] for L in locs]+[k]
    best=None
    for j in feeds:
        if not any(direct(vis,j,t) for t in tra if col[t]==c): continue
        if j!=k:
            key=(min(j,k),max(j,k))
            if key not in los: los[key]=sight((k[0]/2,k[1]/2),(j[0]/2,j[1]/2),opaque,clear,hz,None,HAND)
            if not los[key] or gated(los[key]): continue
        n=sum(1 for r in rec if col[r]==c and direct(vis,j,r))
        if best is None or n>best[0]: best=(n,j)
    return best


def direct(vis,k,f):
    r=vis[k].get(f)
    return bool(r) and not gated(r)


def anchors(lv,pts,area,opaque,out):
    """Locations forced by the layout, merged when two land on the same grid point."""
    res=[]
    def add(p,why):
        k=snap(p,pts)
        old=next((L for L in res if L['key']==k),None)
        if area[k] in out: return
        if old: old['why'].append(why)
        else: res.append({'key':k,'area':area[k],'why':[why]})
    streams=[]   # wall-blower streams, uncut: an object a stream carries into a screen stops in front of it
    for o in lv['objs']:
        m=re.search(r'blows (north|south|east|west), stream ([\d.]+) m',o.get('tip','')) if o['kind']=='fan' else None
        if m: v=DIRS[m[1]]; streams.append((o['pos'],(o['pos'][0]+float(m[2])*v[0],o['pos'][1]+float(m[2])*v[1])))
    for s in lv['segs']:   # the agent passes a screen empty-handed (tech/-passability), so a screen's sides are anchors only for the entrance and for a stream's stop (D, 2026-12-13)
        if s[0]=='screen':
            mx,my=(s[2][0]+s[3][0])/2,(s[2][1]+s[3][1])/2; nx,ny=normal(s)
            for sg in (1,-1):
                p=(mx+sg*nx,my+sg*ny)
                if not (0<p[0]<lv['W'] and 0<p[1]<lv['H']): continue
                if s[1] in lv['entrances'] or any(cross(a,b,s[2],s[3]) and math.dist(p,a)<math.dist((mx-sg*nx,my-sg*ny),a) for a,b in streams): add(p,'anchor: side of '+s[1])
    for o in lv['objs']:
        if o['kind']=='plate': add(o['pos'],'anchor: '+o['name'])
    for s in lv['reach']:   # a window the agent reaches through: a location 1 m out from its middle on each side
        mx,my=(s[2][0]+s[3][0])/2,(s[2][1]+s[3][1])/2; nx,ny=normal(s)
        for sg in (1,-1):
            p=(mx+sg*nx,my+sg*ny)
            k=snap(p,pts) if 0<p[0]<lv['W'] and 0<p[1]<lv['H'] else None
            if k and not any(L['key']!=k and math.dist((k[0]/2,k[1]/2),(L['key'][0]/2,L['key'][1]/2))<=1.0 for L in res): add(p,'anchor: side of '+s[1]+' (reach through)')   # not where another anchor within 1 m serves it (D, 2026-12-13)
    for o in lv['objs']:
        if o['kind']=='switch':   # 1 m out from its wall, on the side it faces, as a ladder's foot
            d,c,_=min((near(o['pos'],s[2],s[3])+(s,) for s in opaque),key=lambda t:t[0])
            add((c[0]+(o['pos'][0]-c[0])/d,c[1]+(o['pos'][1]-c[1])/d),'anchor: '+o['name'])
    for o in lv['objs']:
        if o['kind']=='ladder':
            d,c,s=min((near(o['pos'],s[2],s[3])+(s,) for s in opaque),key=lambda t:t[0])
            nx,ny=(o['pos'][0]-c[0])/d,(o['pos'][1]-c[1])/d
            add((c[0]+nx,c[1]+ny),'anchor: foot of '+o['name'])
            add((c[0]-nx,c[1]-ny),'anchor: landing of '+o['name']+' (one-way, empty-handed)')
    for o in lv['objs']:
        if o['kind'] in ('connector','jammer','mine'): add(o['pos'],'anchor: starting place of '+o['name'])   # a mine can be blown elsewhere
        if o['kind'] in ('timerecorder','platform','sigil','tree'): add(o['pos'],'anchor: '+o['name'])   # a tree: the agent cuts it down there (D, 2026-12-13)
        if o['kind'] in ('cube','fancover','axe','tray'): add(o['pos'],'anchor: starting place of '+o['name'])   # every movable object (D, 2026-12-13)
        if o['kind'] in ('floorblower','floorgears'): add(o['pos'],'anchor: '+o['name'])   # an object is set on it
        m=re.search(r'blows (north|south|east|west), stream ([\d.]+) m',o.get('tip','')) if o['kind']=='fan' else None
        if m:   # a wall blower: in front of it, and the end of its stream (cut short by the first wall)
            v=DIRS[m[1]]; p0=(o['pos'][0]+0.75*v[0],o['pos'][1]+0.75*v[1])
            add(p0,'anchor: in front of '+o['name']); add(stream_end(p0,v,float(m[2])-0.75,opaque),'anchor: end of '+o['name']+"'s stream")
    return res


def stream_end(p,v,L,opaque):
    """The end of a stream from p along v for L m: L m out, or 0.5 m short of the first opaque barrier."""
    t=0.25
    while t<=L+1e-9:
        if any(cross((p[0]+(t-0.25)*v[0],p[1]+(t-0.25)*v[1]),(p[0]+t*v[0],p[1]+t*v[1]),b[2],b[3]) for b in opaque):
            t=max(0,t-0.75); return (p[0]+t*v[0],p[1]+t*v[1])
        t+=0.25
    return (p[0]+L*v[0],p[1]+L*v[1])


def write_report(path,names,lv,posts,pts,area,groups,fix,vis,locs,opaque,clear,hz,out,jam,pairs):
    title=names.get('title','Talos level')
    L=[f"{title}: candidate locations from {path.split('/')[-1]}.  Diagram metres, up (north) = the direction of entry.",'']
    if jam: L+=['Jammer mode (jammers, no connectors): locations cover the gates and mines a jammer can jam; the fixture and fed-receiver rules are not used.','']
    L.append('Walkable areas (every gate closed):')
    for a,g in enumerate(groups):
        up=[f['name'] for f in HT.floors if f['pedestal'] and inbox((g[0][0]/2,g[0][1]/2),f['box'])] if HT else []
        if up: L.append(f"  top of {up[0]}: {box(g)}"); continue
        if len(g)<8:
            L.append(f'  pocket {box(g)}, {len(g)} grid points: ignored'); continue
        if a in out:
            L.append(f'  outside {box(g)} (south of the entrance, or reaching the frame\'s edge): ignored'); continue
        if max(pts[k] for k in g)<0.25:
            L.append(f'  narrow {box(g)} (under 0.5 m across, e.g. between twin gates): ignored'); continue
        inside=[f['name'] for f in fix if area[snap(f['spec'],pts)]==a]+[o['name'] for o in lv['objs'] if o['kind'] in ('plate','connector','ladder','jammer','mine','fan','timerecorder','platform','sigil') and area[snap(o['pos'],pts)]==a]
        L.append(f"  area {box(g)}, about {len(g)/4:.0f} m2: {', '.join(inside) or 'no apparatus'}")
    L.append('')
    L.append('Joins between areas:')
    for s in lv['segs']:
        if s[0] in ('gate','lowering','screen','edge'):
            mx,my=(s[2][0]+s[3][0])/2,(s[2][1]+s[3][1])/2; nx,ny=normal(s); sides=[]
            for sg in (1,-1):
                p=(mx+sg*0.75*nx,my+sg*0.75*ny)
                sides.append(box(groups[area[snap(p,pts)]]) if 0<p[0]<lv['W'] and 0<p[1]<lv['H'] and area[snap(p,pts)] not in out else 'outside')
            L.append(f'  {s[1]} ({s[0]}): {sides[0]} <-> {sides[1]}')
    for Lc in locs:
        for w in Lc['why']:
            if w.startswith('anchor: landing'):
                foot=next(F for F in locs if any(x.startswith('anchor: foot of '+w.split('landing of ')[1].split(' ')[0]) for x in F['why']))
                L.append(f"  {w.split('landing of ')[1].split(' ')[0]} (ladder, one-way up): {box(groups[foot['area']])} -> {box(groups[Lc['area']])}")
    L.append('')
    seams=[s for s in posts if round(math.dist(s[2],s[3]),2)>=0.1]   # gaps under 0.1 m are seams at the diagram's 5 cm resolution
    L.append('Gaps of 0.1 to 1 m closed as posts: '+('; '.join(f'({fm(s[2][0])},{fm(s[2][1])})-({fm(s[3][0])},{fm(s[3][1])}) {s[1]}' for s in seams) or 'none'))
    L.append('')
    if HT: L+=HT.report(pts,area,groups,locs)
    if pairs:
        L.append('Edge pairs (lower and upper location, at true places):'); nm=lambda k:next(Lc['name'] for Lc in locs if Lc['key']==k and 'elev' not in Lc)
        for r in pairs:
            if not r['lo']: L.append(f"  {r['edge']}: no pair found; place one by hand"); continue
            a,b=nm(r['lo']),nm(r['hi']); L.append(f"  {r['edge']}: {a} and {b}, {r['dist']:.1f} m apart, rise {r['rise']:.1f} m   (traverse-via {a} (({' '.join([r['edge']]+r['gates'])})) {b})")
            if r['drawn']>REACH+1e-6: L.append(f"      drawn {r['drawn']:.1f} m apart, so the spec must author the reach: (reach-via {a} () {b})")
        L.append('')
    L.append('Candidate locations (* = sightline passes within 0.3 m of a barrier end, to confirm in game):')
    for Lc in locs:
        x,y=Lc['key'][0]/2,Lc['key'][1]/2
        if 'elev' in Lc:
            L.append(f"  {Lc['name']} ({fm(x)}, {fm(y)}) at {fm(Lc['elev'])} m  above area {box(groups[Lc['area']])}; {'; '.join(Lc['why'])}")
            if Lc['holds']: L.append('      holds: '+', '.join(Lc['holds']))
            L.append('      sightlines: not computed (in the air)'); continue
        up=f"at {HT.level((x,y)):g} m  " if HT and HT.level((x,y)) else ''
        L.append(f"  {Lc['name']} ({fm(x)}, {fm(y)})  {up}area {box(groups[Lc['area']])}; {'; '.join(Lc['why'])}")
        if HT and math.dist(HT.true((x,y)),(x,y))>0.05: L.append('      true place: ({}, {})'.format(*(fm(v) for v in HT.true((x,y)))))
        L.append('      sees: '+('; '.join(sightdesc(f,r) for f,r in sorted(vis[Lc['key']].items())) or 'no fixture'))
        if jam: L.append('      jams: '+('; '.join(sightdesc(f,r) for f,r in sorted(jam[0](Lc['key']).items())) or 'nothing'))
        seen=[]
        for M2 in locs:
            if M2 is Lc or 'elev' in M2: continue
            r=sight((x,y),(M2['key'][0]/2,M2['key'][1]/2),opaque,clear,hz,None)
            if r: seen.append(sightdesc(M2['name'],r))
        L.append('      sees locations: '+('; '.join(seen) or 'none'))
    L.append('')
    L.append('Fixtures not seen from any candidate location: '+(', '.join(f['name'] for f in fix if not any(f['name'] in vis[Lc['key']] for Lc in locs if 'elev' not in Lc)) or 'none'))
    if jam: L.append('Gates and mines not jammed from any candidate location: '+(', '.join(t['name'] for t in jam[1] if not any(t['name'] in jam[0](Lc['key']) for Lc in locs)) or 'none'))
    L.append('')
    L.append('Spec lines (diagram metres):')
    for Lc in locs:
        q=(Lc['key'][0]/2,Lc['key'][1]/2); ped=[f for f in HT.floors if f['pedestal'] and inbox(q,f['box'])] if HT else []; h=HT.level(q) if HT and not ped and 'elev' not in Lc else 0
        L.append(f"  (location-coords> {Lc['name']} {lisp(q[0])} {lisp(q[1])}{' '+lisp(round(h,1)) if h else ''})"+(f"   ;on top of {ped[0]['name']}" if ped and 'elev' not in Lc else ''))
        if 'elev' in Lc: L.append(f"  (has-elevation {Lc['name']} {lisp(Lc['elev'])})")
    for f in fix: L.append(f"  (apparatus-coords> {f['name']} {lisp(f['spec'][0])} {lisp(f['spec'][1])}{' '+lisp(round(f['z'],1)) if HT else ''})   ;faces {f['faces']}")
    for f in (HT.floors if HT else []):
        if f['pedestal']: L.append(f"  (has-height {f['name']} {Fraction(f['level']).limit_denominator(100)})")
    out=re.sub(r'\.drawio$','',path)+'-locations.txt'
    open(out,'w').write('\n'.join(L)+'\n'); print(len(locs),'locations ->',out)


def write_drawio(path,lv,locs,vis,jam):
    """Add the locations to the level diagram, replacing those of an earlier run: each a region
    (about 1.2 m square, grown to hold the objects within 1 m of its point), with no dot at its
    point (D, 2026-12-13), drawn beneath everything (but above raised floors) so the objects it holds
    show inside it."""
    cells=[]; moves=[]
    aloft={n for Lc in locs for n in Lc.get('holds',[])}
    for n,Lc in enumerate(locs):
        x,y=Lc['key'][0]/2,Lc['key'][1]/2; px,py=M+x*PX,M+(lv['H']-y)*PX
        mem=[] if 'elev' in Lc else [o for o in lv['objs'] if o['kind']!='fan' and o['name'] not in aloft and math.dist(o['pos'],(x,y))<=1.0]   # a wall blower is not held; a ladder and a switch are, by the location the agent uses them from (D, 2026-12-13)
        x0,x1,y0,y1=x-HALF,x+HALF,y-HALF,y+HALF
        for o in mem:   # grown to hold its objects, but not for a ladder: the region keeps its size (D, 2026-12-13)
            if o['kind']!='ladder': x0,x1,y0,y1=min(x0,o['pos'][0]-0.35),max(x1,o['pos'][0]+0.35),min(y0,o['pos'][1]-0.35),max(y1,o['pos'][1]+0.35)
        if 'elev' in Lc:   # in the air: an ordinary region set beside its point, with a callout line to it (D, 2026-12-14)
            dx,dy=Lc['draw']; x0,x1,y0,y1=x+dx-HALF,x+dx+HALF,y+dy-HALF,y+dy+HALF
            tip=f"{Lc['name']} ({fm(x)}, {fm(y)}) at {fm(Lc['elev'])} m: {'; '.join(Lc['why'])}."+(f" Holds: {', '.join(Lc['holds'])}." if Lc['holds'] else '')+" Drawn beside its point, with a callout line to it. Sightlines not computed (in the air)"
            for i,h in enumerate(Lc['holds']): moves.append((h,M+(x+dx+(i-(len(Lc['holds'])-1)/2)*0.5)*PX,M+(lv['H']-y-dy)*PX))
            ex,ey=x+dx-HALF*(dx>0)+HALF*(dx<0),y+dy-HALF*(dy>0)+HALF*(dy<0)   # the region's edge facing the point
            H=lv['H']
            cells.insert(0,f'<mxCell id="loc{n+1}-line" value="" tooltip="" style="endArrow=none;html=1;strokeWidth=1;strokeColor=#999999;dashed=1;locked=1;pointerEvents=0;" edge="1" parent="1"{blower_end(lv,Lc)} target="loc{n+1}"><mxGeometry relative="1" as="geometry"><mxPoint x="{M+x*PX:.1f}" y="{M+(H-y)*PX:.1f}" as="sourcePoint"/><mxPoint x="{M+ex*PX:.1f}" y="{M+(H-ey)*PX:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
        else:
            tip=f"{Lc['name']} ({fm(x)}, {fm(y)}): {'; '.join(Lc['why'])}."+(f" Holds: {', '.join(o['name'] for o in mem)}." if mem else '')+" Sees: "+('; '.join(sightdesc(f,r) for f,r in sorted(vis[Lc['key']].items())) or 'no fixture')
            if jam: tip+='. Jams: '+('; '.join(sightdesc(f,r) for f,r in sorted(jam[0](Lc['key']).items())) or 'nothing')
        gy=M+(lv['H']-y1)*PX
        cells.append(f'<mxCell id="loc{n+1}" value="{html.escape(label(Lc))}" tooltip="{html.escape(tip)}" style="rounded=1;arcSize=20;fillColor=#F5EBFF;strokeColor=#9933CC;dashed=1;fontSize=9;fontColor=#660099;labelPosition=right;align=left;" vertex="1" parent="1"><mxGeometry x="{M+x0*PX:.1f}" y="{gy:.1f}" width="{(x1-x0)*PX:.1f}" height="{(y1-y0)*PX:.1f}" as="geometry"/></mxCell>')
    kept=kept_labels(lv['xml'])
    base=re.sub(r'<mxCell id="loc(pt|lbl)?\d+(-line)?".*?</mxCell>','',lv['xml'])
    for h,cx,cy in moves: base=move_aloft(base,h,cx,cy,lv['H'])
    if lv['floorids']:   # just above the raised floors, else their boxes would hide the regions
        for i in lv['floorids']:   # first the floors themselves, beneath everything but the metre squares and axes
            m=re.search(rf'<mxCell id="{re.escape(i)}" .*?</mxCell>',base); cells.insert(lv['floorids'].index(i),m[0]); base=base.replace(m[0],'',1)
        g=re.search(r'<mxCell id="metre-grid".*?</mxCell>',base)
        if g: cells.insert(0,g[0]); base=base.replace(g[0],'',1)
    kept={('loc',)+k:('centre',v) for k,v in kept.items()}   # a label placed by hand stays where it was put, while its location keeps its name and point
    xml,overlaps=place_labels(base.replace('<mxCell id="1" parent="0"/>','<mxCell id="1" parent="0"/>'+''.join(cells),1),{**kept,**kept_object_labels(lv['xml'])})   # object labels moved by hand stay
    open(path,'w').write(xml); print('locations added to',path)
    return overlaps


def blower_end(lv,L):
    """The source of a hover location's callout line: its blower's icon, so the line follows it when dragged."""
    n=re.search(r'hover above (\S+)',' '.join(L['why'])); c=n and re.search(r'<mxCell id="((?!lbl-)[^"]+)" value="'+re.escape(n[1])+'"',lv['xml'])
    return f' source="{c[1]}"' if c else ''


def move_aloft(xml,name,cx,cy,H):
    """Centre object name's icon on (cx, cy) px, in its hover location's square, keeping its own point
    as style key at=x,y (diagram m, read back by read_level)."""
    c=re.search(r'<mxCell id="(?!loc)[^"]+" value="'+re.escape(html.escape(name))+r'" tooltip="[^"]*" style="([^"]*)" vertex="1" parent="1"><mxGeometry x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"',xml)
    st,gx,gy,w,h=c[1],float(c[2]),float(c[3]),float(c[4]),float(c[5])
    st2=st if re.search(r'(^|;)at=',st) else st+f'at={round((gx+w/2-M)/PX*20)/20:g},{round((H-(gy+h/2-M)/PX)*20)/20:g};'
    new=c[0].replace(f'style="{st}"',f'style="{st2}"',1).replace(f'x="{c[2]}" y="{c[3]}"',f'x="{cx-w/2:.1f}" y="{cy-h/2:.1f}"',1)
    return xml.replace(c[0],new,1)


def kept_labels(xml):
    """Centres (px) of location labels in the diagram as it stands: a movable label's offset, or a
    separate label cell (an earlier layout), keyed by (name, x, y)."""
    out={}; geo=r'<mxGeometry x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)" as="geometry"(?:><mxPoint x="([-\d.]+)" y="([-\d.]+)" as="offset"/>)?'
    locs={}
    for c in re.finditer(r'<mxCell id="(loc\d+)" value="([^"]*)" tooltip="([^"]*)" style="([^"]*)" vertex="1" parent="1">'+geo,xml):
        cid,val,tip,st,x,y,w,h,ox,oy=c.groups(); m=re.match(r'\S+ \(([-\d.]+), ([-\d.]+)\)',html.unescape(tip))
        if not m: continue
        key=(html.unescape(val),m[1],m[2]); locs[cid]=(key,float(x),float(y))
        if ox is not None and 'movableLabel=1' in st: out[key]=(float(x)+float(w)/2+float(ox),float(y)+float(h)/2+float(oy))
    for c in re.finditer(r'<mxCell id="loclbl(\d+)" value="([^"]*)" tooltip="[^"]*" style="[^"]*" vertex="1" parent="([^"]+)">'+geo,xml):
        n,val,par,x,y,w,h=c.groups()[:7]; cx,cy=float(x)+float(w)/2,float(y)+float(h)/2
        if par in locs: key,px,py=locs[par]; out.setdefault(key,(px+cx,py+cy))
        else:
            key=next((k for k,_,_ in locs.values() if k[0]==html.unescape(val)),None)
            if key: out.setdefault(key,(cx,cy))
    return out


def read_level(path):
    s=canonical(open(path).read())   # also reads a diagram saved by draw.io
    H=(float(re.search(r'pageHeight="(\d+)"',s).group(1))-2*M)/PX
    W=(float(re.search(r'pageWidth="(\d+)"',s).group(1))-2*M-300)/PX
    mm=lambda x,y:(round((float(x)-M)/PX*20)/20,round((H-(float(y)-M)/PX)*20)/20)   # to 5 cm: undoes the diagram's pixel rounding
    segs=[]; fixtures=[]; objs=[]; entrances={'entrance'}; reach=[]; floors=[]; floorids=[]; stairs=[]; gateh={}; edgeh={}; beams=[]
    for c in re.finditer(r'<mxCell id="([^"]+)" value="([^"]*)" tooltip="([^"]*)" style="([^"]*)" (edge|vertex)="1".*?</mxCell>',s):
        cid,val,tip,st,kind=c.groups(); val,tip=html.unescape(val),html.unescape(tip)
        if cid=='metre-grid': continue   # the drawn metre squares
        col=(re.search(r'strokeColor=([^;]*)',st) or [0,''])[1]
        if kind=='edge' and tip.startswith('fixed beam'):   # for the report of a diagram with raised floors
            g=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="sourcePoint"/><mxPoint x="([-\d.]+)" y="([-\d.]+)" as="targetPoint"/>',c.group(0)); m=re.search(r'fixed beam (\S+ -> \S+): .*?height ([\d.]+) m',tip)
            if g and m: beams.append({'name':m[1],'p':mm(g[1],g[2]),'q':mm(g[3],g[4]),'z':float(m[2])})
        if kind=='edge':
            if 'endArrow=classic' in st or col not in KIND or KIND[col]=='lowering' and 'overhead' in tip: continue
            g=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="sourcePoint"/><mxPoint x="([-\d.]+)" y="([-\d.]+)" as="targetPoint"/>',c.group(0))
            p,q=mm(g[1],g[2]),mm(g[3],g[4]); m=re.search(r'posts=([\d.]+),([\d.]+)',st)
            if m:   # a gate or screen drawn over its end posts: its field, and each post as a wall
                L=math.dist(p,q); u=((q[0]-p[0])/L,(q[1]-p[1])/L); a,b=float(m[1]),float(m[2])
                p2=(round((p[0]+u[0]*a)*20)/20,round((p[1]+u[1]*a)*20)/20); q2=(round((q[0]-u[0]*b)*20)/20,round((q[1]-u[1]*b)*20)/20)
                if a>0: segs.append(('wall','post, %.1f m'%a,p2,p))
                if b>0: segs.append(('wall','post, %.1f m'%b,q2,q))
                p,q=p2,q2
            segs.append((KIND[col],val or tip.split(' (')[0].split(':')[0],p,q))
            if KIND[col]=='window' and 'not the agent or reach' not in tip: reach.append(segs[-1])   # a window the agent reaches through
            if 'entrance screen' in tip: entrances.add(segs[-1][1])
            m=re.search(r'base ([\d.]+) m, top ([\d.]+) m',tip) if KIND[col]=='gate' else None
            if m: gateh[segs[-1][1]]=(float(m[1]),float(m[2]))
            if KIND[col]=='edge':
                lev=[float(v) for v in re.findall(r'\((?:about )?([\d.]+)(?: m)?\)',tip)]; m=re.search(r'parapet at ([\d.]+) m',tip); t=re.search(r'True place: ([xy]) ([\d.]+)',tip)
                line=(p,q) if not t else (((float(t[2]),p[1]),(float(t[2]),q[1])) if t[1]=='x' else ((p[0],float(t[2])),(q[0],float(t[2]))))
                edgeh[segs[-1][1]]={'line':line,'top':float(m[1]) if m else max(lev+[0]),'known':bool(m)}
            continue
        g=re.search(r'<mxGeometry x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"',c.group(0))
        m=re.search(r'floor (?:about )?([\d.]+) m up|footprint of (\S+), top ([\d.]+) m; solid|from the ground at its (\w+) end up to \S+, ([\d.]+) m',tip)
        if m:
            floorids.append(cid)
            (x1,y2),(x2,y1)=mm(g[1],g[2]),mm(float(g[1])+float(g[3]),float(g[2])+float(g[4])); b=(x1,y1,x2,y2); t=re.search(r'truly \(([\d.]+),([\d.]+)\)-\(([\d.]+),([\d.]+)\)',tip)
            if m[4]: stairs.append({'name':val,'box':b,'foot':m[4],'level':float(m[5])})
            else: floors.append({'name':m[2] or tip.split(':')[0],'box':b,'true':tuple(float(v) for v in t.groups()) if t else b,'level':float(m[1] or m[3]),'pedestal':bool(m[2])})
            continue
        at=re.search(r'at=([-\d.]+),([-\d.]+)',st)   # a wall-mounted icon is drawn against its wall; at= keeps the object's own point
        pos=(float(at[1]),float(at[2])) if at else mm(float(g[1])+float(g[3])/2,float(g[2])+float(g[4])/2)
        if 'mxgraph.basic.pie' in st and ('fillColor=#E02020' in st or 'fillColor=#2050E0' in st):
            fixtures.append({'name':val,'kind':'transmitter','pos':pos,'z':float((re.search(r'height ([\d.]+) m',tip) or [0,1])[1]),'own':own_point(tip,pos),'faces':re.search(r'faces (\w+)',tip)[1],'color':re.search(r': (red|blue),',tip)[1]})
        elif 'mxgraph.basic.pie' in st and 'fillColor=#FFFFFF' in st:
            fixtures.append({'name':val,'kind':'receiver','pos':pos,'z':float((re.search(r'height ([\d.]+) m',tip) or [0,1])[1]),'own':own_point(tip,pos),'faces':re.search(r'faces (\w+)',tip)[1],'color':re.search(r': (red|blue),',tip)[1]})
        elif 'shape=hexagon' in st: objs.append({'kind':'connector','name':val,'pos':pos})
        elif 'fillColor=#FFD700' in st: objs.append({'kind':'plate','name':val,'pos':pos})
        elif 'mxgraph.basic.rect' in st: objs.append({'kind':'ladder','name':val.split(',')[0],'pos':pos})
        elif (('rhombus' in st or 'triangle' in st or 'ellipse' in st) and 'fillColor=#FF9900' in st) or any(k in st for k in ('mxgraph.basic.sun','mxgraph.basic.flash','shape=image','fillColor=#A0522D')):
            m=re.search(r'\((\w+)\) at',tip); objs.append({'kind':m[1] if m else 'unknown','name':val,'pos':pos,'tip':tip})
        elif 'triangle' in st and 'fillColor=#2E8B57' in st: objs.append({'kind':'tree','name':val,'pos':pos,'tip':tip})   # a tree (green triangle)
        elif 'ellipse' in st and 'fillColor=#CCCCCC' in st and "puzzle's goal" in tip: objs.append({'kind':'sigil','name':val,'pos':pos})
    return {'W':W,'H':H,'segs':segs,'fixtures':fixtures,'objs':objs,'entrances':entrances,'reach':reach,'xml':s,'floors':floors,'floorids':floorids,'stairs':stairs,'gateh':gateh,'edgeh':edgeh,'beams':beams}


def own_point(tip,pos):
    """A fixture's point as its tooltip gives it, to 0.1 m; else its icon's."""
    m=re.search(r'at \(([-\d.]+),([-\d.]+)\) m',tip)
    return (float(m[1]),float(m[2])) if m else (round(pos[0],1),round(pos[1],1))


def fixtures_for_spec(fixtures,own=False):
    """Wall line at the whole metre behind the fixture, plus 1/10 on its facing side; its own point in
    a diagram with raised floors (or when OWN)."""
    if own or HT: return [dict(f,spec=f['own']) for f in fixtures]
    out=[]
    for f in fixtures:
        dx,dy=DIRS[f['faces']]; x,y=f['pos']
        sx=round(x)+0.1*dx if dx else round(x,1)
        sy=round(y)+0.1*dy if dy else round(y,1)
        out.append(dict(f,spec=(round(sx,1),round(sy,1))))
    return out


def bridges(segs):
    """Posts: a barrier end within 1 m of another barrier it does not touch is joined to it."""
    out=[]; seen=set()
    for s in segs:
        for e in (s[2],s[3]):
            if any(t is not s and near(e,t[2],t[3])[0]<0.01 for t in segs): continue   # already joined (e.g. a drawn post)
            best=min((near(e,t[2],t[3]) for t in segs),key=lambda r:r[0] if r[0]>=0.01 else 99)
            if 0.01<=best[0]<1.0:
                c=(round(best[1][0],2),round(best[1][1],2)); key=frozenset((e,c))
                if key not in seen:
                    seen.add(key); out.append(('post','gap %.1f m'%best[0],e,c))
    return out


def hazards(walk):
    """Barrier ends a sightline may graze: every end except one inside an opaque run."""
    out=[]
    for s in walk:
        for e in (s[2],s[3]):
            if any(math.dist(e,h)<0.05 for h in out): continue
            touch=[t for t in walk if near(e,t[2],t[3])[0]<0.05]
            if any(t[0] in OPAQUE and min(math.dist(e,t[2]),math.dist(e,t[3]))>0.05 for t in touch): continue
            if all(t[0] in OPAQUE for t in touch):
                u=[unit(e,t[3] if math.dist(e,t[2])<0.05 else t[2]) for t in touch]
                if any(a[0]*b[0]+a[1]*b[1]<-0.99 for a in u for b in u): continue
            out.append(e)
    return out


def grid(W,H,walk):
    """Half-metre points not lying on a barrier, with their clearance in metres."""
    pts={}
    for i in range(int(W*2)+1):
        for j in range(int(H*2)+1):
            c=min(near((i/2,j/2),s[2],s[3])[0] for s in walk)
            if c>=0.05: pts[(i,j)]=c
    return pts


def flood(pts,walk):
    area={}; groups=[]
    for k in sorted(pts):
        if k in area: continue
        area[k]=len(groups); g=[k]; stack=[k]
        while stack:
            i,j=stack.pop()
            for n in ((i+1,j),(i-1,j),(i,j+1),(i,j-1)):
                if n in pts and n not in area and not (HT and abs(HT.level((i/2,j/2))-HT.level((n[0]/2,n[1]/2)))>0.5) and not any(cross((i/2,j/2),(n[0]/2,n[1]/2),s[2],s[3]) for s in walk):
                    area[n]=len(groups); g.append(n); stack.append(n)
        groups.append(g)
    return area,groups


def sight(p,q,opaque,clear,hz,faces,up=EYE):
    """None if blocked; else (barriers passed, flagged barrier ends).  q is the fixture when faces is given.
    With floor heights, a location end lies UP above its floor."""
    if HT: return HT.sight(p,q,opaque,clear,hz,faces,up)
    if faces and (p[0]-q[0])*DIRS[faces][0]+(p[1]-q[1])*DIRS[faces][1]<=0: return None
    if any(cross(p,q,s[2],s[3]) for s in opaque): return None
    via=[(s[0],s[1]) for s in clear if cross(p,q,s[2],s[3])]
    flags=[e for e in hz if near(e,p,q)[0]<0.3 and math.dist(e,p)>0.6 and math.dist(e,q)>0.6]
    return (via,flags)


class Heights:
    """The floor heights of a diagram with raised floors, and what they do to walking and sight."""
    def __init__(self,lv):
        self.floors=lv['floors']; self.stairs=lv['stairs']; self.gates=lv['gateh']; self.edges=lv['edgeh']; self.beams=lv['beams']
        self.fix={f['spec']:f['z'] for f in fixtures_for_spec(lv['fixtures'],True)}
        for f in self.floors:   # solid down to the ground, but a slab where it lies over another floor
            under=[g for g in self.floors if g is not f and g['level']<f['level'] and overlap(g['true'],f['true'])]
            f['base']=f['level']-1 if under else -1e9
    def on_stairs(self,p): return any(inbox(p,s['box']) for s in self.stairs)
    def level(self,p):
        """The floor height at a drawn point."""
        v=[f['level'] for f in self.floors if inbox(p,f['box'])]
        if v: return max(v)
        for s in self.stairs:
            if inbox(p,s['box']):
                x1,y1,x2,y2=s['box']; u={'west':(p[0]-x1)/(x2-x1),'east':(x2-p[0])/(x2-x1),'south':(p[1]-y1)/(y2-y1),'north':(y2-p[1])/(y2-y1)}[s['foot']]
                return s['level']*u
        return 0.0
    def true(self,p):
        """The true place of a drawn point."""
        for f in sorted(self.floors,key=lambda f:-f['level']):
            if f['box']!=f['true'] and inbox(p,f['box']):
                a,b=f['box'],f['true']
                return (b[0]+(p[0]-a[0])*(b[2]-b[0])/(a[2]-a[0]),b[1]+(p[1]-a[1])*(b[3]-b[1])/(a[3]-a[1]))
        return (p[0],p[1])
    def z(self,p,up): return p[2] if len(p)>2 else self.fix[p] if p in self.fix else self.level(p)+up
    def sight(self,p,q,opaque,clear,hz,faces,up):
        a,b=self.true(p),self.true(q); za,zb=self.z(p,up),self.z(q,up)
        if faces and (a[0]-b[0])*DIRS[faces][0]+(a[1]-b[1])*DIRS[faces][1]<=0: return None
        if any(cross(a,b,s[2],s[3]) for s in opaque): return None
        for f in self.floors:
            c=clip(a,b,f['true'])
            if c and (c[1]-c[0])*math.dist(a,b)>0.05:
                z0,z1=sorted((za+(zb-za)*c[0],za+(zb-za)*c[1]))
                if z0<f['level']-0.02 and z1>f['base']: return None
        via=[]; doors=[s for s in clear if s[0]=='gate']
        def opening(s,z): return s[1] not in self.gates or self.gates[s[1]][0]<=z<=self.gates[s[1]][1]
        for s in clear:
            e0,e1=self.edges[s[1]]['line'] if s[0]=='edge' else (s[2],s[3])
            if not cross(a,b,e0,e1): continue
            z=za+(zb-za)*where(a,b,e0,e1)
            if s[0]=='edge':
                if any(cross(a,b,g[2],g[3]) and near(((e0[0]+e1[0])/2,(e0[1]+e1[1])/2),g[2],g[3])[0]<0.3 and opening(g,z) for g in doors): continue   # through the gate below it
                top=self.edges[s[1]]['top']
                if z<top: return None
                if z<top+0.5: via.append((s[0],s[1]))
            elif s[0]!='gate' or opening(s,z): via.append((s[0],s[1]))
        flags=[e for e in hz if near(e,a,b)[0]<0.3 and math.dist(e,a)>0.6 and math.dist(e,b)>0.6]
        return (via,flags)
    def at(self,p):
        """The highest floor (or None, the ground) at a true point."""
        return max((f for f in self.floors if inbox(p,f['true'])),key=lambda f:f['level'],default=None)
    def report(self,pts,area,groups,locs):
        L=['Floor levels (m above the ground; sight 1.5 m above the floor, connectors and jammers 1 m):']
        for f in sorted(self.floors,key=lambda f:f['level']):
            L.append(f"  {f['name']}: {f['level']:g} m, "+'({:g},{:g})-({:g},{:g})'.format(*f['box'])+('; true place ({:g},{:g})-({:g},{:g})'.format(*f['true']) if f['box']!=f['true'] else ''))
        for s in self.stairs: L.append(f"  {s['name']}: from the ground at its {s['foot']} end up to {s['level']:g} m")
        L+=['','Drops at the edges (on foot the agent jumps up at most 1 m):']
        for n,e in sorted(self.edges.items()):
            (x1,y1),(x2,y2)=e['line']; nx,ny=normal((0,0,e['line'][0],e['line'][1])); m=((x1+x2)/2,(y1+y2)/2)
            sides=[(m[0]+sg*0.75*nx,m[1]+sg*0.75*ny) for sg in (1,-1)]; lv=[(self.at(q)['level'] if self.at(q) else 0.0) for q in sides]
            lo=sides[lv.index(min(lv))]; hi=max(lv); f=self.at(lo); rise=hi-min(lv)
            L.append(f"  {n}: {rise:.1f} m, {hi:g} m down to {min(lv):g} m ({f['name'] if f else 'the ground'}), landing at about ({fm(lo[0])}, {fm(lo[1])}), area {box(groups[area[snap(lo,pts)]])}; {'up as well' if rise<=1 else 'down only on foot'}"+('' if e['known'] else '; parapet height not known, taken as none'))
        L+=['','Fixed beams (a standing agent is 1.5 m tall in tech/):']
        for b in self.beams:
            a,c=self.true(b['p']),self.true(b['q']); z=b['z']; over=[]
            for f in sorted(self.floors,key=lambda f:f['level']):
                k=clip(a,c,f['true'])
                if not k or (k[1]-k[0])*math.dist(a,c)<0.1: continue
                if any(g['level']>f['level'] and g['level']<=z and overlap(g['true'],f['true']) for g in self.floors): continue   # roofed by a floor the beam passes over
                over.append(f"{z-f['level']:.1f} m above {f['name']}")
            cut=[Lc['name'] for Lc in locs if 'elev' not in Lc and near((Lc['key'][0]/2,Lc['key'][1]/2),b['p'],b['q'])[0]<0.3 and self.level((Lc['key'][0]/2,Lc['key'][1]/2))<=z<=self.level((Lc['key'][0]/2,Lc['key'][1]/2))+EYE]
            L.append(f"  {b['name']}: {z:g} m above the ground"+(', '+', '.join(over) if over else '')+f"; cut by a body standing at: {', '.join(cut) or 'no candidate location'}")
        return L+['']


def inbox(p,b): return b[0]-1e-6<=p[0]<=b[2]+1e-6 and b[1]-1e-6<=p[1]<=b[3]+1e-6


def overlap(a,b): return min(a[2],b[2])-max(a[0],b[0])>0.1 and min(a[3],b[3])-max(a[1],b[1])>0.1


def clip(a,b,box):
    """The part (t0, t1) of segment ab inside the box, or None."""
    t0,t1=0.0,1.0
    for i in (0,1):
        d=b[i]-a[i]; lo,hi=box[i],box[i+2]
        if abs(d)<1e-9:
            if not lo<a[i]<hi: return None
            continue
        u,v=sorted(((lo-a[i])/d,(hi-a[i])/d)); t0,t1=max(t0,u),min(t1,v)
    return (t0,t1) if t1>t0 else None


def where(a,b,p,q):
    """How far along ab (0 to 1) it crosses the line pq."""
    d=(b[0]-a[0])*(q[1]-p[1])-(b[1]-a[1])*(q[0]-p[0])
    return max(0.0,min(1.0,((p[0]-a[0])*(q[1]-p[1])-(p[1]-a[1])*(q[0]-p[0]))/d)) if abs(d)>1e-9 else 0.5


def sightdesc(name,r):
    via,flags=r
    return name+''.join(f" {'via' if k=='gate' else 'over' if k=='edge' else 'through'} {n}" for k,n in via)+(' *near ('+'), ('.join(f'{fm(e[0])},{fm(e[1])}' for e in flags)+')' if flags else '')


def route(f,r):
    """Fixture f with the gates its sightline r passes through."""
    return (f,tuple(sorted(n for k,n in r[0] if k=='gate')))


def gated(r):
    return any(k=='gate' for k,n in r[0])


def snap(p,pts):
    k=(round(p[0]*2),round(p[1]*2))
    return k if k in pts else min(pts,key=lambda j:(j[0]/2-p[0])**2+(j[1]/2-p[1])**2)


def box(g):
    xs=[k[0]/2 for k in g]; ys=[k[1]/2 for k in g]
    return f'x {fm(math.floor(min(xs)))}-{fm(math.ceil(max(xs)))}, y {fm(math.floor(min(ys)))}-{fm(math.ceil(max(ys)))}'


def normal(s):
    dx,dy=s[3][0]-s[2][0],s[3][1]-s[2][1]; n=math.hypot(dx,dy)
    return (-dy/n,dx/n)


def unit(a,b):
    d=math.dist(a,b) or 1
    return ((b[0]-a[0])/d,(b[1]-a[1])/d)


def near(p,a,b):
    dx,dy=b[0]-a[0],b[1]-a[1]; L2=dx*dx+dy*dy or 1
    u=max(0,min(1,((p[0]-a[0])*dx+(p[1]-a[1])*dy)/L2)); c=(a[0]+u*dx,a[1]+u*dy)
    return (math.dist(p,c),c)


def cross(p,q,a,b):
    """Segments pq and ab meet, touching and overlapping included."""
    o1,o2,o3,o4=orient(p,q,a),orient(p,q,b),orient(a,b,p),orient(a,b,q)
    if o1!=o2 and o3!=o4: return True
    return (o1==0 and within(p,q,a)) or (o2==0 and within(p,q,b)) or (o3==0 and within(a,b,p)) or (o4==0 and within(a,b,q))


def orient(a,b,c):
    v=(b[0]-a[0])*(c[1]-a[1])-(b[1]-a[1])*(c[0]-a[0])
    return 0 if abs(v)<1e-9 else (1 if v>0 else -1)


def within(a,b,c):
    return min(a[0],b[0])-1e-9<=c[0]<=max(a[0],b[0])+1e-9 and min(a[1],b[1])-1e-9<=c[1]<=max(a[1],b[1])+1e-9


def fm(v):
    return '%g'%round(v,1)   # positions in the report and tooltips to 0.1 m


def lisp(v):
    f=Fraction(v).limit_denominator(10)
    return str(f.numerator) if f.denominator==1 else f'{f.numerator}/{f.denominator}'


if __name__=='__main__':
    main()
