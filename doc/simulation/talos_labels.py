"""Label placement for the Talos level diagrams (talos-level-drawio.py, talos-level-locations.py).
place_labels(xml) gives every named thing a label of its own: a text cell (id 'lbl-<cell id>') joined to its icon,
location, gate, window, screen or edge by a thin grey line whose two ends are attached to the two cells.  So in
draw.io the icon and its label can each be selected and dragged with one click, and the line follows either
(D, 2026-12-24; tried in draw.io's own web program).  Icons lie above walls, beams and gates, so that a click picks them.  Icons and labels cannot be resized, turned or connected by
hand, so a drag never resizes a small icon, starts a new line or splits a wall.  The thing itself keeps its name as
its value, not shown (noLabel=1).  A floor or other large box keeps its name inside it, unless a marker lies on it.
Each label tries eight places around its marker, then rings further out, and takes the cheapest: other labels and
markers count most, then a wall, window or gate between the label and its marker (the label would sit in the next
room), lines and location squares covered, joining lines crossed, distance, and the order of preference.  After the
first round every label is tried again, several times, with all the others in place.  Order: fixtures, then ladders,
connectors and plates, then others, then gates and windows, then locations, then floors.  Text widths are estimated
from the font size.  Returns (xml, overlaps): overlaps lists label pairs still touching.
keep, from kept_object_labels on the diagram as last saved, holds the labels moved by hand: each stays where it was
put, while its thing keeps its name and point (an edge: its name and ends) (D, 2026-12-13)."""
import re,html,math
import xml.etree.ElementTree as ET
GAP=3; CW=0.56
POS={'right':('right','left','middle','middle'),'left':('left','right','middle','middle'),
     'above':('center','center','top','bottom'),'below':('center','center','bottom','top'),
     'above right':('right','left','top','bottom'),'below right':('right','left','bottom','top'),
     'above left':('left','right','top','bottom'),'below left':('left','right','bottom','top')}
DROP=('labelPosition','align','verticalLabelPosition','verticalAlign','noLabel','labelBackgroundColor','movableLabel','lofs')
CELL=re.compile(r'<mxCell id="([^"]+)" value="([^"]*)"(?: tooltip="([^"]*)")? style="([^"]*)" (edge|vertex)="1".*?</mxCell>')


def place_labels(xml,keep=None):
    keep=keep or {}
    xml=re.sub(r'<mxCell id="lbl-[^"]*".*?</mxCell>','',xml)
    xml=re.sub(r'noLabel=1;','',xml)
    marks,fixed,lines=read_cells(xml)
    order=sorted(marks,key=lambda m:(m['rank'],m['y'],m['x'])); at={}
    for m in order:
        k=label_key(m['id'],m['name'],m['tip'])
        if k in keep: m['hand']=True; at[m['id']]=keep_box(m,keep[k])
    for turn in range(6):   # the first round fills in; the others settle each label among all the rest
        moved=False
        for m in order:
            if m.get('hand'): continue
            others=[(o['box'],12 if o['id'].startswith('loc') and holds(o,m) else 50) for o in marks if o is not m and not o['big']]
            placed=[(o['name'],at[o['id']]) for o in marks if o is not m and o['id'] in at]
            leads=[lead(o,at[o['id']]) for o in marks if o is not m and o['id'] in at]
            others+=[(o['box'],30) for o in marks if o is not m and o['big'] and max(o['w'],o['h'])<=100]   # keep out of a small crowded floor
            b=min(spots(m),key=lambda t:cost(t[1],placed,fixed,others,lines,m,leads)+t[0])[1]
            if at.get(m['id'])!=b: moved=True
            at[m['id']]=b
        if not moved: break
    extra=[]; overlaps=[]
    for i,m in enumerate(order):
        b=at[m['id']]; extra.append(text_cell(m,b,m.get('hand')))
        overlaps+=[f"{m['name']} / {o['name']}" for o in order[:i] if meet(b,at[o['id']])]
        new=m['cell'].replace(f'style="{m["old"]}"',f'style="{m["style"]}noLabel=1;"',1)
        if m['kind']=='vertex': new=re.sub(r'<mxPoint x="[-\d.]+" y="[-\d.]+" as="offset"/></mxGeometry>','</mxGeometry>',new)
        else: new=re.sub(r'<mxPoint x="[-\d.]+" y="[-\d.]+" as="offset"/>','',re.sub(r'<mxGeometry [^>]*as="geometry">','<mxGeometry relative="1" as="geometry">',new))
        if m['kind']=='vertex' and not m['big']: new=fixed_size(new)
        xml=xml.replace(m['cell'],new,1); m['new']=new
    icons=[m['new'] for m in marks if m['kind']=='vertex' and not m['big'] and not m['id'].startswith('loc')]   # above every wall, beam and gate, so that a click picks the icon
    for c in icons: xml=xml.replace(c,'',1)
    return xml.replace('</root>',''.join(icons+extra)+'</root>'),overlaps


def fixed_size(cell):
    """A small cell that can be dragged but not resized, turned or connected by hand."""
    st=re.search(r'style="([^"]*)"',cell)[1]; new=''.join(p+';' for p in st.split(';') if p and p.split('=')[0] not in ('resizable','rotatable'))+'resizable=0;rotatable=0;'
    return re.sub(r'(vertex="1" parent="[^"]+")(?: connectable="0")?',r'\1 connectable="0"',cell.replace(f'style="{st}"',f'style="{new}"',1),1)


def spots(m):
    """Places to try for m's label: (cost of preferring another, box)."""
    out=[(n*0.6,box(name,m)) for n,name in enumerate(POS)]
    cx,cy=m['x']+m['w']/2,m['y']+m['h']/2; tw,th=m['tw'],m['th']
    for r in (6,14,24,36,50,66,84,104,126):
        for k in range(24):
            a=2*math.pi*k/24; ux,uy=math.cos(a),math.sin(a)
            px,py=cx+ux*(m['w']/2+r+tw/2),cy+uy*(m['h']/2+r+th/2)
            out.append((4+r*0.16,(px-tw/2,py-th/2,px+tw/2,py+th/2)))
    return out


def label_key(cid,name,tip):
    """What a label moved by hand is remembered by: a location's name and point, an edge's name and ends, or an object's name and point."""
    if cid.startswith('loc'):
        m=re.match(r'\S+ \(([-\d.]+), ([-\d.]+)\)',tip or ''); return ('loc',name,m[1],m[2]) if m else None
    return object_key(name,tip) or edge_key(name,tip) or ('name',name,tip)


def keep_box(m,k):
    """Where a label moved by hand lies: by its centre, whatever its size was."""
    if k[0]=='centre': cx,cy=k[1]
    elif k[0]=='in': b=moved_box(m,k[1],k[2]); cx,cy=(b[0]+b[2])/2,(b[1]+b[3])/2
    else:   # an edge label of an earlier layout: along the edge, across it, and an offset
        (x1,y1),(x2,y2)=m['ends']; g=lambda n:float((re.search(rf' {n}="([-\d.]+)"',k[1]) or [0,0])[1]); u=(g('x')+1)/2; d=math.hypot(x2-x1,y2-y1) or 1; o=k[2] or (0,0)
        cx=x1+(x2-x1)*u+(y2-y1)/d*g('y')+float(o[0]); cy=y1+(y2-y1)*u-(x2-x1)/d*g('y')+float(o[1])
    return (cx-m['tw']/2,cy-m['th']/2,cx+m['tw']/2,cy+m['th']/2)


def kept_object_labels(xml):
    """Labels moved by hand in a diagram as saved (canonical layout): a label cell dragged from where it was put (its
    'placed' style key), and in an earlier layout an object's label dragged off its place (an offset) or an edge label
    dragged (geometry x, y or an offset).  Keyed by label_key."""
    out={}; ids={}
    for c in re.finditer(r'<mxCell id="([^"]+)" value="([^"]*)" tooltip="([^"]*)" style="([^"]*)" (edge|vertex)="1" parent="[^"]+">(.*?)</mxCell>',xml):
        cid,val,tip,st,kind,geo=c.groups(); val,tip=html.unescape(val),html.unescape(tip)
        if kind=='edge':
            if cid.startswith('lbl-'): continue
            if val: ids[cid]=label_key(cid,val,tip)
            if 'noLabel=1' in st: continue
            g=re.search(r'<mxGeometry [^>]*as="geometry">',geo); o=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="offset"/>',geo)
            if val and g and (o or re.search(r' [xy]="',g[0]) and ' x="0.7" relative' not in g[0]): out[edge_key(val,tip)]=('edge',g[0],(o[1],o[2]) if o else None)
            continue
        if cid.startswith('lbl-'):
            p=re.search(r'placed=([-\d.]+),([-\d.]+);',st); g=re.search(r'x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"',geo)
            if g and cid[4:] in ids and (not p or abs(float(g[1])-float(p[1]))>0.5 or abs(float(g[2])-float(p[2]))>0.5):
                x,y,w,h=map(float,g.groups()); out[ids[cid[4:]]]=('centre',(x+w/2,y+h/2))
            continue
        k=label_key(cid,val,tip)
        if k is None: continue
        ids[cid]=k   # (name and tooltip, where the tooltip gives no point)
        if cid.startswith('loc'): continue   # an earlier layout's location labels: talos-level-locations.py, kept_labels
        o=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="offset"/>',geo)
        lo=re.search(r'lofs=([-\d.]+),([-\d.]+);',st)   # the offset the script chose; another offset was set by hand
        if o and 'noLabel=1' not in st and not (lo and abs(float(o[1])-float(lo[1]))<0.5 and abs(float(o[2])-float(lo[2]))<0.5):
            out[k]=('in',''.join(p+';' for p in st.split(';') if p and p.split('=')[0] in DROP and p.split('=')[0]!='lofs'),(float(o[1]),float(o[2])))
    return out


def object_key(name,tip):
    m=re.search(r'at \(([-\d.]+), ?([-\d.]+)\) m',tip or '')
    return (name,m[1],m[2]) if m else None


def edge_key(name,tip):
    m=re.search(r'\(([-\d.]+),([-\d.]+)\)-\(([-\d.]+),([-\d.]+)\) m',tip or '')
    return ('edge',name)+tuple(m.groups()) if m else None


def moved_box(m,keys,off):
    """Where a label moved by hand lies: its place by its label keys, shifted by its offset."""
    d=dict(p.split('=',1) for p in keys.split(';') if '=' in p)
    name=next((n for n,v in POS.items() if (v[0],v[2])==(d.get('labelPosition'),d.get('verticalLabelPosition'))),None)
    if name: b=box(name,m)
    else: cx,cy=m['x']+m['w']/2,m['y']+m['h']/2; b=(cx-m['tw']/2,cy-m['th']/2,cx+m['tw']/2,cy+m['th']/2)
    return (b[0]+off[0],b[1]+off[1],b[2]+off[0],b[3]+off[1])


def read_cells(xml):
    """Labelled markers, fixed boxes (text cells, names shown inside large boxes, markers without a name), and line segments."""
    marks=[]; fixed=[]; lines=[]; large=[]
    for c in CELL.finditer(xml):
        cid,val,tip,st,kind=c.groups(); val=html.unescape(re.sub('<[^>]+>','',html.unescape(val))); tip=html.unescape(tip or '')
        if cid=='metre-grid' or cid.startswith('ax-') and kind=='edge': continue
        fs=float((re.search(r'fontSize=(\d+)',st) or [0,11])[1]); tw,th=size(val,fs)
        mark={'cell':c.group(0),'old':st,'name':val,'tip':tip,'fs':fs,'tw':tw,'th':th,'id':cid,'kind':kind,'big':False,
              'col':(re.search(r'fontColor=([^;]*)',st) or [0,'#000000'])[1]}
        if kind=='edge':
            g=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="sourcePoint"/><mxPoint x="([-\d.]+)" y="([-\d.]+)" as="targetPoint"/>',c.group(0))
            if not g: continue
            p,q=(float(g[1]),float(g[2])),(float(g[3]),float(g[4])); w=float((re.search(r'strokeWidth=([\d.]+)',st) or [0,1])[1])/2
            lines.append((p,q,w+1,cid))
            if val:
                cx,cy=(p[0]+q[0])/2,(p[1]+q[1])/2
                w=max(w,4)   # its label a little off the line, so that a click on either picks the right one
                marks.append(dict(mark,style=st,rank=2.5,x=cx-w,y=cy-w,w=2*w,h=2*w,box=(cx-w,cy-w,cx+w,cy+w),ends=(p,q)))
            continue
        g=re.search(r'<mxGeometry x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"',c.group(0))
        x,y,w,h=map(float,g.groups()); mark.update(x=x,y=y,w=w,h=h,box=(x,y,x+w,y+h))
        if st.startswith('text;'): fixed.append((x,y,x+w,y+h)); continue
        if not val: continue
        if (w>30 or h>30) and not cid.startswith('loc'): large.append(mark); continue   # location regions may be larger
        marks.append(dict(mark,style=strip(st),rank=3 if cid.startswith('loc') else 0 if 'mxgraph.basic.pie' in st else 2 if '#CCCCCC' in st else 1))
    for m in large:   # a floor: its name inside it, where its style puts it, unless a marker lies there
        x,y=m['x']+3,m['y']+m['h']-m['th'] if 'verticalAlign=bottom' in m['old'] else m['y']; b=(x,y,x+m['tw'],y+m['th'])
        if m['tw']+3<=m['w'] and not any(meet(b,o['box']) for o in marks if o['kind']=='vertex'): fixed.append(b)
        else: marks.append(dict(m,style=m['old'],rank=4,big=True))
    return marks,fixed,lines


def holds(o,m):
    """Is marker m's centre inside location region o?"""
    cx,cy=m['x']+m['w']/2,m['y']+m['h']/2
    return o['x']<=cx<=o['x']+o['w'] and o['y']<=cy<=o['y']+o['h']


def size(s,fs):
    return len(s)*fs*CW,fs*1.25+2


def strip(st):
    return ''.join(p+';' for p in st.split(';') if p and p.split('=')[0] not in DROP)


def box(name,m):
    x,y,w,h,tw,th=m['x'],m['y'],m['w'],m['h'],m['tw'],m['th']; cx,cy=x+w/2,y+h/2
    lx={'right':x+w+GAP,'left':x-GAP-tw,'center':cx-tw/2}[POS[name][0]]
    ly={'middle':cy-th/2,'top':y-GAP-th,'bottom':y+h+GAP}[POS[name][2]]
    if POS[name][0]!='center' and POS[name][2]!='middle': ly=y-th if POS[name][2]=='top' else y+h
    return (lx,ly,lx+tw,ly+th)


CENTRED='labelPosition=center;align=center;verticalLabelPosition=middle;verticalAlign=middle;labelBackgroundColor=#FFFFFF;'


def with_offset(cell,off):
    """Vertex cell with its label offset (an mxPoint in its geometry) set to off."""
    cell=re.sub(r'<mxPoint x="[-\d.]+" y="[-\d.]+" as="offset"/></mxGeometry>','</mxGeometry>',cell)
    cell=re.sub(r'(<mxGeometry [^>]*as="geometry")/>',r'\1></mxGeometry>',cell)
    return cell.replace('</mxGeometry>',f'<mxPoint x="{off[0]:.1f}" y="{off[1]:.1f}" as="offset"/></mxGeometry>',1)


def canonical(xml):
    """A diagram written here, or saved by draw.io (attributes reordered, data wrappers), rewritten in
    the one-line layout these scripts read."""
    root=ET.fromstring(xml); d=root.find('diagram'); gm=d.find('mxGraphModel') if d is not None else None
    if gm is None: raise SystemExit('the diagram is compressed: in draw.io, File > Properties, untick Compressed, save, and run again')
    e=lambda s: html.escape(s,quote=True); cells=[]
    for c in gm.find('root'):
        if c.tag in ('object','UserObject'):
            inner=c.find('mxCell'); at=dict(inner.attrib); at.update(id=c.get('id'),value=c.get('label',''),tooltip=c.get('tooltip','')); c=inner
        elif c.tag=='mxCell': at=dict(c.attrib)
        else: continue
        if at['id']=='0': cells.append('<mxCell id="0"/>'); continue
        if at['id']=='1' and at.get('parent')=='0' and 'style' not in at: cells.append('<mxCell id="1" parent="0"/>'); continue
        kind='edge' if at.get('edge')=='1' else 'vertex'; g=c.find('mxGeometry')
        head=f'<mxCell id="{e(at["id"])}" value="{e(at.get("value",""))}" tooltip="{e(at.get("tooltip",""))}" style="{e(at.get("style",""))}" {kind}="1" parent="{e(at.get("parent","1"))}">'
        if kind=='edge':   # a moved edge label keeps its geometry x, y and offset
            pt={p.get('as'):p for p in g.findall('mxPoint')} if g is not None else {}
            sp,tp,op=pt.get('sourcePoint'),pt.get('targetPoint'),pt.get('offset')
            gxy=''.join(f' {k}="{g.get(k)}"' for k in ('x','y') if g is not None and g.get(k) is not None)
            geo=f'<mxGeometry{gxy} relative="1" as="geometry">'+(f'<mxPoint x="{sp.get("x","0")}" y="{sp.get("y","0")}" as="sourcePoint"/><mxPoint x="{tp.get("x","0")}" y="{tp.get("y","0")}" as="targetPoint"/>' if sp is not None and tp is not None else '')+(f'<mxPoint x="{op.get("x","0")}" y="{op.get("y","0")}" as="offset"/>' if op is not None else '')+'</mxGeometry>'
        else:
            g=g if g is not None else ET.Element('mxGeometry'); off=g.find("mxPoint[@as='offset']")
            geo=f'<mxGeometry x="{g.get("x","0")}" y="{g.get("y","0")}" width="{g.get("width","0")}" height="{g.get("height","0")}" as="geometry"'+(f'><mxPoint x="{off.get("x","0")}" y="{off.get("y","0")}" as="offset"/></mxGeometry>' if off is not None else '/>')
        cells.append(head+geo+'</mxCell>')
    ga=' '.join(f'{k}="{e(v)}"' for k,v in gm.attrib.items())
    return f'<mxfile host="Claude"><diagram id="{e(d.get("id","level"))}" name="{e(d.get("name",""))}"><mxGraphModel {ga}><root>{"".join(cells)}</root></mxGraphModel></diagram></mxfile>'


def lead(m,b):
    """The joining line, from the marker's middle to the nearest point of label box b."""
    c=(m['x']+m['w']/2,m['y']+m['h']/2); return (c,(min(max(c[0],b[0]),b[2]),min(max(c[1],b[1]),b[3])))


def text_cell(m,b,hand=False):
    """m's label as its own cell at box b, with the line that joins it to m, attached at both ends.  Its style key
    placed records where it was put, so that a label moved by hand is told from one that was not."""
    (cx,cy),(px,py)=lead(m,b)
    t=(f'<mxCell id="lbl-{m["id"]}" value="{html.escape(m["name"])}" tooltip="label of {html.escape(m["name"])}" '
       f'style="text;html=1;fontSize={m["fs"]:g};fontColor={m["col"]};align=center;verticalAlign=middle;labelBackgroundColor=#FFFFFF;spacing=0;resizable=0;rotatable=0;placed={"hand" if hand else f"{b[0]:.1f},{b[1]:.1f}"};" vertex="1" parent="1" connectable="0">'
       f'<mxGeometry x="{b[0]:.1f}" y="{b[1]:.1f}" width="{b[2]-b[0]:.1f}" height="{b[3]-b[1]:.1f}" as="geometry"/></mxCell>')
    e=(f'<mxCell id="lbl-{m["id"]}-line" value="" tooltip="" style="endArrow=none;html=1;strokeWidth=1;strokeColor=#999999;locked=1;pointerEvents=0;" edge="1" parent="1" source="{m["id"]}" target="lbl-{m["id"]}">'
       f'<mxGeometry relative="1" as="geometry"><mxPoint x="{cx:.1f}" y="{cy:.1f}" as="sourcePoint"/><mxPoint x="{px:.1f}" y="{py:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
    return e+t


def cost(b,placed,fixed,others,lines,m,leads=()):
    c,t=lead(m,b)
    return (100*sum(meet(b,p) for n,p in placed)+100*sum(meet(b,f) for f in fixed)
            +sum(w for o,w in others if meet(b,o))+(60 if meet(b,m['box']) and not m['big'] else 0)+25*sum(pad>2 and i!=m['id'] and crosses(c,t,p,q) for p,q,pad,i in lines)
            +sum(30 if m['id'].startswith('loc') else 12 for p,q,pad,_ in lines if cuts(b,p,q,pad))   # a location label on a wall reads as the wall's
            +20*sum(crosses(c,t,p,q) for p,q in leads)+20*sum(cuts(b,p,q,1) for p,q in leads)+20*sum(cuts(p,c,t,0) for n,p in placed)+8*sum(cuts(o,c,t,0) for o,w in others if w==50))


def crosses(a,b,p,q):
    """Do segments ab and pq cross?"""
    o=lambda u,v,w:(v[0]-u[0])*(w[1]-u[1])-(v[1]-u[1])*(w[0]-u[0])
    return o(a,b,p)*o(a,b,q)<0 and o(p,q,a)*o(p,q,b)<0


def meet(a,b):
    return a[0]<b[2] and b[0]<a[2] and a[1]<b[3] and b[1]<a[3]


def cuts(b,p,q,pad):
    """Does segment pq, widened by pad, touch box b (Liang-Barsky clip)?"""
    x0,y0,x1,y1=b[0]-pad,b[1]-pad,b[2]+pad,b[3]+pad
    dx,dy=q[0]-p[0],q[1]-p[1]; t0,t1=0.0,1.0
    for pp,qq in ((-dx,p[0]-x0),(dx,x1-p[0]),(-dy,p[1]-y0),(dy,y1-p[1])):
        if pp==0:
            if qq<0: return False
        else:
            t=qq/pp
            if pp<0: t0=max(t0,t)
            else: t1=min(t1,t)
            if t0>t1: return False
    return True
