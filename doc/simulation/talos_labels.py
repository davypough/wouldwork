"""Label placement for the Talos level diagrams (talos-level-drawio.py, talos-level-locations.py).
place_labels(xml) re-places every point label (a small vertex with a name: fixtures, ladders,
connectors, plates, locations) so it overlaps no other label, marker or line where it can.
Each label tries eight positions around its marker (right, left, above, below, then the
diagonals) and takes the first clear one, by cost: other labels and markers count most, then
a wall, window or gate between the label and its marker (the label would sit in the next
room), then lines crossed (walls, windows, gates), then the order of preference.  Where no
position is clear it is moved out to a text cell with a grey leader line to its marker (cell
ids 'lbl-...').  Order: fixtures, then ladders, connectors and plates, then others, then
locations.  Text widths are estimated from the font size.  Running it again on its own output
gives the same result.  Returns (xml, overlaps): overlaps lists label pairs still touching.
An object's label is centred on its marker and offset to its place (style key lofs records the offset
chosen here), like a location's, so draw.io can drag it.  keep, from kept_object_labels on the
diagram as last saved, holds the labels moved by hand: each stays where it was put, while its object
keeps its name and point (an edge label: its name and ends) (D, 2026-12-13)."""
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
    placed=[]; extra=[]; overlaps=[]
    for m in sorted(marks,key=lambda m:(m['rank'],m['y'],m['x'])):
        others=[o['box'] for o in marks if o is not m and not (o['id'].startswith('loc') and holds(o,m))]   # a location region does not push away the labels of what it holds
        k=None if m['id'].startswith('loc') else object_key(m['name'],m['tip'])
        if k in keep and keep[k][0]=='in':   # moved by hand: its label keys and offset as saved
            m['style']+=keep[k][1]+'lofs=hand;'; m['offset']=keep[k][2]; b=moved_box(m,keep[k][1],keep[k][2])
            overlaps+=[f'{m["name"]} / {n}' for n,p in placed if meet(b,p)]; placed.append((m['name'],b)); continue
        if k in keep and keep[k][0]=='apart':   # its text cell moved by hand: where it was put
            b=keep[k][1]; extra.append(text_cell(m,b,True)); m['style']+='noLabel=1;'
            overlaps+=[f'{m["name"]} / {n}' for n,p in placed if meet(b,p)]; placed.append((m['name'],b)); continue
        best=None
        for n,(name,pos) in enumerate(POS.items()):
            b=box(name,m)
            c=cost(b,placed,fixed,others,lines,m)+n*0.1
            if best is None or c<best[0]: best=(c,name,b)
        if m['id'].startswith('loc'):   # a location's own label, movable (drag handle) and offset to the chosen spot
            b=best[2]
            if best[0]>=50:
                far=detached(m,placed,fixed,others,lines)
                if far[0]<best[0]: b=far[1]
            m['style']+=CENTRED+'movableLabel=1;'; m['offset']=((b[0]+b[2])/2-(m['x']+m['w']/2),(b[1]+b[3])/2-(m['y']+m['h']/2))
            overlaps+=[f'{m["name"]} / {n}' for n,p in placed if meet(b,p)]; placed.append((m['name'],b))
            continue
        if best[0]>=50:
            far=detached(m,placed,fixed,others,lines)
            if far[0]<best[0]:
                b=far[1]; extra.append(text_cell(m,b)); m['style']+='noLabel=1;'
                placed.append((m['name'],b)); hit=[n for n,p in placed[:-1] if meet(b,p)]
                overlaps+=[f'{m["name"]} / {n}' for n in hit]
                continue
        b=best[2]; m['offset']=(round((b[0]+b[2])/2-(m['x']+m['w']/2),1),round((b[1]+b[3])/2-(m['y']+m['h']/2),1))   # centred and offset, like a location's label: draw.io can drag it
        m['style']+=CENTRED+f"movableLabel=1;lofs={m['offset'][0]:.1f},{m['offset'][1]:.1f};"; placed.append((m['name'],best[2]))
        overlaps+=[f'{m["name"]} / {n}' for n,p in placed[:-1] if meet(best[2],p)]
    for m in marks:
        new=m['cell'].replace(f'style="{m["old"]}"',f'style="{m["style"]}"',1)
        if 'offset' in m: new=with_offset(new,m['offset'])
        xml=xml.replace(m['cell'],new,1)
    for c in re.finditer(r'<mxCell id="[^"]+" value="([^"]+)" tooltip="([^"]*)" style="[^"]*" edge="1".*?</mxCell>',xml):   # edge labels moved by hand
        k=edge_key(html.unescape(c[1]),html.unescape(c[2]))
        if k not in keep: continue
        new=re.sub(r'<mxGeometry [^>]*as="geometry">',keep[k][1],c[0],1)
        new=re.sub(r'<mxPoint x="[-\d.]+" y="[-\d.]+" as="offset"/>','',new)
        if keep[k][2]: new=new.replace('</mxGeometry>',f'<mxPoint x="{keep[k][2][0]}" y="{keep[k][2][1]}" as="offset"/></mxGeometry>',1)
        xml=xml.replace(c[0],new,1)
    return xml.replace('</root>',''.join(extra)+'</root>'),overlaps


def kept_object_labels(xml):
    """Labels moved by hand in a diagram as saved (canonical layout): an object's label dragged off its
    place (an offset), a label text cell dragged from where it was put (its 'placed' style key), and an
    edge label dragged (geometry x, y or an offset).  Keyed by object_key or edge_key."""
    out={}; ids={}
    for c in re.finditer(r'<mxCell id="([^"]+)" value="([^"]*)" tooltip="([^"]*)" style="([^"]*)" (edge|vertex)="1" parent="[^"]+">(.*?)</mxCell>',xml):
        cid,val,tip,st,kind,geo=c.groups(); val,tip=html.unescape(val),html.unescape(tip)
        if kind=='edge':
            g=re.search(r'<mxGeometry [^>]*as="geometry">',geo); o=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="offset"/>',geo)
            if val and g and (o or re.search(r' [xy]="',g[0])): out[edge_key(val,tip)]=('edge',g[0],(o[1],o[2]) if o else None)
            continue
        if cid.startswith('lbl-'):
            p=re.search(r'placed=([-\d.]+),([-\d.]+);',st); g=re.search(r'x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"',geo)
            if g and cid[4:] in ids and (not p or abs(float(g[1])-float(p[1]))>0.5 or abs(float(g[2])-float(p[2]))>0.5):
                x,y,w,h=map(float,g.groups()); out[ids[cid[4:]]]=('apart',(x,y,x+w,y+h))
            continue
        k=object_key(val,tip)
        if k is None or cid.startswith('loc'): continue
        ids[cid]=k; o=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="offset"/>',geo)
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
    """Point-label markers, fixed boxes (edge labels, text cells, markers), and line segments."""
    marks=[]; fixed=[]; lines=[]
    for c in CELL.finditer(xml):
        cid,val,tip,st,kind=c.groups(); val=html.unescape(re.sub('<[^>]+>','',html.unescape(val))); tip=html.unescape(tip or '')
        fs=float((re.search(r'fontSize=(\d+)',st) or [0,11])[1])
        if kind=='edge':
            g=re.search(r'<mxPoint x="([-\d.]+)" y="([-\d.]+)" as="sourcePoint"/><mxPoint x="([-\d.]+)" y="([-\d.]+)" as="targetPoint"/>',c.group(0))
            if not g: continue
            p,q=(float(g[1]),float(g[2])),(float(g[3]),float(g[4]))
            lines.append((p,q,float((re.search(r'strokeWidth=([\d.]+)',st) or [0,1])[1])/2+1))
            if val:
                cx,cy=(p[0]+q[0])/2,(p[1]+q[1])/2; tw,th=size(val,fs)
                fixed.append((cx-tw/2,cy-th/2,cx+tw/2,cy+th/2))
            continue
        g=re.search(r'<mxGeometry x="([-\d.]+)" y="([-\d.]+)" width="([\d.]+)" height="([\d.]+)"',c.group(0))
        x,y,w,h=map(float,g.groups())
        if st.startswith('text;'): fixed.append((x,y,x+w,y+h)); continue
        if not val or (w>30 or h>30) and not cid.startswith('loc'): continue   # location regions may be larger
        rank=3 if cid.startswith('loc') else 0 if 'mxgraph.basic.pie' in st else 2 if '#CCCCCC' in st else 1
        tw,th=size(val,fs)
        marks.append({'cell':c.group(0),'old':st,'style':strip(st),'name':val,'tip':tip,'fs':fs,'rank':rank,
                      'x':x,'y':y,'w':w,'h':h,'tw':tw,'th':th,'box':(x,y,x+w,y+h),'id':cid,
                      'col':(re.search(r'fontColor=([^;]*)',st) or [0,'#000000'])[1]})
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


def detached(m,placed,fixed,others,lines):
    """Best free spot for a label set apart from its marker, with its cost."""
    cx,cy=m['x']+m['w']/2,m['y']+m['h']/2; best=None
    for r in (20,30,42,56,72):
        for k in range(16):
            a=2*math.pi*k/16; px,py=cx+r*math.cos(a),cy+r*math.sin(a)
            lx=px if math.cos(a)>0.2 else px-m['tw'] if math.cos(a)<-0.2 else px-m['tw']/2
            ly=py-m['th']/2
            b=(lx,ly,lx+m['tw'],ly+m['th'])
            c=cost(b,placed,fixed,others+[m['box']],lines,m)+r*0.05
            if best is None or c<best[0]: best=(c,b)
    return best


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


def child_label(m,b,apart=False):
    """Text cell holding location m's name at box b, as a child of the location cell (geometry
    relative to it), so it can be dragged on its own and moves with the location; a label set
    apart also gets a grey leader line to the location."""
    lead=''
    if apart:
        cx,cy=m['w']/2,m['h']/2; bx0,by0,bx1,by1=b[0]-m['x'],b[1]-m['y'],b[2]-m['x'],b[3]-m['y']
        px,py=min(max(cx,bx0),bx1),min(max(cy,by0),by1)
        lead=(f'<mxCell id="loclbl{m["id"][3:]}-line" value="" tooltip="" style="endArrow=none;html=1;strokeWidth=1;strokeColor=#999999;" edge="1" parent="{m["id"]}">'
              f'<mxGeometry relative="1" as="geometry"><mxPoint x="{cx:.1f}" y="{cy:.1f}" as="sourcePoint"/><mxPoint x="{px:.1f}" y="{py:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
    return lead+(f'<mxCell id="loclbl{m["id"][3:]}" value="{html.escape(m["name"])}" tooltip="label of {html.escape(m["name"])}" '
            f'style="text;html=1;fontSize={m["fs"]:g};fontColor={m["col"]};align=center;verticalAlign=middle;labelBackgroundColor=#FFFFFF;spacing=0;connectable=0;" vertex="1" parent="{m["id"]}">'
            f'<mxGeometry x="{b[0]-m["x"]:.1f}" y="{b[1]-m["y"]:.1f}" width="{b[2]-b[0]:.1f}" height="{b[3]-b[1]:.1f}" as="geometry"/></mxCell>')


def text_cell(m,b,hand=False):   # hand: a label moved by hand, so its 'placed' key says so
    pl='hand' if hand else f'{b[0]:.1f},{b[1]:.1f}'
    cx,cy=m['x']+m['w']/2,m['y']+m['h']/2
    px,py=min(max(cx,b[0]),b[2]),min(max(cy,b[1]),b[3])
    t=(f'<mxCell id="lbl-{m["id"]}" value="{html.escape(m["name"])}" tooltip="label of {html.escape(m["name"])}" '
       f'style="text;html=1;fontSize={m["fs"]:g};fontColor={m["col"]};align=center;verticalAlign=middle;labelBackgroundColor=#FFFFFF;spacing=0;placed={pl};" vertex="1" parent="1">'
       f'<mxGeometry x="{b[0]:.1f}" y="{b[1]:.1f}" width="{b[2]-b[0]:.1f}" height="{b[3]-b[1]:.1f}" as="geometry"/></mxCell>')
    e=(f'<mxCell id="lbl-{m["id"]}-line" value="" tooltip="" style="endArrow=none;html=1;strokeWidth=1;strokeColor=#999999;" edge="1" parent="1">'
       f'<mxGeometry relative="1" as="geometry"><mxPoint x="{cx:.1f}" y="{cy:.1f}" as="sourcePoint"/><mxPoint x="{px:.1f}" y="{py:.1f}" as="targetPoint"/></mxGeometry></mxCell>')
    return e+t


def cost(b,placed,fixed,others,lines,m):
    c=(m['x']+m['w']/2,m['y']+m['h']/2); t=(min(max(c[0],b[0]),b[2]),min(max(c[1],b[1]),b[3]))
    return (100*sum(meet(b,p) for n,p in placed)+100*sum(meet(b,f) for f in fixed)
            +50*sum(meet(b,o) for o in others)+40*sum(pad>2 and crosses(c,t,p,q) for p,q,pad in lines)
            +(30 if m['id'].startswith('loc') else 5)*sum(cuts(b,p,q,pad) for p,q,pad in lines))   # a location label on a wall reads as the wall's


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
