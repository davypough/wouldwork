import re,struct,sys,json
d=open(sys.argv[1],'rb').read()
acts=json.load(open(sys.argv[2]))
i=d.find(b'ActorProperties\x00')
p=i+16
def fstr(p):
    n=struct.unpack_from('<i',d,p)[0]; p+=4
    if n==0: return '',p
    if n<0: return d[p:p-2*n].decode('utf-16-le').rstrip('\x00'),p-2*n
    return d[p:p+n-1].decode('latin-1'),p+n
def tname(p):
    nm,p=fstr(p); k=struct.unpack_from('<i',d,p)[0]; p+=4
    kids=[]
    for _ in range(k):
        c,p=tname(p); kids.append(c)
    return (nm,kids),p
(t,k),p=tname(p)
size=struct.unpack_from('<i',d,p)[0]; p+=4; fl=d[p]; p+=1
n=struct.unpack_from('<i',d,p)[0]; p+=4
end=p+n
reg=[]
sreg=[]
def objref(p):
    k=d[p]; p+=1
    if k==8:
        s,p=fstr(p); reg.append(s); return s,p
    if k==4:
        j=struct.unpack_from('<i',d,p)[0]; return reg[j],p+4
    if k==3:
        j=struct.unpack_from('<i',d,p)[0]; return ('actor',j),p+4
    if k==7:
        s,p=fstr(p); return s,p
    if k==0: return None,p
    raise ValueError('objref kind %d at %x'%(k,p-1))
def value(t,kids,q,size,fl):
    v=d[q:q+size]
    if t=='StructProperty':
        st=kids[0][0] if kids else ''
        if fl&8:
            if st=='LinearColor': return [round(x,3) for x in struct.unpack('<4f',v[:16])]
            return [round(x,3) for x in struct.unpack('<%dd'%(len(v)//8),v)]
        return props(q,q+size)
    if t=='IntProperty': return struct.unpack('<i',v[:4])[0]
    if t=='FloatProperty': return round(struct.unpack('<f',v[:4])[0],3)
    if t=='DoubleProperty': return round(struct.unpack('<d',v[:8])[0],3)
    if t=='BoolProperty': return bool(fl&0x10)
    if t=='StrProperty': return fstr(q)[0]
    if t=='ObjectProperty': return objref(q)[0]
    if t=='SoftObjectProperty':
        k=d[q]
        if k==9:
            pth,r=fstr(q+1); sreg.append(pth.split('.')[-1]); return [sreg[-1],struct.unpack_from('<i',d,r)[0]]
        if k==6:
            i,row=struct.unpack_from('<ii',d,q+1); return [sreg[i] if i<len(sreg) else i,row]
        return v.hex()
    if t=='TextProperty':
        m=re.findall(rb'[\x20-\x7e]{2,}',v); return ' '.join(x.decode() for x in m)
    if t in('EnumProperty','NameProperty'): return fstr(q)[0]
    if t=='ByteProperty': return fstr(q)[0] if size>4 else v[0]
    if t=='ArrayProperty':
        inner=kids[0][0]; m=struct.unpack_from('<i',v,0)[0]; r=q+4
        if inner=='ObjectProperty':
            out=[]
            for _ in range(m):
                o,r=objref(r); out.append(o)
            return out
        if inner=='BoolProperty': return list(v[4:4+m])
        if inner=='IntProperty': return list(struct.unpack_from('<%di'%m,v,4))
        if inner=='StructProperty':
            return 'structs[%d]'%m
        return '%s[%d]'%(inner,m)
    return '%s(%d)'%(t,size)
def props(p,end):
    out={}
    while p<end:
        name,p=fstr(p)
        if name=='None': break
        (t,kids),p=tname(p)
        size=struct.unpack_from('<i',d,p)[0]; p+=4
        fl=d[p]; p+=1
        if fl&1: p+=4
        if fl&2: p+=16
        if fl&4: p+=1
        out[name]=value(t,kids,p,size,fl); p+=size
    return out,p
q=p; entries=[]; gaps=[]
while q<end and len(entries)<len(acts):
    # entry: optional zero bytes, then 02 + class objref + props + None
    g=q
    while d[q]==0: q+=1
    gaps.append(q-g)
    nnull=(q-g)-(8 if not entries else 4)
    entries.extend([(None,{})]*nnull)
    if d[q]!=2:
        print('stop at',hex(q),'end',hex(end),len(entries)); break
    q+=1
    cls,q=objref(q)
    q+=1
    pr,q=props(q,end)
    entries.append((cls,pr))
print(len(entries),'entries'); import collections; print(collections.Counter(gaps))
for a,(c,pr) in zip(acts,entries):
    a['Traits']=c.split('.')[-1] if c else None
    a['Props']=pr
json.dump(acts,open(sys.argv[3],'w'),indent=1,default=str)
