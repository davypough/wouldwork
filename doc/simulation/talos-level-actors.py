import re,struct,sys,json
d=open(sys.argv[1],'rb').read()
# object path registry: 0x08 + FString path, in file order
reg=[]
for m in re.finditer(rb'\x08(.)\x00\x00\x00(/[\x20-\x7e]+?)\x00',d,re.S):
    if m.group(1)[0]==len(m.group(2))+1: reg.append(m.group(2).decode())
def fstr(p):
    n=struct.unpack_from('<i',d,p)[0]; p+=4
    if n==0: return '',p
    if n<0:
        s=d[p:p-2*n].decode('utf-16-le').rstrip('\x00'); return s,p-2*n
    return d[p:p+n-1].decode('latin-1'),p+n
def tname(p):
    nm,p=fstr(p); k=struct.unpack_from('<i',d,p)[0]; p+=4
    kids=[]
    for _ in range(k):
        c,p=tname(p); kids.append(c)
    return (nm,kids),p
def objval(v):
    if v[:1]==b'\x08':
        n=struct.unpack_from('<i',v,1)[0]; return v[5:5+n-1].decode('latin-1')
    if v[:1]==b'\x04':
        i=struct.unpack_from('<i',v,1)[0]; return reg[i] if i<len(reg) else ('#%d'%i)
    return v.hex()[:40]
def props(p,end):
    out={}
    while p<end:
        name,p=fstr(p)
        if name=='None' or name=='': break
        (t,kids),p=tname(p)
        size=struct.unpack_from('<i',d,p)[0]; p+=4
        fl=d[p]; p+=1
        if fl&1: p+=4
        if fl&2: p+=16
        if fl&4: p+=1
        v=d[p:p+size]; q=p; p+=size
        if t=='StructProperty':
            st=kids[0][0] if kids else ''
            if fl&8 and st in('Vector','Quat','Rotator','LinearColor','Vector2D'):
                if st=='LinearColor': val=struct.unpack('<4f',v[:16])
                else: val=tuple(round(x,3) for x in struct.unpack('<%dd'%(len(v)//8),v))
            else:
                val=props(q,q+size)
        elif t=='IntProperty': val=struct.unpack('<i',v[:4])[0]
        elif t=='FloatProperty': val=round(struct.unpack('<f',v[:4])[0],3)
        elif t=='DoubleProperty': val=round(struct.unpack('<d',v[:8])[0],3)
        elif t=='BoolProperty': val=bool(fl&0x10)
        elif t=='StrProperty': val=fstr(q)[0]
        elif t=='ObjectProperty': val=objval(v)
        elif t in('EnumProperty','ByteProperty','NameProperty'):
            try: val=fstr(q)[0]
            except Exception: val=v.hex()
        elif t=='ArrayProperty':
            inner=kids[0][0] if kids else ''
            n=struct.unpack_from('<i',v,0)[0]
            if inner=='IntProperty': val=list(struct.unpack_from('<%di'%n,v,4))
            else: val='array[%d of %s] %s'%(n,inner,v[4:40].hex())
        else: val='%s(%d bytes)'%(t,size)
        out[name]=val
    return out
starts=[m.start() for m in re.finditer(b'\x0b\x00\x00\x00ActorClass\x00',d)]
acts=[]
for i,s in enumerate(starts):
    e=starts[i+1] if i+1<len(starts) else len(d)
    try: a=props(s,e)
    except Exception as ex: a={'error':str(ex)}
    acts.append(a)
json.dump(acts,open(sys.argv[2],'w'),indent=1,default=str)
print(len(reg),'paths;',len(acts),'actors')
