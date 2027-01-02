# dup-scan.py [folder]: names that are defined in two or more repositories of the platform, with a hash of the body (comments and blank lines left out), to find what exists twice.  2027-01-02: docs/duplicates-2.md.
import os,re,sys,hashlib,json,collections
root=sys.argv[1] if len(sys.argv) > 1 else '/home/user'   # the folder that holds the checkouts
skip=('/obj/','/bin/','/node_modules/','/dist/','/vendor/','fable_modules','/.git/','/tests/','/demo/','/demos/','/examples/','/docs/','/site/','/fsharp-wasm/','/fsharp-glyph')
defs=collections.defaultdict(list)
pat=re.compile(r'^( {0,4})let (?:inline |private |internal |rec |mutable )*([A-Za-z_][A-Za-z0-9_\']*)')
nfiles=0
for repo in sorted(os.listdir(root)):
    if not repo.startswith('fsharp-wasm') : continue
    if repo in ('fsharp-wasm',): continue
    for dp,dn,fn in os.walk(os.path.join(root,repo)):
        if any(s in dp+'/' for s in skip): continue
        for f in fn:
            if not f.endswith('.fs'): continue
            path=os.path.join(dp,f); nfiles+=1
            try: lines=open(path,encoding='utf-8').read().split('\n')
            except: continue
            idx=[]
            for i,l in enumerate(lines):
                m=pat.match(l)
                if m: idx.append((i,len(m.group(1)),m.group(2)))
            for k,(i,ind,name) in enumerate(idx):
                end=len(lines)
                for (j,ind2,_) in idx[k+1:]:
                    if ind2<=ind: end=j;break
                body=[l for l in lines[i:end] if l.strip() and not l.strip().startswith('//')]
                n=len(body)
                norm=re.sub(r'\s+',' ','\n'.join(body))
                defs[name].append((repo,os.path.relpath(path,root),i+1,n,hashlib.md5(norm.encode()).hexdigest()[:8]))
generic=set('init update view main run start create make empty none zero one two add remove map get set apply find check parse render build draw new value values text name kind key keys id ids size sizes step steps state states model'.split())
out=[]
for name,ds in defs.items():
    repos=set(d[0] for d in ds)
    if len(repos)<2 or name in generic or len(name)<5: continue
    big=[d for d in ds if d[3]>=5]
    if len(set(d[0] for d in big))<2: continue
    hashes=collections.Counter(d[4] for d in big)
    same=max(hashes.values())
    out.append((name,len(set(d[0] for d in big)),sum(d[3] for d in big),same,big))
out.sort(key=lambda x:(-x[3]*(x[3]>1),-x[2]))
print('files',nfiles,'names defined in 2+ repos with bodies >=5 lines:',len(out))
print('IDENTICAL BODIES (same hash in 2+ places):')
for name,nr,lines,same,big in out:
    if same>1:
        h=collections.Counter(d[4] for d in big).most_common(1)[0][0]
        where=[f"{d[1]}:{d[2]}({d[3]})" for d in big if d[4]==h]
        print(f"  {name}: {same} copies, {big[0][3]} lines each:", '; '.join(where[:4]))
print('SAME NAME, DIFFERENT BODY (top by total lines):')
for name,nr,lines,same,big in sorted([o for o in out if o[3]==1],key=lambda x:-x[2])[:45]:
    print(f"  {name}: {nr} repos, {lines} lines:", '; '.join(f"{d[1].split('/')[0][13:]}:{d[1].split('/')[-1]}:{d[2]}({d[3]})" for d in big[:4]))
