from pathlib import Path
import io, re, statistics, subprocess, sys, tarfile, uuid, os
variant=sys.argv[1]
root=Path(__file__).resolve().parent
def metric(log):
    data=log.read_text(errors='replace')
    step=re.search(r'^(#\d+) \[.*?\] RUN --network=none .*cabal build all --offline',data,re.M)[1]
    count=len(re.findall(r'^'+step+r' [\d.]+ \[\s*\d+ of\s+\d+\] Compiling ',data,re.M))
    assert count==105,(log,count)
    secs=float(re.search(r'^'+step+r' DONE ([\d.]+)s',data,re.M)[1])
    assert 'hach 0.1.' in data
    print(log.name, count, 'modules', secs, 'seconds', 'errors 0',flush=True)
    return secs
times=[metric(root/(variant+'-build.log'))]
for i in (2,3):
    log=root/f'{variant}-{i}.log'
    stream=io.BytesIO()
    with tarfile.open(root/(variant+'.tar'),'r:') as src,tarfile.open(fileobj=stream,mode='w:') as dst:
        for entry in src:
            source=src.extractfile(entry) if entry.isfile() else None
            if entry.name=='dev.Dockerfile':
                recipe=source.read().replace(b'RUN --network=none cabal build',b'RUN --network=none : '+uuid.uuid4().hex.encode()+b' && cabal build')
                entry.size=len(recipe)
                source=io.BytesIO(recipe)
            dst.addfile(entry, source)
    cmd=['docker','buildx','build','--builder',os.environ['B'],'--output=type=cacheonly','--progress=plain','-f','dev.Dockerfile','-']
    with log.open('w') as f:
        result=subprocess.run(cmd,input=stream.getvalue(),stdout=f,stderr=subprocess.STDOUT)
    if result.returncode:
        print(log.name,'errors 1',flush=True)
        result.check_returncode()
    times.append(metric(log))
print(variant, 'offline compile median', statistics.median(times),'seconds', 'range', min(times),max(times),'errors 0')
