"""Check exact Git blob identity of public synthetic test files."""
import hashlib,json
from pathlib import Path
p=Path(__file__).resolve().parent
m=json.loads((p/'MANIFEST.json').read_text())
assert m['synthetic_only'] is True
for x in m['files']:
    b=(p/x['path']).read_bytes()
    h=hashlib.sha1(b'blob '+str(len(b)).encode()+b'\0'+b).hexdigest()
    assert h==x['git_blob_sha'],x['path']
    print(x['path'],h)
print('PASS public synthetic file identity')
