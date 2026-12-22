import csv, io, subprocess, sys
cli, resources = sys.argv[1:]
def run(text, question, mode):
    s = subprocess.check_output([cli, resources, text, question, mode], encoding="utf-8")
    return list(csv.DictReader(io.StringIO(s)))
c = run("La evidencia confirma la mejora.", "¿Qué confirma la evidencia?", "--candidates")
assert len(c)==1 and c[0]["origin"]=="evidencia" and c[0]["selected"]=="1", c
t = run("La evidencia confirma la mejora.", "¿Qué confirma la evidencia?", "--terms")
assert any(x["term"]=="evidencia" and x["frequency"]=="2" for x in t), t
assert not run("Texto sin operador.", "", "--candidates")
print("LSS-H08 CLI PASS")
