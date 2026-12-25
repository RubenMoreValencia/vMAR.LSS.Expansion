#!/usr/bin/env python3
"""Install H25 into the verified H24 source tree, including the H21 metadata case."""
import argparse
import hashlib
import json
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile

def main():
    p = argparse.ArgumentParser()
    p.add_argument("root", type=pathlib.Path)
    args = p.parse_args()
    root = args.root.expanduser().resolve()
    dst = root / "vMAR.LSS.Expansion"
    kit = pathlib.Path(__file__).resolve().parent
    release = json.loads((dst / "RELEASE_ID.json").read_text())
    identity = (release.get("project"), release.get("milestone"), release.get("version"))
    allowed = {
        ("vMAR.LSS.Expansion", "LSS-H21", "0.3.0-h21-candidate"),
        ("vMAR.LSS.Expansion", "LSS-H24", "0.3.1-h24-candidate"),
    }
    if identity not in allowed:
        raise ValueError("Identidad de biblioteca no reconocida: " + repr(identity))
    cm = dst / "CMakeLists.txt"
    text = cm.read_text()
    required = [
        "include/vmar_lss_expansion/combinacion_h24.h",
        "include/vmar_lss_expansion/experimento_h24.h",
        "include/vmar_lss_expansion/mlp_h24.h",
        "tests/banco_h24.c", "scripts/validar_H24_R6.R",
        "src/combinacion_h24.c", "src/experimento_h24.c",
    ]
    missing = [f for f in required if not (dst / f).is_file()]
    if missing:
        raise ValueError("Faltan archivos H24: " + ", ".join(missing))
    for pattern in (r"add_library\s*\(\s*vmar_lss_expansion\b",
                    r"add_executable\s*\(\s*lss_h24_protocol_test\b",
                    r"add_executable\s*\(\s*lss_h24_banco\b"):
        if not re.search(pattern, text):
            raise ValueError("No se reconoce el contrato CMake H24-R6: " + pattern)
    if (dst / "h25").exists() or 'h25/CMakeLists.txt' in text:
        raise ValueError("H25 ya existe; no se sobrescribira")
    sums = dst / "SHA256SUMS"
    integrity_report = "SHA256SUMS ausente; no se verifico el manifiesto.\n"
    if sums.exists():
        check = subprocess.run(["shasum", "-a", "256", "-c", "SHA256SUMS"],
                               cwd=dst, capture_output=True, text=True)
        lines = check.stdout.splitlines()
        failures = [line for line in lines if not line.endswith(": OK")]
        integrity_report = check.stdout + check.stderr
        if check.returncode:
            if failures != ["./CMakeLists.txt: FAILED"] or any(
                    "could not be read" in line or "No such file" in line
                    for line in check.stderr.splitlines()):
                raise ValueError("Fallos adicionales de integridad:\n" + integrity_report)
            digest = hashlib.sha256(cm.read_bytes()).hexdigest()
            expected = [line for line in sums.read_text().splitlines()
                        if line.split()[-1:] in (["./CMakeLists.txt"], ["CMakeLists.txt"])]
            print("CMakeLists.txt difiere del manifiesto.")
            print("Entrada anterior:", expected)
            print("SHA-256 actual:", digest)
            print("Revise el contenido actual de CMake antes de autorizarlo:\n")
            print(text)
            if not sys.stdin.isatty():
                raise ValueError("Se requiere revision interactiva de CMakeLists.txt")
            entered = input("Para aceptar este CMake revisado escriba su SHA-256 completo; Enter cancela: ").strip()
            if entered != digest:
                raise ValueError("CMake no autorizado; no se modifico la biblioteca")
            integrity_report += "\nCMake revisado y autorizado por el usuario. SHA-256 actual: " + digest + "\n"
    else:
        raise ValueError("Falta SHA256SUMS; se requiere revisar la base")
    backup = pathlib.Path(tempfile.mkdtemp(prefix="LSS_H25_respaldo_", dir=root))
    for name in ("CMakeLists.txt", "RELEASE_ID.json", "SHA256SUMS"):
        if (dst / name).exists():
            shutil.copy2(dst / name, backup / name)
    (backup / "INTEGRIDAD_PRE_H25.txt").write_text(integrity_report)
    try:
        shutil.copytree(kit, dst / "h25", ignore=shutil.ignore_patterns("__pycache__", "*.zip"))
        cm.write_text(text + '\n# LSS-H25 additive extension\ninclude("${CMAKE_CURRENT_SOURCE_DIR}/h25/CMakeLists.txt")\n')
    except OSError:
        shutil.copy2(backup / "CMakeLists.txt", cm)
        if (dst / "h25").exists():
            shutil.rmtree(dst / "h25")
        raise
    print("Base H24-R6 reconocida. RELEASE_ID original conservado:", identity)
    print("Instalado en", dst)
    print("Respaldo", backup)
    print("SHA256SUMS anterior requiere regeneracion despues de validar H25.")

if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        sys.exit("STOP: " + str(e))
