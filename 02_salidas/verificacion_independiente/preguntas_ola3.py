# preguntas_ola3.py: compara, palabra por palabra, el texto de cada pregunta que usa el programa en los cuestionarios individuales de las tres olas.
# El registro pide sacar del modelo una covariable cuya pregunta haya cambiado. Los cuestionarios son públicos y no traen datos de personas.
# Uso, desde la raíz del proyecto:  ~/herramientas/py-ciencia/bin/python 02_salidas/verificacion_independiente/preguntas_ola3.py
import re, difflib, pathlib, pymupdf
V = pathlib.Path('../Vulnerabilidad social, depresión, biomarcadores y mortalidad')
F = {1: V / 'Individual_interview_2015-16.pdf', 2: V / 'Individual_interview_2019-21.pdf', 3: pathlib.Path('auditoria_23-12-2026/fuentes/ELSI_Individual_interview_2023-24.pdf')}
T = {k: '\n'.join(p.get_text() for p in pymupdf.open(f)) for k, f in F.items()}
GRUPOS = {'contacto': ['s1', 's2', 's4', 's5', 's7', 's8', 'e11'], 'sociodemográficas': ['e6', 'e7', 'e9', 'e17', 'e21', 'e22'], 'infancia': ['h1', 'h3', 'h4', 'h5', 'h6', 'h8', 'h9', 'h10', 'h11', 'h12', 'h24'],
          'salud': ['n1', 'n6', 'n7', 'n16', 'n28', 'n35', 'n46', 'n48', 'n50', 'n52', 'n54', 'n55', 'n56', 'n57', 'n58', 'n59', 'n60', 'n61', 'n62'],
          'síntomas y ayuda': ['r1', 'r2', 'r3', 'r4', 'r5', 'r6', 'r7', 'r8', 'r9'], 'función': ['p6', 'p7', 'p8', 'p9', 'p37', 'p40', 'p43', 'p46', 'p49', 'p55']}
TODAS = [v for g in GRUPOS.values() for v in g]
def pregunta(t, v):
    """Texto desde el código de la pregunta hasta la primera opción de respuesta o la pregunta siguiente. Si sale varias veces, la aparición más larga."""
    r = []
    for m in re.finditer(r'(?m)^\s*' + v + r'\s*[.)\-:]?\s+(?=[A-Z“"(])', t, re.I):
        x = t[m.end():m.end() + 900]; x = re.split(r'\(\s*0\s*\)|\(\s*1\s*\)|\|__\||\n\s*[a-z]{1,2}\d{1,2}(?:_\d+)?\s', x)[0]; r.append(re.sub(r'\s+', ' ', x).strip())
    return max(r, key=len) if r else ''
norm = lambda x: re.findall(r"[a-z0-9]+", re.sub(r'read the (options|alternatives)[^.]*\.?|questionnaire brazilian.*?\(elsi-bra[sz]il\)', ' ', x.lower()))
def cambio(a, b):
    a, b = norm(a), norm(b); s = difflib.SequenceMatcher(None, a, b, autojunk=False)
    return s.ratio(), '; '.join(f"«{' '.join(a[i1:i2]) or '∅'}» → «{' '.join(b[j1:j2]) or '∅'}»" for op, i1, i2, j1, j2 in s.get_opcodes() if op != 'equal')
for g, vs in GRUPOS.items():
    print('\n##', g)
    for v in vs:
        q = {k: pregunta(T[k], v) for k in T}
        if not all(q.values()): print(f'{v}: no la encuentro en la ola', [k for k in q if not q[k]]); continue
        r2, c2 = cambio(q[2], q[3]); r1, c1 = cambio(q[1], q[3])
        print(f'{v}: igual en las tres' if not c1 and not c2 else f'{v}: 2 y 3 ' + ('iguales' if not c2 else f'({r2:.2f}) {c2[:420]}') + ' | 1 y 3 ' + ('iguales' if not c1 else f'({r1:.2f}) {c1[:420]}'))
