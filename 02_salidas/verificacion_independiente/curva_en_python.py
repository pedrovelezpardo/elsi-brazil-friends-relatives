"""Rehace en Python la curva de 192 especificaciones y el valor de robustez de H2, desde las bases originales de las olas 1 y 2.

No usa el código en R del proyecto. Las variables se construyen con las definiciones de 03_plan/osf_texto_por_campo (versión 1; las definiciones no cambiaron en la 2). Los modelos son
mínimos cuadrados ponderados con numpy, que dan las mismas estimaciones puntuales que survey. Los intervalos no se recalculan.
Solo escribe agregados. Uso: ~/herramientas/py-ciencia/bin/python -I 02_salidas/verificacion_independiente/curva_en_python.py
"""
import itertools, os
os.environ.setdefault("OMP_NUM_THREADS", "1"); os.environ.setdefault("VECLIB_MAXIMUM_THREADS", "1")
from pathlib import Path
import numpy as np, pandas as pd
RAIZ = Path(__file__).resolve().parents[2]; AQUI = Path(__file__).resolve().parent
NOMBRES = {"peso": "calibrated_weight", "residentes": {1: "ar6", 2: "nresidents"}, "ingreso": "house_income_pc"}

def leer(ola):
    nombre = {k: v[ola] if isinstance(v, dict) else v for k, v in NOMBRES.items()}
    with pd.read_stata(RAIZ / "00_datos_crudos" / f"elsi_ola{ola}.dta", iterator=True) as f: columnas = list(f.variable_labels())
    usar = {f"{l}{i}" for l, n in (("r", 9), ("s", 9)) for i in range(1, n + 1)} | set("e6 e7 e9 e11 e22 h1 h3 h4 h5 h6 h8 h9 h10 h11 h12 h24 n6 n7 n16 n28 n35 n46 n48 n50 n52 n54 n55 n56 n57 n58 n59 n60 n61 n62 p6 p7 p8 p9 p37 p40 p43 p46 p49 p55 age sex region area".split()) | set(nombre.values())
    d = pd.read_stata(RAIZ / "00_datos_crudos" / f"elsi_ola{ola}.dta", convert_categoricals=False, columns=[c for c in columnas if c.lower() in usar]); d.columns = [c.lower() for c in d.columns]
    for comun, propio in nombre.items(): d[comun] = d[propio]
    return d.apply(pd.to_numeric, errors="coerce").astype(float)

def recodificar(x, uno, cero):
    """1 si el código está en `uno`, 0 si está en `cero` y faltante en otro caso."""
    return pd.Series(np.where(x.isin(uno), 1.0, np.where(x.isin(cero), 0.0, np.nan)), index=x.index)

def alguna(columnas):
    """1 si hay alguna, 0 si no hay ninguna entre las que contestó y faltante solo si faltan todas."""
    return pd.concat(columnas, axis=1).max(axis=1, skipna=True)

def vinculo(tiene, frecuencias, corte):
    """2 = contacto al menos con esa frecuencia, 1 = lo tiene y lo ve menos, 0 = no lo tiene."""
    f = pd.concat(frecuencias, axis=1); contacto = ((f >= 1) & (f <= corte)).any(axis=1); completas = f.isin(range(1, 7)).all(axis=1)
    return pd.Series(np.select([tiene == 0, (tiene == 1) & contacto, (tiene == 1) & completas], [0.0, 2.0, 1.0], np.nan), index=tiene.index)

def construir(d, ola):
    s = pd.DataFrame({"peso": d.peso, "propia": d.r1 != 1}); si_no = lambda v: recodificar(d[v], [1], [0]); no_si = lambda v: recodificar(d[v], [0], [1])
    items = pd.concat([si_no(v) for v in ("r2", "r3", "r4", "r8", "r9")] + [no_si("r5"), no_si("r7")], axis=1); s["sint7"] = items.sum(axis=1, skipna=False); s["cesd8"] = s.sint7 + si_no("r6")
    dificultad = lambda v: recodificar(d[v], [2, 3, 4], [1]) if ola == 1 else si_no(v)
    s["lim"] = alguna([dificultad(f"p{i}") for i in (6, 7, 8, 9, 37, 40, 43, 46, 49, 55)]); s["dx"] = si_no("n59"); s["ambos_vinculos"] = (d.s7 == 1) & (d.s4 == 1); s["solo"] = (d.residentes == 1).astype(float)
    hijos = d.e11.where(d.e11 != 99); en_casa = (d.s1 == 0) & (hijos >= 1); incoherente = en_casa & (s.solo == 1)
    for canal, corte in itertools.product("pc", (2, 3, 5)):
        k = f"{canal}{corte}"; am, fa, hi = (vinculo(d[t], [d[a]] if canal == "p" else [d[a], d[b]], corte) for t, a, b in (("s7", "s8", "s9"), ("s4", "s5", "s6"), ("s1", "s2", "s3")))
        falta = am.isna() | fa.isna(); s["amno_" + k] = (am != 2).astype(float).mask(falta); s["fano_" + k] = (fa != 2).astype(float).mask(falta)
        s["hij_" + k] = pd.Series(np.select([hijos == 0, (d.s1 == 0) & hijos.isna(), en_casa, hi == 2, hi == 1], [3.0, np.nan, 2.0, 0.0, 1.0], np.nan), index=d.index).mask(incoherente)
    # Edad: curva cúbica restringida con nudos en 50, 57, 64, 72 y 90, el mismo espacio que la spline natural del texto
    t = [50, 57, 64, 72, 90]; c = lambda k: np.clip(d.age - k, 0, None) ** 3; s["ed0"] = d.age
    for j in range(3): s[f"ed{j + 1}"] = (c(t[j]) - c(t[3]) * (t[4] - t[j]) / (t[4] - t[3]) + c(t[4]) * (t[3] - t[j]) / (t[4] - t[3])) / 1600
    s["mujer"] = (d.sex == 0).astype(float); s["rural"] = (d.area == 2).astype(float); s["raza"] = d.e9.map({1: 0, 2: 1, 3: 2, 4: 3, 5: 3}); s["region"] = d.region; s["civil"] = d.e7.where(d.e7.isin([1, 2, 3, 4])); s["educ"] = pd.cut(d.e22, [0, 1, 5, 9, 13, 18], labels=False)
    s["ingreso"] = np.log1p(d.ingreso.where(d.ingreso >= 0)); s["rur_inf"] = si_no("e6"); h4 = d.h4.where(~d.h4.isin([888, 999] if ola == 1 else [88, 99])); por_cuarto = (h4 + 1) / d.h3.where(d.h3.isin(range(1, 6)))
    libros = pd.Series(np.select([d.h8 == 0, (d.h8 == 1) & (d.h9 == 1), (d.h8 == 1) & d.h9.isin([2, 3, 4])], [1.0, 1.0, 0.0], np.nan), index=d.index)
    I = pd.concat([no_si("h1"), (por_cuarto > 3).astype(float).where(por_cuarto.notna()), recodificar(d.h5, [0, 2], [1]), no_si("h6"), libros, recodificar(d.h10, [3, 4], [1, 2]), recodificar(d.h11, [3, 4], [1, 2]), recodificar(d.h12, [1], [0, 2]), si_no("h24")], axis=1); s["inf"] = I.sum(axis=1).where(I.notna().sum(axis=1) >= 6)
    e = lambda v: recodificar(d[v], [1], [0, 2]); E = pd.concat([e("n28"), e("n35"), alguna([e("n46"), e("n48"), e("n50")]), e("n52"), alguna([e("n54"), e("n55")])] + [e(v) for v in ("n56", "n57", "n58", "n60", "n61", "n62")], axis=1); s["enf"] = E.sum(axis=1).clip(upper=3).where(E.notna().sum(axis=1) >= 9)
    mala = lambda v: recodificar(d[v], [4, 5], [1, 2, 3]); s["vista"] = alguna([mala("n6"), mala("n7")]); s["oido"] = mala("n16"); return s

CATEGORICAS = ["raza", "region", "civil", "educ", "enf"]; BASE = ["ed0", "ed1", "ed2", "ed3", "mujer", "raza", "region", "rural", "educ", "ingreso", "civil", "solo", "inf", "rur_inf"]; SALUD = ["lim", "enf", "vista", "oido"]
def matriz(z, variables, contacto):
    X = [np.ones(len(z))]
    for v in variables + ["hij_" + contacto]: X += [(z[v] == n).to_numpy(float) for n in sorted(z[v].unique())[1:]] if v in CATEGORICAS or v.startswith("hij_") else [z[v].to_numpy(float)]
    return X
def ajuste(X, y, w):
    r = np.sqrt(w); X = np.column_stack(X); b, _, rango, _ = np.linalg.lstsq(X * r[:, None], y * r, rcond=None); assert rango == X.shape[1], "matriz sin rango completo"; return b, X, r

filas, robustez = [], []
for ola in (1, 2):
    s = construir(leer(ola), ola); de = {}
    for y in ("sint7", "cesd8"): k = s.propia & s[y].notna(); m = np.average(s[y][k], weights=s.peso[k]); de[y] = np.sqrt(np.average((s[y][k] - m) ** 2, weights=s.peso[k]))
    POB = {"todas": s.propia, "sin limitación": s.propia & (s.lim == 0), "sin dx de depresión": s.propia & (s.dx == 0), "con ambos vínculos": s.propia & s.ambos_vinculos}
    for contacto, ajusta, pob, y, modelo in itertools.product(("p2", "p3", "p5", "c2", "c3", "c5"), ("base", "base y salud"), POB, ("sint7", "cesd8"), ("cuatro grupos", "aditivo")):
        v = BASE + ([x for x in SALUD if not (x == "lim" and pob == "sin limitación")] if ajusta == "base y salud" else []); z = s[POB[pob]].dropna(subset=v + [y, "amno_" + contacto, "fano_" + contacto, "hij_" + contacto]); a, f = z["amno_" + contacto].to_numpy(), z["fano_" + contacto].to_numpy()
        x = [(1 - a) * f, a * (1 - f), a * f] if modelo == "cuatro grupos" else [f, a]                         # solo amigos, solo familiares, ninguno; o los dos por separado
        b, X, r = ajuste(x + matriz(z, v, contacto), z[y].to_numpy(), z.peso.to_numpy()); filas.append((ola, contacto, ajusta, pob, y, modelo, (b[1] - b[0]) / de[y], len(z)))
        if (contacto, ajusta, pob, y, modelo) == ("p3", "base y salud", "todas", "sint7", "cuatro grupos"):   # valor de robustez de Cinelli y Hazlett (2020), con la t clásica de ver solo a familiares frente a ver solo a amigos
            x = [a * (1 - f), (1 - a) * (1 - f), a * f]; b, X, r = ajuste(x + matriz(z, v, contacto), z[y].to_numpy(), z.peso.to_numpy()); W = X * r[:, None]; e = z[y].to_numpy() * r - W @ b; gl = len(e) - X.shape[1]; t = b[0] / np.sqrt(e @ e / gl * np.linalg.inv(W.T @ W)[0, 0]); f2 = t * t / gl; robustez.append((ola, (np.sqrt(f2 * f2 + 4 * f2) - f2) / 2))
P = pd.DataFrame(filas, columns=["ola", "contacto", "ajuste", "poblacion", "desenlace", "modelo", "est", "n"]); claves = list(P.columns[:6])
R = pd.read_csv(RAIZ / "02_salidas/tablas/curva_olas_1_2.csv").merge(P, on=claves, suffixes=("", "_python"), validate="one_to_one"); assert len(R) == 384; R["diferencia"] = R.est - R.est_python; R.to_csv(AQUI / "curva_en_python.csv", index=False)
RV = pd.read_csv(RAIZ / "02_salidas/tablas/robustez_h2_olas_1_2.csv").query("factor == 'valor de robustez'").set_index("ola").rv
for ola, x in R.groupby("ola"):
    p = (x.contacto == "p3") & (x.ajuste == "base y salud") & (x.poblacion == "todas") & (x.desenlace == "sint7") & (x.modelo == "cuatro grupos"); rv = dict(robustez)[ola]
    print(f"Ola {ola}: diferencia máxima en 192 estimaciones {x.diferencia.abs().max():.1e} DE | n distintos en {(x.n != x.n_python).sum()} | puesto {int(x.est_python.rank()[p].iloc[0])} (proyecto {int(x.est.rank()[p].iloc[0])}) | mediana {x.est_python.median():.3f} (proyecto {x.est.median():.3f}) | principal {x.est_python[p].iloc[0]:.3f} DE | robustez {100 * rv:.2f} % (proyecto {100 * RV[ola]:.2f} %)")
