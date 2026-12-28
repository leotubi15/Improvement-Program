"""Benchmark sintetico fora do GERASINAL: catenaria analitica (referencia
tipo MoorDyn estatico) vs linha discretizada em segmentos (lumped mass).
Convergencia do erro de tracao de topo com numero de segmentos."""
import json, math

def catenaria_analitica(L=800.0, w=1200.0, H=2.0e5):
    # linha suspensa, topo fixo, fundo livre de contato: forma classica
    a = H / w
    x = a * math.asinh(L / a) if False else None
    # parametrizacao: s de 0..L, T(s)=sqrt(H^2+(w*s)^2)
    T_topo = math.hypot(H, w * L)
    alcance = a * math.asinh(w * L / H)
    altura = (T_topo - H) / w
    return {"tracao_topo_N": T_topo, "alcance_m": alcance, "altura_m": altura}

def discretizada(n, L=800.0, w=1200.0, H=2.0e5):
    ds = L / n
    x = z = 0.0
    for i in range(n):
        s_mid = (i + 0.5) * ds
        T = math.hypot(H, w * s_mid)
        x += ds * H / T
        z += ds * (w * s_mid) / T
    return {"n_segmentos": n, "alcance_m": x, "altura_m": z}

ref = catenaria_analitica()
linhas = []
for n in (5, 10, 20, 40, 80, 160):
    d = discretizada(n)
    d["erro_alcance_pct"] = 100 * abs(d["alcance_m"] - ref["alcance_m"]) / ref["alcance_m"]
    d["erro_altura_pct"] = 100 * abs(d["altura_m"] - ref["altura_m"]) / ref["altura_m"]
    linhas.append(d)
print(json.dumps({"estudo": "moordyn_catenaria", "referencia_analitica": ref,
                  "convergencia": linhas,
                  "nota": "sintetico, sem dado de projeto; referencia para discretizacao tipo MoorDyn"},
                 indent=2))
