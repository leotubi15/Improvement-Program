"""Benchmark sintetico fora do GERASINAL (Pesquisa 19): snap load em linha
de amarracao - oscilador 1 GDL com rigidez bilinear (folga) sob excitacao
harmonica; fator de amplificacao dinamica vs folga. Parametros genericos."""
import json, math

def simula(folga, T_exc=12.0, dur=240.0, dt=0.01):
    m, k, c = 5.0e4, 8.0e5, 3.0e4
    F0 = 4.0e5
    x = v = 0.0
    t_max = 0.0
    n = int(dur / dt)
    for i in range(n):
        t = i * dt
        F = F0 * math.sin(2 * math.pi * t / T_exc)
        # rigidez so atua apos vencer a folga (linha frouxa -> snap)
        ext = x - folga if x > folga else (x + folga if x < -folga else 0.0)
        a = (F - k * ext - c * v) / m
        v += a * dt
        x += v * dt
        if t > dur / 2:
            t_max = max(t_max, abs(k * ext))
    return t_max

base = simula(0.0)
linhas = []
for folga in (0.0, 0.1, 0.25, 0.5, 1.0):
    tmax = simula(folga)
    linhas.append({"folga_m": folga, "tracao_max_N": tmax,
                   "amplificacao_vs_sem_folga": tmax / base})
print(json.dumps({"estudo": "snap_load_amarracao", "casos": linhas,
                  "nota": "1 GDL generico; triagem de snap, nao substitui MoorDyn"},
                 indent=2))
