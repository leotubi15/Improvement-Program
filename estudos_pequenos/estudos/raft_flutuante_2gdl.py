"""Benchmark sintetico fora do GERASINAL: plataforma flutuante linearizada
2 GDL (surge-pitch acoplados, espirito RAFT/OpenFAST linear) - varredura RAO
e periodos naturais. Parametros genericos, sem dado de projeto."""
import json, math, cmath

M = [[1.2e7, 3.0e7], [3.0e7, 8.0e9]]      # massa + massa adicionada (generico)
K = [[4.0e5, -2.0e6], [-2.0e6, 6.0e8]]    # amarracao + hidrostatica
C = [[2.0e5, 0.0], [0.0, 4.0e7]]          # amortecimento linearizado
F = [1.0e6, 2.0e7]                        # excitacao por metro de onda

def solve2(A, b):
    det = A[0][0] * A[1][1] - A[0][1] * A[1][0]
    return [(b[0] * A[1][1] - b[1] * A[0][1]) / det,
            (A[0][0] * b[1] - A[1][0] * b[0]) / det]

# periodos naturais: autovalores de M^-1 K (2x2 analitico)
MinvK = [[0, 0], [0, 0]]
detM = M[0][0] * M[1][1] - M[0][1] * M[1][0]
Minv = [[M[1][1] / detM, -M[0][1] / detM], [-M[1][0] / detM, M[0][0] / detM]]
for i in range(2):
    for j in range(2):
        MinvK[i][j] = sum(Minv[i][k] * K[k][j] for k in range(2))
tr = MinvK[0][0] + MinvK[1][1]
det = MinvK[0][0] * MinvK[1][1] - MinvK[0][1] * MinvK[1][0]
disc = math.sqrt(max(tr * tr / 4 - det, 0.0))
w2 = sorted([tr / 2 - disc, tr / 2 + disc])
periodos = [2 * math.pi / math.sqrt(v) for v in w2]

rao = []
for T in (5, 8, 10, 12, 15, 20, 30, 60, 100):
    w = 2 * math.pi / T
    A = [[K[i][j] - w * w * M[i][j] + 1j * w * C[i][j] for j in range(2)] for i in range(2)]
    x = solve2(A, [complex(F[0]), complex(F[1])])
    rao.append({"T_s": T, "surge_m_por_m": abs(x[0]), "pitch_rad_por_m": abs(x[1])})
print(json.dumps({"estudo": "raft_flutuante_2gdl", "periodos_naturais_s": periodos,
                  "rao": rao, "nota": "linearizado generico; nao substitui OpenFAST/RAFT"},
                 indent=2))
