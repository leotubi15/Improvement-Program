"""Benchmark sintetico fora do GERASINAL: espectro JONSWAP, momentos,
recuperacao de Hs/Tz e niveis de retorno Gumbel 1..10000 anos a partir de
maximos anuais sinteticos com semente fixa."""
import json, math, random

def jonswap(f, Hs=7.0, Tp=12.0, gamma=3.3):
    fp = 1.0 / Tp
    sigma = 0.07 if f <= fp else 0.09
    alpha = 0.076  # normalizacao aproximada; Hs recuperado por m0 abaixo
    S = alpha * 9.81**2 / (2 * math.pi)**4 / f**5 * math.exp(-1.25 * (fp / f)**4)
    S *= gamma ** math.exp(-((f - fp) ** 2) / (2 * sigma**2 * fp**2))
    return S

fs = [0.02 + i * 0.002 for i in range(400)]
S = [jonswap(f) for f in fs]
df = fs[1] - fs[0]
# normaliza para m0 = (Hs/4)^2 exato (Hs alvo 7 m)
m0_bruto = sum(S) * df
S = [s * (7.0 / 4) ** 2 / m0_bruto for s in S]
m = [sum((f ** k) * s for f, s in zip(fs, S)) * df for k in (0, 2)]
Hs_rec = 4 * math.sqrt(m[0])
Tz_rec = math.sqrt(m[0] / m[1])

random.seed(42)
mu, beta = 8.0, 1.1  # Gumbel sintetico dos maximos anuais de Hs
maximos = [mu - beta * math.log(-math.log(random.random())) for _ in range(2000)]
media = sum(maximos) / len(maximos)
var = sum((x - media) ** 2 for x in maximos) / len(maximos)
beta_est = math.sqrt(6 * var) / math.pi
mu_est = media - 0.5772156649 * beta_est
retorno = {"1": mu_est}  # nivel de 1 ano ~ moda do maximo anual
retorno.update({str(T): mu_est - beta_est * math.log(-math.log(1 - 1 / T))
                for T in (10, 100, 1000, 10000)})
print(json.dumps({"estudo": "jonswap_extremos", "Hs_espectro_m": Hs_rec,
                  "Tz_espectro_s": Tz_rec, "gumbel_mu_est": mu_est,
                  "gumbel_beta_est": beta_est, "niveis_retorno_Hs_m": retorno,
                  "nota": "sintetico semente 42; metodo, nao valor de projeto"},
                 indent=2))
