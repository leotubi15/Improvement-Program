import json, math, random, statistics
random.seed(20261209)
# SDOF wn=1, zeta=0.01. TMD massa 2 por cento. Resposta RMS por integracao
# numerica simples da FRF com espectro branco limitado, e CVaR de pico
# aproximado por fator de pico aleatorio lognormal por cenario de mar.
def rms(mu_ratio,zeta_t):
    m=0.02; w_t=mu_ratio; s=0.0; dw=0.002; w=0.05
    while w<3.0:
        # FRF aproximada do sistema acoplado, forma reduzida documentada
        den=(1-w*w)**2+(2*0.01*w)**2
        tmd=1.0/(1.0+m*((w_t*w_t)/( (w_t*w_t-w*w)**2+(2*zeta_t*w_t*w)**2+1e-12)))
        s+=tmd/den*dw; w+=dw
    return math.sqrt(s)
grid=[]
for fr in [0.90,0.95,0.98,1.00,1.02,1.05]:
    for zt in [0.02,0.05,0.10,0.15]:
        r=rms(fr,zt)
        peaks=sorted(r*math.exp(random.gauss(0.9,0.35)) for _ in range(4000))
        cvar=statistics.mean(peaks[int(0.95*len(peaks)):])
        grid.append({"freq_ratio":fr,"zeta_tmd":zt,"rms":r,"cvar95_pico":cvar})
res={"estudo":"p68_tmd_cvar","data":"2026-12-09","grade":grid,
"otimo_rms":min(grid,key=lambda d:d["rms"]),
"otimo_cvar":min(grid,key=lambda d:d["cvar95_pico"]),
"pergunta_ia":"O otimo CVaR difere do otimo por RMS nesta grade reduzida e o que falta para levar ao modelo completo? Nao invente numeros fora deste JSON."}
print(json.dumps(res,indent=2))
