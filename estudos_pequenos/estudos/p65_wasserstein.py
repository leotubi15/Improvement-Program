import json, math, random
random.seed(20261209)
def gumbel(mu,beta,n):
    return sorted(mu-beta*math.log(-math.log(random.random())) for _ in range(n))
def w2(a,b):
    return math.sqrt(sum((x-y)**2 for x,y in zip(a,b))/len(a))
n=20000; base=gumbel(0,1,n); cen={}
for nome,mu,beta in [("igual",0,1),("desloca_0.5",0.5,1),("desloca_1",1,1),("escala_1.5",0,1.5),("escala_2",0,2)]:
    cen[nome]={"mu":mu,"beta":beta,"W2":w2(base,gumbel(mu,beta,n))}
res={"estudo":"p65_wasserstein","data":"2026-12-09","n":n,"cenarios":cen,
"pergunta_ia":"W2 cresce de forma coerente com deslocamento e escala? Compare com o deslocamento puro esperado. Nao invente numeros fora deste JSON."}
print(json.dumps(res,indent=2))
