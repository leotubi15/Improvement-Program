import json, math, random
random.seed(20261209)
# Serie sintetica de tensao, extracao de reversoes e contagem simplificada
# de pares faixa-contagem por metodo de reservatorio reduzido.
x=[]; v=0.0
for i in range(50000):
    v=0.92*v+random.gauss(0,1)+0.6*math.sin(i/37.0); x.append(v)
rev=[]
for i in range(1,len(x)-1):
    if (x[i]-x[i-1])*(x[i+1]-x[i])<0: rev.append(x[i])
ranges=[abs(rev[i+1]-rev[i]) for i in range(len(rev)-1)]
dano={}
for m in (3,4,5):
    dano[str(m)]=sum((r/10.0)**m for r in ranges)
base=dano["3"]
res={"estudo":"rainflow_fadiga","data":"2026-12-09","pontos":len(x),
"reversoes":len(rev),"faixa_max":max(ranges),"dano_relativo":{k:v/base for k,v in dano.items()},
"pergunta_ia":"Quanto o dano relativo muda com o expoente S-N e que limitacao a contagem simplificada impoe? Nao invente numeros fora deste JSON."}
print(json.dumps(res,indent=2))
