import json, math, random, statistics
random.seed(20261209)
# Serie sintetica: choques agrupados. Cada grupo gera excedencias correlacionadas.
n=200000; x=[0.0]*n; i=0
while i<n:
    if random.random()<0.002:
        amp=random.expovariate(1/3.0)+2.0; size=1+int(random.expovariate(1/2.0))
        for k in range(size):
            if i+k<n: x[i+k]=max(x[i+k], amp*(0.85**k)+random.gauss(0,0.05))
        i+=size+random.randint(20,200)
    else:
        x[i]=random.gauss(0,0.5); i+=1
u=2.0; exc=[i for i,v in enumerate(x) if v>u]; m=len(exc)
# Estimador de blocos, varios tamanhos
blocks={}
for b in (50,100,200,500):
    nb=n//b; hit=sum(1 for j in range(nb) if max(x[j*b:(j+1)*b])>u)
    p=1-hit/nb
    blocks[str(b)]=(-math.log(p)/(b*(m/n))) if 0<p<1 else None
# Estimador de intervalos (Ferro e Segers, forma simplificada)
gaps=[exc[i+1]-exc[i] for i in range(m-1)]
theta_int=min(1.0, 2*(sum(gaps)**2)/((m-1)*sum(g*g for g in gaps))) if gaps else None
res={"estudo":"p66_indice_extremal","data":"2026-12-09","n":n,"limiar":u,
"excedencias":m,"theta_blocos":blocks,"theta_intervalos":theta_int,
"pergunta_ia":"Os estimadores recuperam theta menor que 1 e qual vies aparece por tamanho de bloco? Nao invente numeros fora deste JSON."}
print(json.dumps(res,indent=2))
