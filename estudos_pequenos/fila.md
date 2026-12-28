# Fila de estudos pequenos (09/12/2026)

| Estudo | Pergunta para as IAs | Criterio de sucesso | Runner estimado |
|---|---|---|---|
| p66_indice_extremal | Os estimadores recuperam theta menor que 1 e qual vies aparece? | JSON com theta por metodo e erro contra referencia | menos de 1 min |
| p65_wasserstein | W2 cresce de forma coerente com deslocamento e escala? | W2 monotono nos cenarios controlados | menos de 1 min |
| p68_tmd_cvar | O otimo CVaR difere do otimo por variancia na grade? | Grade completa com os dois otimos | menos de 2 min |
| rainflow_fadiga | Quanto o dano muda com o expoente S-N? | Tabela de dano relativo por expoente | menos de 1 min |

Regra: um estudo por disparo manual. Resultado real vai para brief de
interpretacao no executor de IAs gratis, sem inventar numeros.

## Lote 2 - modelos externos fora do GERASINAL (28/12/2026)
| Estudo | Modelo de referencia | Criterio | Runner |
|---|---|---|---|
| moordyn_catenaria | MoorDyn estatico | erro altura <0,1% com 40 segmentos | <1 min |
| raft_flutuante_2gdl | RAFT/OpenFAST linear | periodos naturais + RAO surge/pitch | <1 min |
| jonswap_extremos | JONSWAP + Gumbel | Hs/Tz recuperados, retorno 1..10000 anos | <1 min |
| snap_load_amarracao | snap Pesquisa 19 | amplificacao vs folga monotona | <1 min |
