# Estudos pequenos de simulacao (09/12/2026)

Via segura para pilotos curtos que precisam de interpretacao por IA para avancar.
Producao continua nas maquinas dedicadas. Aqui entram somente estudos pequenos,
deterministicos, sem dado pessoal e sem segredo.

## Tetos de seguranca

- Disparo somente manual, workflow_dispatch. Sem cron.
- Um job por vez, timeout de 10 minutos, sem matrix.
- Um estudo por disparo, escolhido na entrada do workflow.
- Artefato pequeno, retencao de 7 dias.
- Sem loop de retry. Falha vira diagnostico, nao repeticao automatica.
- Nenhum caso de producao, nenhuma matriz grande, nenhuma carga desproporcional.

## Estudos do primeiro lote

1. p66_indice_extremal: estimadores do indice extremal em serie sintetica
   agrupada, com theta conhecido por construcao aproximada.
2. p65_wasserstein: distancia W2 empirica entre amostras Gumbel com
   deslocamento e escala controlados.
3. p68_tmd_cvar: grade pequena de TMD em sistema de 1 grau de liberdade,
   objetivo CVaR95 de pico aproximado por resposta em frequencia.
4. rainflow_fadiga: contagem simplificada de ciclos e sensibilidade do dano
   ao expoente da curva S-N em serie sintetica.

Cada estudo escreve JSON e resumo em Markdown no artefato. A interpretacao
fica com o executor de IAs gratis, com proibicao explicita de inventar numeros.
