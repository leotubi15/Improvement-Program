# GERASINAL no GitHub Actions

## Arquivos obrigatorios

Coloque na raiz do repositorio:

- `gerasinal.f`
- `RUNFILE.SIN`
- os arquivos `.DAT` mencionados nas duas primeiras linhas de `RUNFILE.SIN`
- `ANEST.DAT`, quando a analise estrutural for executada
- `1GL.TXT`, quando a rotina `UMGL` for utilizada

O workflow esta em `.github/workflows/fortran.yml`.

## Alteracoes de portabilidade

- Removido `USE MSIMSL`.
- `RNSET` e `DRNUN` foram substituidas por wrappers baseados em `RANDOM_SEED` e `RANDOM_NUMBER`.
- Removido `USE MSFLIB`.
- A rotina grafica QuickWin `PLOTAR` foi substituida por uma rotina sem interface grafica, adequada ao runner Linux sem tela.
- Chamadas de `SETVIDEOMODE` foram neutralizadas.
- Arquivos de saida `DESLOCAMENTO.SAI` e `ESFORCOS_INTERNOS.SAI` podem ser criados em uma execucao nova.

## Como executar

1. Crie um repositorio no GitHub.
2. Envie todo o conteudo deste pacote para a raiz do repositorio.
3. Inclua os arquivos de entrada listados acima.
4. Abra **Actions** e execute **Build and run GERASINAL**, ou faca um novo commit.
5. Baixe o artefato `gerasinal-results` ao final.

## Observacao importante

O programa depende dos dados de entrada para concluir a simulacao. O workflow compila o fonte e interrompe a etapa de execucao com uma mensagem clara caso `RUNFILE.SIN` nao esteja presente.
