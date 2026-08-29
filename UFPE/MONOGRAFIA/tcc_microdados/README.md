# Projeto de Microdados — TCC: Insegurança Alimentar e Desempenho Econômico

## Estrutura

```
tcc_microdados/
├── scripts/
│   ├── 00_setup.R                      # instala e carrega pacotes
│   ├── 01_download_pnad_legada.R       # PNAD 2004, 2009, 2013 (EBIA)
│   ├── 02_download_pof.R               # POF 2017-2018 (EBIA)
│   ├── 03_download_pnadc_2023.R        # PNAD Contínua 2023 (EBIA)
│   ├── 04_harmonizar_variaveis.R       # padroniza variáveis entre anos/pesquisas
│   ├── 05_logit_multinomial.R          # Etapa 1: determinantes da IA (por ano)
│   ├── 06_construir_painel_sintetico.R # monta o painel sintético (coorte x ano)
│   └── 07_modelo_painel.R              # Etapa 2: regressões em painel (retroalimentação)
├── dados_brutos/       # onde os microdados baixados ficam
├── dados_tratados/     # bases já harmonizadas (.rds)
└── resultados/         # tabelas e saídas dos modelos
```

## Ordem de execução

Rode os scripts na ordem numérica. Cada um salva sua saída em `dados_tratados/`
para o próximo script carregar — não precisa manter tudo na memória de uma vez
(os arquivos de microdados são grandes).

## Pontos que exigem sua conferência manual

Marquei com `# CONFERIR` todo trecho em que o nome exato de uma variável
pode variar e eu não tenho 100% de certeza do código atual:

1. **PNAD 2004/2009/2013**: a pesquisa "legada" não tem um dicionário unificado
   entre edições — os nomes de variável (renda, escolaridade, raça) mudam a
   cada ano. Confirme em:
   https://www.ibge.gov.br/estatisticas/sociais/trabalho/9127-pesquisa-nacional-por-amostra-de-domicilios.html
   (baixe o "Dicionário de variáveis" de cada ano específico).

2. **PNAD Contínua 2023 — módulo de Segurança Alimentar**: a variável derivada
   de classificação EBIA é `SD17001` (confirmado). Mas o número do "topic"
   (módulo trimestral) usado no `get_pnadc()` para acessar esse suplemento
   precisa ser conferido na documentação atual do pacote `PNADcIBGE`, pois o
   IBGE já teve problemas de disponibilização dessa variável derivada em 2024
   (ver nota do IBGE sobre isso).

3. **POF 2017-2018**: a POF não usa o pacote `PNADcIBGE`. É baixada
   separadamente do FTP do IBGE e lida com dicionário próprio (posições
   fixas). Estruturei o script, mas os nomes de variável precisam ser
   conferidos no dicionário da POF 2017-2018.

## Por que painel sintético (e não painel verdadeiro)

Como já está no pré-projeto: a EBIA não acompanha os mesmos domicílios ao
longo do tempo (PNAD/PNADC não é longitudinal nesse sentido). O painel
sintético agrupa **coortes** (ex.: UF x faixa etária x sexo do responsável)
e acompanha a média dessas coortes ano a ano — é a alternativa padrão na
literatura quando não há painel verdadeiro disponível.
