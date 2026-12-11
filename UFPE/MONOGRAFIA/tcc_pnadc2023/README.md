# TCC — Insegurança Alimentar e Desempenho Econômico (PNAD Contínua 2023)

Projeto da Proposta A: base única, PNAD Contínua 2023, módulo de Segurança
Alimentar, com recorte na população de baixa renda.

## Por onde começar

```
1. Edite R/config.R          — é o único arquivo que precisa de edição
2. Rscript testes/teste_recuperacao.R   — confirma que o código está sadio
3. Rscript scripts/01_download.R        — baixa os microdados (uma vez só)
4. Rscript scripts/02_preparar.R
5. Rscript scripts/03_descritivas.R     — PARE AQUI e valide contra o IBGE
6. Rscript scripts/04_etapa1_logit.R
7. Rscript scripts/05_etapa2_trabalho.R
```

O passo 5 não é formalidade. Compare a prevalência da EBIA com as tabelas
publicadas do IBGE (rodando uma vez com `TCC_RECORTE=todos`). Se não bater,
algum nome de variável em `config.R` está errado — e um nome errado que por
acaso exista na base produz número sem erro nenhum.

## Estrutura

```
R/config.R      parâmetros e nomes de variáveis — o que você edita
R/utils.R       agregação domiciliar, recorte, desenho amostral, validação
scripts/01      download da PNADC 2023
scripts/02      base domiciliar (Etapa 1) + base de adultos (Etapa 2)
scripts/03      descritivas e diagnóstico
scripts/04      Etapa 1 — logit multinomial
scripts/05      Etapa 2 — inserção no mercado de trabalho
testes/         base sintética e verificação do código
```

## As duas etapas

**Etapa 1** estima um logit multinomial dos determinantes da insegurança
alimentar, com segurança alimentar como categoria de referência. Unidade:
domicílio. Fala da direção renda → insegurança alimentar.

**Etapa 2** estima a associação entre o nível da EBIA do domicílio e três
desfechos individuais: participação na força de trabalho, informalidade e
horas trabalhadas. Unidade: pessoa, com a EBIA do domicílio anexada. Fala da
direção insegurança alimentar → desempenho econômico.

As unidades são diferentes de propósito: a EBIA é medida por domicílio, mas
ocupação e horas são individuais.

## Testes

```
Rscript testes/teste_recuperacao.R
```

Gera uma base falsa com a forma da PNADC — mesmos nomes de variável, mesma
estrutura estrato > UPA > domicílio > pessoa — a partir de um processo gerador
com sinais conhecidos, roda o pipeline e verifica se os modelos recuperam
esses sinais. É o que distingue "o código roda" de "o código está certo".

Rode depois de qualquer alteração nos scripts, e antes de tocar em dado real.

```
Rscript testes/rodar_pipeline_teste.R
```

Roda os quatro scripts de ponta a ponta sobre a base sintética, útil para ver
a saída completa sem esperar o download.

## O desenho amostral

A PNADC é amostra complexa: estratificada e conglomerada. Os scripts usam
`survey::svydesign` com estrato, UPA e peso.

Para o multinomial, o caminho correto é `svyVGAM::svy_vglm`, que trata o
desenho completo — é o resultado principal da monografia. Como verificação
independente, o script 04 sempre estima também logits binários via `svyglm`,
um por nível de insegurança alimentar contra a referência. Se os dois
divergirem muito, há erro em algum deles.

O script 04 reporta o efeito do desenho. Vale citar esse número na
monografia: ele mostra, em um parágrafo, o tamanho do erro que a inferência
ingênua cometeria.

## Variáveis de ambiente

```
TCC_RECORTE=um_sm Rscript scripts/02_preparar.R
```

Permite rodar outro recorte de baixa renda sem editar `config.R` — útil para
os testes de robustez. Existe porque os scripts dão `source` em `config.R`,
então um valor atribuído na sessão seria sobrescrito silenciosamente.

`TCC_VAR_RENDA_OUTRAS` faz o mesmo para a variável de rendimento de
programas sociais.

## O que precisa ser declarado na monografia

1. **Identificação.** Os resultados são associações condicionais em corte
   transversal. A renda determina a insegurança alimentar ao mesmo tempo em
   que a inserção no trabalho determina a renda; um corte transversal não
   separa as duas direções. A Etapa 2 mostra perfis distintos por nível de
   insegurança alimentar, não efeito causal.
2. **O recorte comprime o gradiente de renda.** Restringir a amostra a
   domicílios de baixa renda corta a variação da própria variável de
   interesse, então o coeficiente de renda sai menor em magnitude do que
   sairia na amostra completa. É consequência do recorte, não erro.
3. **Rendimento não declarado entra como zero** na soma domiciliar, o que
   torna "não declarou" e "não tem" indistinguíveis. O script 03 reporta o
   tamanho disso.
4. **A definição de informalidade é uma escolha**, não um dado. A usada aqui
   — empregado sem carteira, conta própria e trabalhador familiar auxiliar —
   é a mais comum, e precisa ser justificada.
5. **Se a PNADC 2023 não identificar rendimento de programas sociais**
   separadamente, essa variável sai dos modelos e a ausência precisa ser
   dita, não omitida.

## Aviso sobre nomes de variável

Todo nome marcado `CONFERIR` em `config.R` é hipótese, inclusive `SD17001`.
Confirme cada um no dicionário oficial do suplemento antes de confiar em
qualquer resultado. Este é o ponto mais frágil do projeto.
