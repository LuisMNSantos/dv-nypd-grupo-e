# Visualização de Dados 2026/27 — Projeto NYPD (Grupo E)

Projeto da UC de **Visualização de Dados** (M:DS, FCUP, 2026/27). Usa os dados de queixas da polícia de Nova Iorque (**NYPD Complaint Data**) para produzir visualizações que ajudem o **Mayor de Nova Iorque e o chefe da NYPD** a reduzir o número de incidentes e a tornar a cidade mais segura.

> O público-alvo tem pouco tempo e não é da área de ciência de dados. Cada figura deve mostrar **um padrão** e a **decisão que esse padrão suporta** (onde e quando reforçar patrulhas, que tipos de local precisam de prevenção, que infrações estão a crescer e onde).

## Regras importantes

- Tudo em **R**, com as ferramentas da UC: `ggplot2`, `dplyr`, `plotly` e `Shiny`.
- O projeto cresce por fases: exploração (ggplot2) → hipóteses → interação (plotly) → dashboard (Shiny).
- **Não** usar código de outros grupos. Citar todas as fontes externas.
- **IA generativa**: só para (1) melhorar texto escrito pelo grupo, (2) melhorar ou corrigir o código de uma figura já feita pelo grupo e (3) manipulação de dados (dplyr/tidyr). **Não** pode criar figuras de raiz, explorar o dataset, formular perguntas ou hipóteses, nem interpretar resultados. O uso tem de ser declarado todas as semanas no *progress check*.
- Todas as legendas das figuras citam a fonte: *"Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to June 2026)"*.

## Calendário e entregas

Todas as sextas-feiras até às **23:30** (23:30–23:59 conta como atraso; depois não é aceite): **ZIP da pasta do projeto** (cumulativo, **sem o ficheiro de dados**) + **progress check** no Moodle.

| Semana | Prazo (sexta) | Entrega |
|---|---|---|
| 1 | 30 out | ZIP 1 |
| 2 | 6 nov | **C1 — Perguntas e exploração**: perguntas de investigação, exploração em ggplot2 (scripts + figuras) e proposta **PPA** (PDF, máx. 4 páginas) |
| 3 | 13 nov | ZIP 3 |
| 4 | 20 nov | **C2 — Hipóteses**: cada hipótese com a figura que a suporta ou refuta; hipóteses descartadas e porquê |
| 5 | 27 nov | **C3 — Interação**: figuras interativas em `plotly`, cada uma com uma frase sobre o que a interação acrescenta |
| 6 | 4 dez | ZIP 6 |
| 7 | 11 dez | **C4 — Dashboard e artigo**: app Shiny, artigo **PD** (formato IEEE, máx. 6 páginas, PDF), slides/screenshots e todo o código |
| — | **14 dez** | **Apresentação final**: 12 min (com demo ao vivo do Shiny) + 5 min de discussão. O limite é estrito. |

**Avaliação (60 % da nota da UC):** PPA 10 pts · Artigo PD 25 pts · Apresentação 25 pts.

Os nomes das figuras devem manter-se de semana para semana (uma figura melhorada mantém o nome; só figuras novas têm nomes novos).

## Os dados

Ficheiro `data/nypd_2020_2026.rds` (não está no repositório; descarregar do Moodle e colocar em `data/`).

- **3 386 974 queixas × 39 colunas**, reportadas entre 1 jan 2020 e 30 jun 2026 (uma linha = uma queixa).
- Fonte: NYC Open Data, *NYPD Complaint Data Historic* (qgea-i56i) e *Current YTD* (5uac-w243).
- Colunas por tema:
  - **Quando**: `reported_on`, `occurred_on`, `occurred_at`, `hour`, `wday`, `report_year`, `old_occurrence` (colunas derivadas, a usar em vez das de texto)
  - **Onde**: `boro_nm`, `addr_pct_cd`, `patrol_boro`, `latitude`/`longitude`, `prem_typ_desc` (tipo de local), `loc_of_occur_desc`, `parks_nm`, `station_name`, …
  - **O quê**: `law_cat_cd` (felony/misdemeanor/violation), `ofns_desc`, `pd_desc`, `crm_atpt_cptd_cd`, `juris_desc`
  - **Quem**: `susp_*` e `vic_*` (idade, raça, sexo)

Cuidados (ver o dicionário de dados e o feedback do C1):

- Valores em falta aparecem como `NA` **e** como o texto literal `"(null)"` ou `UNKNOWN` — contar os dois.
- 2026 está incompleto (só até junho): para análises sazonais usar só anos completos (2020–2025).
- `old_occurrence == TRUE` (16 630 linhas) mistura participações tardias com datas impossíveis.
- Horas redondas (`00:00`, `12:00`) podem ser horas desconhecidas.
- Em `vic_sex`, `D` = empresa/organização e `E` = Estado de Nova Iorque (não são pessoas).
- A raça é a registada pela polícia, não autoidentificação.
- São contagens de queixas, não taxas: sem dados de população não se fala de risco.

Leitura:

```r
library(dplyr)
nypd <- as.data.frame(readRDS("data/nypd_2020_2026.rds"))
nrow(nypd)  # deve dar 3386974
```

## Estado atual do projeto

### Checkpoint 1 (PPA) — 11/55

A proposta explorava quatro tipos de local (ruas, residências, lojas *chain store*, espaços públicos), mas **não tinha hipóteses**. Pontos principais do feedback (ver `docs/feedback/checkpoint1/`):

- Faltavam hipóteses, transformações dos dados descritas e o que o Mayor/NYPD poderiam fazer.
- Figuras 3 e 4 não foram feitas em ggplot2 nem tinham código no ZIP (−8 pts); 4 de 10 figuras ilegíveis em papel (−4,8 pts).
- Os `"(null)"` não foram contados como valores em falta; o gráfico sazonal somava meses de 2020 a 2026.
- Horas de trabalho declaradas muito abaixo do mínimo.
- Pistas de hipóteses sugeridas pelo docente:
  1. A subida de *petit larceny* nas residências em dezembro corresponde a furtos de encomendas.
  2. Cada tipo de espaço público tem a sua ofensa dominante e a sua hora de pico (comparar em %).
  3. Nas *chain stores*, as queixas com vítima pessoa crescem ao mesmo ritmo que os furtos contra a empresa.

### Versão do grupo (`R/code.R` + `app/app.R`)

O projeto junta agora as quatro partes do grupo num só script e numa só app Shiny, em inglês. Cada tipo de local tem uma cor pastel própria:

| Capítulo | Cor | Gráficos (`plotly`) |
|---|---|---|
| 1. Residências (*Residencies*) | verde | `res_01` a `res_05`: top 4 infrações por mês, subtipos de *Petit Larceny* em dezembro, furtos de encomendas entre a Black Friday e o Natal, dentro vs. fora do edifício, distritos |
| 2. Ruas (*Streets*) | azul | `st_01` a `st_05`: vítimas por sexo, % por sexo nas 9 infrações principais, *Harassment 2* por hora (dias úteis vs. fim de semana), por distrito e por sexo do suspeito |
| 3. Espaços públicos (*Public Spaces*) | rosa | `pbl_01` a `pbl_05`: estações por tipo de espaço, parques com maior subida no verão, Washington Square Park (infrações, dia × período, idade da vítima) |
| 4. Comércio (*Hospitality and Commercial Buildings*) | vermelho | `hosp_01` a `hosp_06`: queixas por tipo de loja, idade da vítima nas *chain stores*, infrações por perfil da vítima (entidade vs. pessoa), evolução anual, distritos, estações |

- **`R/code.R`** lê os dados (só as 15 colunas usadas, das 39 do ficheiro), limpa-os (`"(null)"`/`unknown` → `NA`, remove duplicados por `cmplnt_num`, só 2020-2025), cria os 21 gráficos e grava tudo, com amostras dos dados para o mapa e os indicadores do índice, em **`app_bundle.rds`**. Com `GUARDAR_FIGURAS <- TRUE` (no topo) grava também um PNG de cada gráfico em `fig/`.
- **`R/code.ipynb`** é o mesmo código em células, para o Colab, com uma célula por gráfico. É gerado a partir do `code.R` com `R/gerar_colab.R`: **não editar o `.ipynb` à mão**; mudar o `code.R` e correr `Rscript gerar_colab.R` dentro de `R/`.
- **`app/app.R`** lê o `app_bundle.rds`. Tem um índice com os quatro capítulos e um mapa Leaflet de comparação. Dentro de cada capítulo avança-se passo a passo (botões ou setas do teclado), e clicar num elemento de um gráfico filtra os pontos do mapa ao lado. Cada capítulo termina com conclusões e sugestões.

> A versão anterior da parte das ruas (notebook `R/trabalho_vd.ipynb` e app só de ruas) está no histórico do Git. As figuras `fig/figura_rua_*` e `fig/app_*` são dessa versão.

### Notas

- Os contornos dos distritos do mapa estão em `app/boroughs.geojson` (fonte: github.com/dwillis/nyc-maps, simplificados), por isso aparecem mesmo sem internet. O fundo do mapa (ruas, da Esri) continua a precisar de internet. O primeiro capítulo de cada sessão pode demorar uns segundos a abrir.

### Por fazer

- [ ] **C4 (11 dez):** artigo PD (IEEE, PDF) em `docs/`.
- [ ] Slides/screenshots da apresentação de 14 dez.

## Estrutura do repositório

```
.
├── R/
│   ├── code.R              limpeza dos dados + 21 gráficos plotly → app_bundle.rds
│   ├── code.ipynb          o mesmo código em células, para o Colab (gerado)
│   └── gerar_colab.R       gera o code.ipynb a partir do code.R
├── app/
│   ├── app.R               app Shiny do grupo (lê app_bundle.rds)
│   └── boroughs.geojson    contornos dos distritos para o mapa
├── fig/                    figuras da versão anterior (parte das ruas)
├── docs/
│   ├── artigo/             parte das ruas do artigo (docx + PDF)
│   ├── alterações/         registo de alterações (LaTeX + PDF) com justificações e capturas antes/depois
│   ├── enunciado/          enunciado, dicionário de dados, protocolo e resumo de prazos
│   └── feedback/checkpoint1/  feedback e classificação do PPA (fotografias)
├── data/                   nypd_2020_2026.rds — NÃO vai para o Git nem para o ZIP
└── README.md
```

## Como correr

1. Instalar o R (4.6+) e os pacotes: `install.packages(c("dplyr", "ggplot2", "scales", "stringr", "tidyr", "lubridate", "plotly", "shiny", "bslib", "leaflet", "sf"))`.
2. Colocar `nypd_2020_2026.rds` em `data/`.
3. Correr `R/code.R` a partir da pasta `R/` (cerca de 10 minutos). Grava `app/app_bundle.rds`; no Colab, grava `app_bundle.rds` na pasta atual.
   **No Colab:** abrir `R/code.ipynb`, escolher o runtime R, carregar `nypd_2020_2026.rds` para a pasta de ficheiros e correr tudo (as instruções estão no topo do notebook).
4. Correr a app: `shiny::runApp("app")`. A app procura o `app_bundle.rds` em `app/` (ou na pasta de onde corre); se não o encontrar, para com uma mensagem a pedir para correr primeiro o `R/code.R`.

O `app/app_bundle.rds` é a exceção no `.gitignore` (os outros `.rds` ficam de fora), para ir no ZIP e a app abrir sem os dados grandes.

## Preparar o ZIP semanal

Comprimir a pasta do projeto **sem** a pasta `data/`, por exemplo a partir do Git (só inclui ficheiros versionados):

```bash
git archive --format=zip -o entrega_semana_N.zip HEAD
```
