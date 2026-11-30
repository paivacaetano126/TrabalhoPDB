# Do artigo ao banco de dados: estruturas do PDB citadas na literatura

Trabalho da disciplina FCM 2026 (prof. Thomas Nogueira Vilches).  
Ricardo de Paiva Caetano, Pedro Yuji Yashima, José Victor Orlandi.

Pipeline em R que pega os artigos mais recentes de duas revistas, acha os códigos PDB citados no texto, busca as informações de cada estrutura no RCSB PDB, guarda tudo num banco PostgreSQL e faz a análise comparativa em gráficos.

O PDB diz quais estruturas existem, mas não quais estão sendo estudadas. As citações nos artigos mostram isso: que proteínas, organismos e métodos a comunidade está usando agora, e quanto ela reaproveita estrutura que já existe. Como a seleção sempre pega os artigos mais novos, cada rodada é uma foto atualizada do campo.

## Divisão

| # | Tarefa | Quem | Status |
|---|---|---|---|
| 1 | Seleção dos artigos | Ricardo | Concluído |
| 2 | Download dos PDFs | Ricardo | Concluído |
| 3 | Extração dos códigos | Ricardo | Concluído |
| 4 | Web scraping no PDB | Ricardo | Concluído |
| 5 | Banco SQL | Pedro | Concluído |
| 6 | Tratamento e integração das tabelas no tidyverse | Pedro | Concluído |
| 7 | Gráficos | José Victor | Concluído |
| 8 | Relatório | José Victor | Concluído |
| 9 | Apresentação | José Victor | Concluído |

O repositório guarda o código e o que ele precisa pra rodar (`R/`, `sql/`, `fontes/`, `rodar_1000.sh`), mais a apresentação final em `apresentacao/apresentacao.pdf`. Tudo que o pipeline gera (`dados/`, `saida/`, `pdfs/`, `logs/`, `figuras/`, `figuras_1000/`) fica fora do git: é criado na sua máquina quando você roda, e muda a cada rodada porque a Europe PMC atualiza a busca. Os números da apresentação são da rodada de 27/11/2026.

## Como rodar

### 1. Pacotes do R

```r
install.packages(c("tidyverse", "jsonlite", "pdftools", "rvest", "DBI", "RPostgres", "scales",
                   "patchwork", "ggrepel", "ragg", "systemfonts"))
```

No Linux alguns pacotes compilam e precisam de bibliotecas do sistema. No Ubuntu/Mint:

```bash
sudo apt install libcurl4-openssl-dev libxml2-dev libssl-dev libpoppler-cpp-dev libpq-dev \
  libfontconfig1-dev libharfbuzz-dev libfribidi-dev libfreetype-dev libtiff-dev libwebp-dev
```

Se o pacote `fs` reclamar do `uv.h`, instalar com `Sys.setenv(USE_BUNDLED_LIBUV = 1)` antes do `install.packages`.

### 2. PostgreSQL (só pro script 04)

```bash
sudo apt install postgresql
sudo -u postgres psql -c "\password postgres"   # define a senha do usuário postgres
sudo -u postgres createdb pdb_pipeline
cp .Renviron.exemplo .Renviron                  # e colocar a senha no .Renviron
```

O `.Renviron` fica na pasta do projeto e fora do git. O R lê ele quando abre, então tem que abrir o R na pasta do projeto.

### 3. Rodar o pipeline completo

Da pasta do projeto, na ordem:

```r
source("R/00_selecionar_artigos.R")
source("R/01_baixar_pdfs.R")
source("R/02_extrair_pdb.R")
source("R/02b_anotacoes_epmc.R")    # opcional: referência pra validar o 02
source("R/03_scraping_pdb.R")
source("R/04_banco_sql.R")
source("R/05_graficos_1000.R")      # ou R/05_graficos.R, os gráficos originais
```

Quantos artigos entram por revista vem da variável de ambiente `N_POR_REVISTA` (padrão 10); pra mudar, rodar `Sys.setenv(N_POR_REVISTA = 50)` antes do `source`. Com 10 por revista o pipeline roda em alguns minutos; o scraping é a parte demorada (uns 3 s por código).

#### Rodada grande

Pra pegar o histórico inteiro das duas revistas (foram 952 artigos e 6.414 códigos na rodada de 27/11/2026, umas 7 horas), use o `rodar_1000.sh`, que roda 00 a 03 e faz o scraping em lotes de 250 códigos (`LOTE`), pra não perder horas de coleta num erro:

```bash
./rodar_1000.sh                              # usa o Rscript do sistema
RSCRIPT=/caminho/do/Rscript ./rodar_1000.sh  # outro R
```

O progresso fica em `logs/tempos.txt`. Depois, rodar o `02b`, o `04` e o `05_graficos_1000.R` normalmente.

---

## As etapas

### 00. Seleção dos artigos

Duas revistas, pra comparar o lado experimental com o computacional:

- **IUCrJ**: experimental, quase sempre deposita estrutura nova
- **PLoS Computational Biology**: computacional, normalmente reaproveita estruturas que já existem

Busca na API da Europe PMC por `JOURNAL + OPEN_ACCESS:y + ACCESSION_TYPE:pdb`, do mais novo pro mais antigo (na mesma data, o de PMID mais novo primeiro). Pra cada artigo, pergunta à API de anotações da Europe PMC quantos códigos PDB diferentes ela achou no texto, e fica com os `N_POR_REVISTA` primeiros de cada revista (padrão 10) que tenham pelo menos 3. Quando a API não responde, tenta de novo até 3 vezes.

Não tira nada à mão: artigo de RNA, DNA ou mineral entra também, e na análise dá pra separar pela `classificacao` da estrutura ou pelas entidades (estrutura sem proteína não tem linha em `entidades.csv`). Como a busca sempre pega os mais recentes, a lista muda cada vez que o script roda.

### 01. Download dos PDFs

O site do PMC barra download automático, então os PDFs vêm do bucket aberto do PubMed Central na AWS (`pmc-oa-opendata.s3.amazonaws.com`). O script lista os arquivos do artigo, fica só com o PDF principal (sem o material suplementar) e baixa a versão mais recente pra `pdfs/`, com 2 s entre um download e outro. PDF que já está na pasta não é baixado de novo. A pasta `pdfs/` fica fora do git.

### 02. Extração dos códigos

- regex: 1 dígito de 1 a 9 mais 3 caracteres, sem diferenciar maiúscula, exigindo pelo menos uma letra (senão pega ano)
- só conta se tiver "PDB", "entry", "accession" etc. na mesma linha ou até 6 linhas acima
- na IUCrJ o bloco "PDB references: ... Supporting information" do resumo conta inteiro
- tira ordinal (2nd, 3rd) e unidade (10mJ, 100ms, 2.7GHz; esse último virava o código 7GHZ, que existe no PDB)
- tira mapa de densidade (2mFo-DFc), que virava o codigo 2MFO

Sobra algum lixo (tipo `20AD`, do equipamento "LC-20AD"), que cai no scraping quando o RCSB não acha o código.

### 02b. Anotações da Europe PMC (validação)

Pergunta à API de anotações da Europe PMC quais códigos PDB a mineração de texto *dela* achou em cada artigo e guarda em `saida/anotacoes_epmc.csv`, junto com o tamanho do universo de busca por revista (`saida/universo_busca.csv`). Não entra no banco: serve de referência pra medir quanto o extrator do 02 acerta (precisão e sensibilidade), e o `05_graficos_1000.R` usa nos gráficos do funil e da concordância.

### 03. Scraping no RCSB PDB

Pra cada código em `saida/mencoes_pdb.csv`, o script entra em `https://www.rcsb.org/structure/<codigo>` e pega pelo `id` do elemento. A página já vem pronta no HTML, então dá pra usar `read_html()` direto, sem `chromote`.

`estruturas.csv`, uma linha por estrutura:

| Coluna | De onde vem |
|---|---|
| `nome` | `#structureTitle` |
| `classificacao` | `#header_classification` |
| `organismo` | `#header_organism` |
| `metodo` | `#exp_header_0_method` |
| `resolucao` (Å) | `#exp_header_0_diffraction_resolution` (raio X) ou `#exp_header_0_em_resolution` (crio-ME); NMR fica NA |
| `data_deposito` | texto "Deposited:" |
| `massa_kda` | `#contentStructureWeight` |
| `n_cadeias` | texto "Unique protein chains:" (cadeias proteicas **únicas**, não o total) |
| `doi_estrutura` | `#pubmedDOI`, DOI da publicação original da estrutura |

`entidades.csv`, uma linha por proteína da estrutura (cada tabela `#table_macromolecule-protein-entityId-N` da mesma página). Uma estrutura da spike com um anticorpo, por exemplo, vira 3 linhas. Serve pra juntar estruturas diferentes da mesma proteína pelo UniProt e ver quais proteínas aparecem em mais artigos.

| Coluna | De onde vem |
|---|---|
| `entidade` | número da entidade na estrutura (o `N` do id da tabela) |
| `molecula` | coluna "Molecule" |
| `organismo` | coluna "Organism" (pode ser diferente do organismo da estrutura, ex.: anticorpo sintético) |
| `uniprot` | link pro uniprot.org; NA quando não tem (anticorpo, construção sintética), separado por `;` se tiver mais de um |
| `gene` | "Gene Names:" nos detalhes |
| `ec` | "EC:" nos detalhes, classe da enzima; NA se não for enzima |

O script só grava no fim; com `LOTE=250` ele busca só os 250 primeiros códigos da fila e para, e rodando de novo continua de onde parou.

Coleta responsável: 2 s entre uma página e outra, e o script só busca o que ainda não está em `estruturas.csv` nem em `codigos_nao_encontrados.csv`. Código que dá 404 ou que existe mas ainda não foi liberado (cai em `/structure/unreleased/`, com a página sem título) vai pra `codigos_nao_encontrados.csv` e não é buscado de novo.

### 04. Banco SQL

PostgreSQL, no schema `pdb`, seguindo o padrão da aula: `ref_` pra tabela de referência, `tab_` pra tabela de dados, id com `GENERATED ALWAYS AS IDENTITY` e chave estrangeira com `ALTER TABLE`. As tabelas estão em `sql/01_criar_tabelas.sql`. O `R/04_banco_sql.R` apaga o schema, cria de novo e carrega os csv com `dbWriteTable`, usando o `trocar_id()` da aula pra trocar o código pelo id da tabela de referência.

```
ref_revista ──< tab_artigo ──< tab_mencao >── tab_estrutura ──< tab_entidade ──< tab_entidade_uniprot >── ref_uniprot
```

| Tabela | O que guarda |
|---|---|
| `ref_revista` | as revistas |
| `tab_artigo` | os artigos, ligados à revista |
| `tab_mencao` | qual artigo cita qual estrutura, quantas vezes e o contexto |
| `tab_estrutura` | uma linha por código PDB citado, com os campos do scraping |
| `tab_entidade` | as proteínas de cada estrutura |
| `ref_uniprot` | os códigos UniProt |
| `tab_entidade_uniprot` | liga entidade e UniProt (proteína quimérica tem mais de um, anticorpo não tem nenhum) |

A coluna `encontrada` de `tab_estrutura` faz o papel de fila de coleta: `TRUE` achou no RCSB, `FALSE` deu 404 ou não foi liberada, `NULL` ainda não foi buscada.

`sql/02_consultas.sql` tem consultas prontas (dá pra rodar no DBeaver, no pgAdmin ou com `dbGetQuery`): estruturas e método por revista, proteínas citadas em mais artigos, estrutura depositada pelo próprio artigo ou reaproveitada, idade da estrutura quando foi citada e a fila de coleta.

### 05. Gráficos

Dois scripts, os dois leem os csv de `dados/` e `saida/` (não precisam do banco):

- **`R/05_graficos.R`** (José Victor): os gráficos originais do trabalho, em `figuras/`: origem das estruturas (depositada pelo artigo × reaproveitada), idade da estrutura quando foi citada, métodos e resolução, proteínas mais citadas, menções por artigo e linha do tempo dos depósitos.
- **`R/05_graficos_1000.R`**: os gráficos da rodada grande, em `figuras_1000/` (PNG 300 dpi e PDF, mais `tabela_resumo.csv`): funil do pipeline, concordância do extrator com a Europe PMC, origem e idade das estruturas, método e resolução por ano, reuso e concentração, proteínas mais citadas e perfil temático. No fim ele também gera, em `apresentacao_1000/figs/`, versões simplificadas pra slides. Esses usam a fonte Source Sans Pro de `fontes/` (licença SIL OFL, em `fontes/LICENSE.md`); sem a pasta, caem pra Noto Sans.

---

## Cuidados e limitações

- **A seleção muda a cada rodada.** `artigos_selecionados.csv` e `mencoes_pdb.csv` são refeitos toda vez. O `03` reaproveita o que já buscou em `estruturas.csv`, `entidades.csv` e `codigos_nao_encontrados.csv`, mas antes tira desses arquivos os códigos que não são mais citados.
- **DOI em caixa diferente.** O DOI do artigo vem em minúsculo e o do PDB em maiúsculo; pra comparar, usar `tolower()` no R ou `LOWER()` no SQL.
- **`n_cadeias` conta só as cadeias proteicas únicas**, não o total de cadeias.
- **Estrutura não liberada com título.** O `5WH0` cai em `/structure/unreleased/` mas a página tem título, então passa no scraping sem os outros campos. No banco ele fica com `encontrada = FALSE`.
- **Erro de digitação no artigo.** O pipeline pega o código como está escrito: o `9YRD` (uma estrutura de RNA) aparece num artigo sobre a CTX-M-15, provavelmente no lugar do `9RYD`.
- **A Europe PMC muda com o tempo.** A contagem de códigos por artigo vem da mineração de texto dela, que é atualizada; a mesma busca pode dar uma seleção um pouco diferente depois.
