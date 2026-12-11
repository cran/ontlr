[![DOI](https://zenodo.org/badge/1103552893.svg)](https://doi.org/10.5281/zenodo.17716561)

# ontlr

Cliente R para descobrir e consultar dados do Observatório Nacional de Transporte
e Logística (ONTL), com resultados em tibbles. O catálogo vem diretamente da API,
sem depender de planilhas locais.

## Instalação

```r
# install.packages("remotes")
remotes::install_github("DevSciHub/ontlr")
```

Para testar alterações locais antes de publicá-las no GitHub:

```r
# install.packages("pkgload")
pkgload::load_all("D:/GitHub/ontlr")
```

## Passo a passo de uso

### 1. Descobrir os datasets

```r
library(ontlr)

catalogo <- ontlr::catalogo()
catalogo[c("dataset", "nome", "tema", "consultavel")]

resultados <- buscar("pedagio")
resultados[c("dataset", "nome", "caminho")]

# Busca todas as palavras no nome, descrição, identificador ou caminho.
# Ignora maiúsculas e minúsculas e acentos portugueses.
buscar("rodovias", tema = "infraestruturas")

# Forçar uma nova leitura do catálogo.
ontlr::catalogo(atualizar = TRUE)
```

O catálogo inclui `id`, `dataset`, `nome`, `descricao`, `tema`, `caminho`, `url`
e `consultavel`. Entradas sem identificador permanecem na tabela com `dataset = NA`
e `consultavel = FALSE`. Um identificador presente não garante a saúde do endpoint.

A fonte é a [árvore do portal](https://ontl-apim.infrasa.gov.br/api/gerencial/tree).
O cache dura até uma hora e existe somente na memória da sessão R. Após expirar,
é necessária conexão. Em caso de falha, a biblioteca lança um erro e não recorre
a uma planilha nem a uma cópia desatualizada.

### 2. Conhecer a estrutura

```r
fonte <- dataset("antt_pracaspedagio")
fonte$descricao
fonte$colunas    # nome, tipo e filtravel
fonte$metadados  # resposta de /meta, com vetores de colunas normalizados
```

O objeto carrega os metadados quando necessário e os reutiliza. Crie um novo
objeto para atualizar a estrutura. Consultar um identificador conhecido não
depende do catálogo. Apenas `$descricao` consulta esse catálogo.

### 3. Consultar dados com filtros

```r
dados <- fonte$consultar(filtros = list(int_ano = 2023, vhr_uf = "SP"))
head(dados)

# Alternativa com função, usando identificador ou objeto Dataset:
dados <- consultar(
  "antt_pracaspedagio",
  filtros = list(int_ano = 2023),
  order_by = "int_idapracaspedagio",
  order_dir = "asc",
  per_page = 100
)

dados <- consultar(fonte, filtros = list(int_ano = 2023))
```

Os filtros usam nomes reais de colunas, validados nos metadados, e a semântica de
igualdade da API. Aceitam valores escalares: strings, números finitos, lógicos,
`Date` e `POSIXt` convertidos para ISO 8601. Não aceitam `NULL`, `NA`, vetores
com vários valores, listas como valores, nomes duplicados ou os parâmetros
reservados `page`, `per_page`, `order_by` e `order_dir`.

Nenhuma coluna de ano é presumida. Alguns datasets usam `int_ano`, outros usam
`int_anoreferencia`, e outros não possuem ano. O servidor pode exigir algum filtro
mesmo quando não há uma coluna anual. Consulte `$colunas` antes da consulta.

`per_page` deve estar entre 1 e 1000. Sem `order_by`, escolhe-se uma coluna que
comece por `int_ida`, ou a primeira coluna dos metadados. Prefira uma coluna única
para ordenar, quando disponível. A API não fornece uma leitura transacional:
mudanças nos registros ou empates na ordenação podem afetar a consistência.

Todas as páginas ficam em memória. A biblioteca confere o total declarado,
detecta páginas repetidas, totais alterados e término prematuro. Sem um total,
continua até uma página vazia. Downloads interrompidos não retornam dados parciais.
Resultados legitimamente vazios preservam os nomes das colunas. Os valores
retornados não são automaticamente convertidos para os tipos de `/meta`.

### 4. Identificar a origem da consulta

```r
attr(dados, "ontlr")
```

Esse atributo contém dataset, URL, filtros utilizados, ordenação, total de
registros e data da consulta em UTC. Ele não substitui a preservação dos dados
originais: atributos personalizados podem ser descartados por transformações
ou formatos de exportação.

### 5. Tratar falhas

```r
tryCatch(
  consultar("antt_pracaspedagio", filtros = list(int_ano = 2023)),
  ontlr_error = function(erro) {
    message(conditionMessage(erro))
    # Para erros HTTP, erro$status_code e erro$url ajudam no diagnóstico.
  }
)
```

- `ontlr_api_error`: falha HTTP ou de conexão.
- `ontlr_response_error`: resposta incompatível ou JSON inválido.
- `ontlr_incomplete_download_error`: paginação incompleta ou inconsistente.

Essas condições herdam de `ontlr_error`. Argumentos inválidos geram erros de
validação antes da consulta aos registros. Cada requisição tem timeout de 60
segundos e até três novas tentativas para falhas transitórias de conexão e HTTP
429, 500, 502, 503 e 504.

## Compatibilidade e versão 1.1.0

```r
dados <- get_dataset(year = 2023)
meta <- get_metadados("antt_pracaspedagio")
colunas <- get_metadados_filterable_columns("antt_pracaspedagio")
```

As três funções originais e seus argumentos foram mantidos. `get_dataset()`
mantém a ordenação descendente; `consultar()` usa ordem ascendente por padrão.
**Mudança de comportamento:** falhas agora lançam erros, em vez de avisos com
retorno de dados vazios ou incompletos. As duas grafias de filtros da API,
`filterableColumns` e `filterable_columns`, são aceitas.

## Passo a passo das alterações aplicadas

1. **Transporte HTTP — `R/utils.R`:** timeout, novas tentativas, preservação da
   estrutura dos arrays JSON e condições de erro com classe, URL e status.
2. **Catálogo — `R/catalog.R`:** descoberta online, hierarquia de temas, busca
   sem acentos portugueses, cache em memória e atualização explícita.
3. **Metadados — `R/metadata.R`:** validação de estrutura e filtros, propagação
   de falhas e preservação da interface original.
4. **Consultas — `R/client.R`:** objeto S3 com carregamento sob demanda, filtros
   gerais validados, paginação completa e informações de origem nos resultados.
5. **Compatibilidade — `R/core.R`:** função anual antiga delegando ao novo cliente.
6. **Pacote — `DESCRIPTION`, `NAMESPACE` e `man/`:** versão 1.1.0, descrição correta
   do ONTL, dependência `digest` e documentação das novas funções.
7. **Testes — `tests/testthat/`:** contratos e falhas simulados, sem acessar a rede.

## Verificar e gerar o pacote

Na raiz do repositório, em uma sessão R:

```r
# install.packages(c("testthat", "roxygen2", "pkgload", "pkgbuild"))
roxygen2::roxygenise()
testthat::test_local()
pkgbuild::build(path = ".", dest_path = "artifacts")
```

Para verificar o pacote-fonte gerado, no terminal:

```bash
R CMD check --no-manual artifacts/ontlr_1.1.0.tar.gz
```

Os exemplos de consulta dependem da disponibilidade e das atualizações da API.
A documentação HTML do repositório pode ser atualizada com `pkgdown::build_site()`.

Licença MIT.
