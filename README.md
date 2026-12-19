# Mobilidade estudantil e padrões sociolinguísticos: um estudo de caso com migrantes alagoanos

Dados e script de análise do artigo de mesmo título (submetido à *Diálogos: Revista de Estudos da Linguagem*).

## Conteúdo

| Arquivo | Descrição |
|---|---|
| `analise_unificada.R` | Script único, na ordem das análises do artigo |
| `ART.xlsx`, `pro2PS.xlsx`, `cli2PS.xlsx`, `pos2PS.xlsx`, `pro1PP.xlsx`, `pos1PP.xlsx`, `pos3P.xlsx`, `CV3PP.xlsx`, `REG.xlsx`, `NAS.xlsx`, `LAT.xlsx`, `LOC.xlsx` | Uma planilha por fenômeno variável, com uma linha por ocorrência |

## Origem dos dados

Entrevistas sociolinguísticas das amostras Deslocamentos (2019 e 2020), do banco Falares Sergipanos (Universidade Federal de Sergipe). O artigo analisa apenas os falantes com `deslocamento == "Alagoas"` (12 falantes); as planilhas contêm também os demais grupos de deslocamento, que o script filtra.

## Colunas principais das planilhas

- `informante`: código do falante
- `deslocamento`: grupo de deslocamento (Deslocamento 1, 2, 3, Bahia, Alagoas)
- `tempo`: tempo no curso (`início`, `final`)
- `genero`: `masculino`, `feminino`
- `idade`: idade em anos
- `integracao`: índice de integração (soma de cinco itens, cada um de 1 a 4; de 5 a 20)
- `VD`: variante realizada (variável dependente)
- `trilha` (apenas NAS e LAT): trilha de áudio; as que começam por `DOC` são falas dos documentadores
- Demais colunas: contexto, item lexical e trecho da transcrição

## Como executar

1. Instale o R e os pacotes: `tidyverse`, `readxl`, `writexl`, `ggstatsplot`, `wesanderson`, `patchwork`, `broom`.
2. Coloque `analise_unificada.R` e as 12 planilhas na mesma pasta.
3. No RStudio, defina o diretório de trabalho para essa pasta (Session > Set Working Directory > To Source File Location) e execute o script.

## Decisões analíticas

- As falas dos documentadores (trilhas `DOC…`) são excluídas de todas as análises.
- Falantes sem nenhuma ocorrência de uma variável são mantidos nos modelos com frequência 0. Esse valor indica ausência de ocorrências da variável, e não uso nulo da variante de aplicação.
- Modelo principal: regressão logística fracionária (família quase-binomial) sobre a proporção individual de uso da variante de aplicação, com tempo, gênero e integração como preditores. Coeficientes em log-odds; valores de p pela distribuição t.
- A idade fica fora do modelo principal por sua forte associação com o tempo no curso (r ≈ 0,86) e entra apenas na análise de sensibilidade.
- A seção 5 do script traz as análises complementares: sensibilidade com idade, sensibilidade sem os falantes ausentes (modelo binomial ponderado) e correção de Holm.

## Saídas geradas

`graficos_combinados.png` (Figura 1), `painel_modelos_3x4.png` (Figura 2), `dados1.xlsx`, `dados1_NA.xlsx` e `resultados_revisao.xlsx` (coeficientes e análises complementares).

## Contato e licença

(a preencher pelo autor)
