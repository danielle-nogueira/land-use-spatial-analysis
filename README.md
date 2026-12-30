# land-use-spatial-analysis
Scripts em linguagem R utilizados na elaboração dos diagramas de Sankey e nas análises de autocorrelação espacial global e local do Capítulo 1 da dissertação de mestrado.

Instalação e execução
Na pasta dos três scripts, em R com suporte a UTF-8:
install.packages(c("sf","spdep","foreign","networkD3","htmlwidgets","htmltools","jsonlite"))
Edite cfg_sankey em 01, config em 02 e alfa_lisa em 03. Os três arquivos devem ficar juntos. Execute no terminal:
Rscript 01_sankey.R
Rscript 02_moran_global.R
Rscript 03_lisa.R
O Sankey é independente. Para executar os dois índices de uma só vez no RStudio, sem reconstruir a vizinhança, use:
source("03_lisa.R", encoding="UTF-8") # carrega também 02
b <- preparar(config)
global <- moran_global(b)
local <- lisa(b)
capture.output(sessionInfo(), file=file.path(config$saida,"ambiente.txt"))
Use uma pasta de saída por análise: novas execuções substituem arquivos homônimos.

01. Sankey focal
Forneça uma tabela DBF do ArcGIS ou CSV2 (separador ; e decimal com vírgula), com Class_From, Class_To e area_ha. Inclua permanências. Ajuste nomes, códigos excluídos e classe focal. Os anos rotulam o gráfico: verifique se correspondem ao arquivo. Exemplo fictício de legenda.csv em UTF-8:
codigo;nome;cor
1;Floresta;#1f8d49
2;Pastagem;#edde8e
Inclua todos os destinos da classe focal. Pares repetidos são somados. A largura representa hectares e as cores indicam destinos. O percentual usa toda a área válida de origem, inclusive permanências. O filtro de 0,05% afeta só a visualização. Consulte mostrar no CSV. Mantenha a pasta de dependências junto ao HTML ou use autocontido=TRUE com Pandoc instalado.

02 e 03. Dados espaciais
- estados e limites: vetores nomeados de arquivos vetoriais, um polígono ou conjunto de polígonos por arquivo. Cada arquivo deve conter apenas o recorte indicado. As distâncias nos nomes são identificadores, não geram buffers. Ajuste crs_area à região para as interseções.
- arquivo(k,y): caminho de um RDS com objeto sf poligonal projetado em metros para cada categoria k e ano y. Use os mesmos hexágonos, IDs únicos, ordem e vértices. Exemplo: dados/grid_2017_floresta_lisa.rds, campos id_lisa e perc_floresta_2017. A coluna de campo(k,y) representa o percentual da categoria sobre pixels válidos (0 a 100). Ausência de dado deve ser NA, não zero.
- Para usar uma única grade com todas as colunas, defina config$arquivo <- function(k,y) "dados/grade.rds". Use dois anos em ordem crescente. Ajuste os nomes dos campos se necessário.
- A seleção considera o centroide da geometria fornecida na interseção de cada estado com cada limite. IDs compartilhados entre estados na mesma delimitação interrompem a análise. Delimitações podem se sobrepor; não some seus resultados.
- Queen na malha comum com snap de 1 m; restrição às células válidas do recorte em cada ano e categoria antes da padronização por linha (W). A tolerância de vértices entre grades é menor que 0,001 m. Não confunda essas duas tolerâncias.

Resultados
r identifica estado e delimitação, k a categoria e y o ano. Cada combinação é testada separadamente.
- global.csv: Moran Global, teste unilateral positivo sob aleatorização, com adjust.n=TRUE. Um p numérico igual a zero pode refletir limite de precisão.
- an.csv: contagens anuais. Moran Local condicional bilateral, sem ajuste por múltiplos testes. Para p <= 0,05, os sinais do valor padronizado e da defasagem definem HH, LL, HL e LH. NS indica p acima do limiar ou sinal nulo. zero.policy=TRUE permite defasagem zero no cálculo para isolados. No LISA, isolados, dados ausentes e p não finito recebem NAval; as três causas são contabilizadas separadamente.
- classes_*.csv: classes anuais por ID para associar à grade. mat.csv: 36 pares de classes com percentuais sobre todos os hexágonos selecionados.
- tr.csv: contagens de entradas em HH, LL e NS, outras mudanças, permanências e não avaliados. NAval em qualquer ano tem precedência. Para percentuais divida as contagens por N e multiplique por 100.
- sal.csv: variação em pontos percentuais da proporção de HH e LL (final menos inicial). pp usa as contagens anuais; pp_pares_sobre_total considera apenas pares avaliados no numerador. Ambos usam N total no denominador. Saldo não é número de entradas.
