#!/bin/bash
# roda o pipeline 00-03 com o historico inteiro das duas revistas
# log em logs/; cada etapa confere a QUANTIDADE produzida antes de seguir
set -u
cd "$(dirname "$0")"
R=${RSCRIPT:-Rscript}   # para usar outro R: RSCRIPT=/caminho/do/Rscript ./rodar_1000.sh
mkdir -p logs
ts(){ date '+%F %T'; }
echo "$(ts) 00 inicio" >> logs/tempos.txt
N_POR_REVISTA=100000 $R R/00_selecionar_artigos.R > logs/00.log 2>&1 || { echo "$(ts) 00 FALHOU" >> logs/tempos.txt; exit 1; }
echo "$(ts) 00 fim: $(($(wc -l < dados/artigos_selecionados.csv)-1)) artigos" >> logs/tempos.txt
$R R/01_baixar_pdfs.R > logs/01.log 2>&1 || echo "$(ts) 01 saiu com erro (segue)" >> logs/tempos.txt
echo "$(ts) 01 fim: $(ls pdfs/*.pdf | wc -l) pdfs" >> logs/tempos.txt
$R R/02_extrair_pdb.R > logs/02.log 2>&1 || { echo "$(ts) 02 FALHOU" >> logs/tempos.txt; exit 1; }
echo "$(ts) 02 fim: $(($(wc -l < saida/mencoes_pdb.csv)-1)) mencoes" >> logs/tempos.txt
for i in $(seq 1 200); do
  LOTE=250 $R R/03_scraping_pdb.R > logs/03_lote$i.log 2>&1 || echo "$(ts) 03 lote $i com erro" >> logs/tempos.txt
  falta=$(grep -oE "^[0-9]+ codigos pra buscar" logs/03_lote$i.log | cut -d' ' -f1)
  echo "$(ts) 03 lote $i: faltavam ${falta:-?}; estruturas=$(($(wc -l < saida/estruturas.csv)-1))" >> logs/tempos.txt
  [ "${falta:-1}" = "0" ] && break
done
echo "$(ts) PIPELINE FIM" >> logs/tempos.txt
