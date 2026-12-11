#!/usr/bin/env bash
# =============================================================================
# Extrai apenas as colunas necessárias do arquivo de largura fixa da PNADC.
#
# Por que não usar PNADcIBGE::read_pnadc direto: o arquivo do trimestre 4 de
# 2023 tem 3,3 GB (473.206 registros de 7.400 caracteres cada). Lê-lo inteiro
# estoura a memória de uma máquina comum. O awk abaixo percorre o arquivo em
# streaming e devolve um CSV de 43 MB em menos de 2 segundos.
#
# Uso:
#   bash extracao/00_extrair_colunas.sh CAMINHO_DO_TXT CAMINHO_DO_input.txt
# =============================================================================
set -euo pipefail
TXT="${1:?caminho do PNADC_2023_trimestre4.txt}"
INPUT="${2:?caminho do input_PNADC_trimestre4.txt}"
OUT="${3:-pnadc_subset.csv}"

python3 - "$INPUT" << 'PY' > /tmp/_extrai.awk
import re, sys
vars_q = ["UPA","Estrato","V1008","V1014","UF","V1028","SD17001","V2001","V2005",
          "V2007","V2009","V2010","VD3005","VD4016","VD4019","VDI4047","VDI4048",
          "VDI5007","VDI5008","VD4001","VD4002","VD4009","VD4031"]
pos = {}
for line in open(sys.argv[1], encoding="latin-1"):
    m = re.match(r'\s*@(\d+)\s+(\w+)\s+\$?(\d+)\.', line)
    if m and m.group(2) in vars_q:
        pos[m.group(2)] = (int(m.group(1)), int(m.group(3)))
falt = [v for v in vars_q if v not in pos]
if falt: sys.exit("variáveis não encontradas no input: " + ", ".join(falt))
print("BEGIN{OFS=\",\"} {print " +
      ", ".join(f'substr($0,{pos[v][0]},{pos[v][1]})' for v in vars_q) + "}")
print(",".join(vars_q), file=sys.stderr)
PY

python3 - "$INPUT" 2>/tmp/_cab.txt << 'PY' >/dev/null
import re, sys
vars_q = ["UPA","Estrato","V1008","V1014","UF","V1028","SD17001","V2001","V2005",
          "V2007","V2009","V2010","VD3005","VD4016","VD4019","VDI4047","VDI4048",
          "VDI5007","VDI5008","VD4001","VD4002","VD4009","VD4031"]
print(",".join(vars_q), file=sys.stderr)
PY

cat /tmp/_cab.txt > "$OUT"
awk -f /tmp/_extrai.awk "$TXT" >> "$OUT"
echo "gerado: $OUT ($(wc -l < "$OUT") linhas)"
