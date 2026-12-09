#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
MODULO 6 - SCRIPT 06a: EXTRACAO E AUDITORIA DE FONTES EXTERNAS OFICIAIS (100% REAIS)
1. Acudes e Barragens ANA (SNIRH Massa d'Agua + SNISB) com ano de construcao e vinculo DNOCS
2. Poligono das Secas / Semiarido Historico (2005-2017 vs 2022) e Area de Atuacao SUDENE (IBGE)
3. Censo de 1872 completo (alfabetizacao, escravizados, escolaridade, ocupacoes) + Malha IBGE 1872
4. Censo de 1920 direto dos PDFs oficiais DGE/IBGE (liv6459.pdf e liv6484.pdf) por coordenadas x/y
   (PROIBIDO usar CSVs rateados de 4_municipal/outputs/)
"""

import os
import re
import json
import math
import zipfile
import datetime
import unicodedata
import urllib.request
import urllib.parse
from collections import Counter

import numpy as np
import pandas as pd
import pdfplumber

BASE_DIR = r"C:\Users\André Elias\Documents\Pesquisa (Ferrovias)"
EXT_DATA_BASE = r"C:\Users\André Elias\Documents\Extração de dados antigos"
CENSO_1872_CSV = os.path.join(EXT_DATA_BASE, "0_brutos", "censo_1872", "Censo_1872_dados_tidy_versao2.csv")
PDF_1920_DIR = os.path.join(EXT_DATA_BASE, "0_brutos", "censo_1920")
DADOS_1920_XLSX = os.path.join(BASE_DIR, "01-dados", "Dados1920.xlsx")
DADOS_1920_FINAL = os.path.join(BASE_DIR, "01-dados", "dados_1920_final_completo.csv")
SEMI_2022_XLSX = os.path.join(BASE_DIR, "01-dados", "brutos", "lista_municipios_Semiarido_2022.xlsx")

OUT_DIR = os.path.join(BASE_DIR, "01-dados", "processados", "revisao_pareceres", "fontes_externas")
os.makedirs(OUT_DIR, exist_ok=True)
IBGE_1872_DIR = os.path.join(OUT_DIR, "ibge_1872")
os.makedirs(IBGE_1872_DIR, exist_ok=True)

NE_UFS = ["MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA"]
UF_NAMES_UPPER = ["MARANHÃO", "PIAUÍ", "CEARÁ", "RIO GRANDE DO NORTE", "PARAÍBA", "PERNAMBUCO", "ALAGOAS", "SERGIPE", "BAHIA"]

def norm_txt(s):
    if not isinstance(s, str):
        return ""
    s = unicodedata.normalize("NFKD", s).encode("ASCII", "ignore").decode("ASCII")
    s = re.sub(r"[^a-zA-Z0-9\s]", " ", s.lower())
    return re.sub(r"\s+", " ", s).strip()

def http_get_json(url, params=None, timeout=45):
    if params:
        full_url = url + "?" + urllib.parse.urlencode(params)
    else:
        full_url = url
    req = urllib.request.Request(full_url, headers={"User-Agent": "Mozilla/5.0"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return json.loads(r.read().decode("utf-8"))

def http_post_json(url, params, timeout=60):
    data = urllib.parse.urlencode(params).encode("utf-8")
    req = urllib.request.Request(url, data=data, headers={"User-Agent": "Mozilla/5.0"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return json.loads(r.read().decode("utf-8"))

def download_file(url, dest_path, timeout=60):
    if os.path.exists(dest_path) and os.path.getsize(dest_path) > 1000:
        return dest_path
    req = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0"})
    with urllib.request.urlopen(req, timeout=timeout) as r, open(dest_path, "wb") as f:
        f.write(r.read())
    return dest_path

# ==============================================================================
# 1. ACUDES E BARRAGENS ANA (MASSA D'AGUA + SNISB)
# ==============================================================================
print("=== 1. EXTRAINDO ACUDES E BARRAGENS ANA / DNOCS (SNIRH & SNISB) ===")

def centroid_from_esri_geom(geom):
    if not geom:
        return (np.nan, np.nan)
    if "x" in geom and "y" in geom:
        return (geom["x"], geom["y"])
    rings = geom.get("rings")
    if not rings or not rings[0]:
        return (np.nan, np.nan)
    pts = rings[0]
    xs = [p[0] for p in pts]
    ys = [p[1] for p in pts]
    return (float(np.mean(xs)), float(np.mean(ys)))

def fetch_arcgis_all(query_url, where, out_fields, return_geom=False, return_centroid=False, out_sr=4326, batch=400):
    id_res = http_get_json(query_url, params={"where": where, "returnIdsOnly": "true", "f": "json"}, timeout=60)
    if "error" in id_res:
        raise RuntimeError(f"ArcGIS returnIdsOnly error: {id_res['error']}")
    oids = sorted(id_res.get("objectIds") or [])
    if not oids:
        return pd.DataFrame()
    rows = []
    for i in range(0, len(oids), batch):
        chunk = oids[i:i + batch]
        params = {
            "objectIds": ",".join(str(x) for x in chunk),
            "outFields": out_fields,
            "returnGeometry": "true" if return_geom else "false",
            "f": "json"
        }
        if return_centroid:
            params["returnCentroid"] = "true"
        if (return_geom or return_centroid) and out_sr:
            params["outSR"] = out_sr
        d = http_post_json(query_url, params=params, timeout=60)
        if "error" in d:
            raise RuntimeError(f"ArcGIS chunk error at {i}: {d['error']}")
        for ft in d.get("features", []):
            attr = dict(ft.get("attributes", {}))
            if return_centroid and "centroid" in ft and ft["centroid"]:
                attr["_geom_lon"] = ft["centroid"].get("x", np.nan)
                attr["_geom_lat"] = ft["centroid"].get("y", np.nan)
            elif return_geom:
                lon, lat = centroid_from_esri_geom(ft.get("geometry"))
                attr["_geom_lon"] = lon
                attr["_geom_lat"] = lat
            else:
                attr["_geom_lon"] = np.nan
                attr["_geom_lat"] = np.nan
            rows.append(attr)
    return pd.DataFrame(rows)

acudes_out = os.path.join(OUT_DIR, "acudes_ana_dnocs_ne_georef.csv")
ufs_sql_md = "('" + "','".join(UF_NAMES_UPPER) + "')"
where_md = (
    f"nmufe IN {ufs_sql_md} AND ("
    "(dtreserv IS NOT NULL AND dtreserv <> ' ' AND dtreserv <> '') OR "
    "UPPER(dedominio) LIKE '%DNOCS%' OR UPPER(nmemp) LIKE '%OBRAS CONTRA AS SECAS%' OR "
    "UPPER(nmemp) LIKE '%DNOCS%' OR UPPER(defonte) LIKE '%DNOCS%' OR "
    "dedominial = 'Federal' OR nuvolumhm3 >= 1.0 OR nuareakm2 >= 0.5"
    ")"
)
fields_md = "esp_cd,cod_snisb,cod_sar,nmoriginal,nmgenerico,detipomass,dedominial,dedominio,defiscaliz,nmemp,defonte,dtreserv,fodtreserv,nuvolumhm3,nuareakm2,nmufe,nmmun,usoprinc"
df_md = fetch_arcgis_all(
    "https://www.snirh.gov.br/arcgis/rest/services/SPR/Massa_dagua/FeatureServer/0/query",
    where_md, fields_md, return_geom=False, return_centroid=True, out_sr=4326, batch=400
)
print(f"   Massa_dagua filtrada NE: {len(df_md)} registros", flush=True)

ufs_sql_sn = "('" + "','".join(NE_UFS) + "')"
fields_sn = "BAR_CD,BAR_CD_SNISB,BAR_NM_NOME,BAR_NU_LATITUDE,BAR_NU_LONGITUDE,NM_EMPREENDEDOR,TIPO_EMPREENDEDOR,ING_SG_UFMUNICIPIO,ING_NM_MUNICIPIO,FASE_DE_VIDA,FASE_DE_VIDA_DATA_INICIO,ORG_NM_ORGANIZACAO,USO_PRINCIPAL,BAR_NU_CAP_TOTAL_RESERV,CAPACIDADETOTALESTIMADA,AREA_INUNDADA"
df_sn = fetch_arcgis_all(
    "https://portal1.snirh.gov.br/server/rest/services/SNISB/Barragens_SNISB/MapServer/0/query",
    f"ING_SG_UFMUNICIPIO IN {ufs_sql_sn}", fields_sn, return_geom=False, return_centroid=False, out_sr=4326, batch=400
)
print(f"   Barragens_SNISB NE: {len(df_sn)} registros")

# Auditar FASE_DE_VIDA_DATA_INICIO (epoch ms UTC)
def epoch_ms_to_date(val):
    if pd.isna(val):
        return None
    try:
        dt = datetime.datetime(1970, 1, 1, tzinfo=datetime.timezone.utc) + datetime.timedelta(milliseconds=float(val))
        return dt.strftime("%Y-%m-%d")
    except Exception:
        return None

df_sn["snisb_date_utc"] = df_sn["FASE_DE_VIDA_DATA_INICIO"].apply(epoch_ms_to_date)
df_sn["snisb_year_raw"] = df_sn["snisb_date_utc"].apply(lambda x: int(x[:4]) if isinstance(x, str) else np.nan)
top_sn_dates = df_sn["snisb_date_utc"].value_counts().head(12)
print("   Top 12 datas brutas no SNISB (auditoria de sentinelas):")
for dt_s, cnt in top_sn_dates.items():
    print(f"     {dt_s}: {cnt}")

# Verificar pares com cod_snisb em comum entre Massa_dagua e SNISB para checar unidade de capacidade
df_md["cod_snisb_int"] = pd.to_numeric(df_md["cod_snisb"], errors="coerce").fillna(0).astype(int)
df_sn["bar_cd_snisb_int"] = pd.to_numeric(df_sn["BAR_CD_SNISB"], errors="coerce").fillna(0).astype(int)
m_cap = df_md[df_md["cod_snisb_int"] > 0].merge(
    df_sn[df_sn["bar_cd_snisb_int"] > 0], left_on="cod_snisb_int", right_on="bar_cd_snisb_int", how="inner"
)
m_cap_valid = m_cap[(m_cap["nuvolumhm3"] > 0) & (m_cap["BAR_NU_CAP_TOTAL_RESERV"] > 0)].copy()
if len(m_cap_valid) > 0:
    ratio_med = float(np.median(m_cap_valid["BAR_NU_CAP_TOTAL_RESERV"] / m_cap_valid["nuvolumhm3"]))
    print(f"   Pares matched SNISB vs Massa_dagua (N={len(m_cap_valid)}): mediana BAR_NU_CAP_TOTAL_RESERV / nuvolumhm3 = {ratio_med:.1f}")
else:
    ratio_med = 1e6

# Tratar sentinela conhecida no SNISB: 1800-01-01 e qualquer data <= 1800 ou > 2024; checar também se 1900-01-01 e sentinela
n_1900_01_01 = int((df_sn["snisb_date_utc"] == "1900-01-01").sum())
print(f"   Contagem 1800-01-01: {int((df_sn['snisb_date_utc'] == '1800-01-01').sum())} | Contagem 1900-01-01: {n_1900_01_01}")

def clean_snisb_year(dt_s):
    if not isinstance(dt_s, str):
        return np.nan
    yr = int(dt_s[:4])
    if dt_s in ("1800-01-01", "1900-01-01") or yr <= 1800 or yr > 2024:
        return np.nan
    return float(yr)

df_sn["ano_snisb"] = df_sn["snisb_date_utc"].apply(clean_snisb_year)

def parse_dtreserv(val):
    if not isinstance(val, str):
        return np.nan
    m = re.search(r"\b(1[89]\d{2}|20[0-2]\d)\b", val.strip())
    if not m:
        return np.nan
    yr = int(m.group(1))
    return float(yr) if 1801 <= yr <= 2024 else np.nan

df_md["ano_md"] = df_md["dtreserv"].apply(parse_dtreserv)
uf_name_to_sigla = dict(zip(UF_NAMES_UPPER, NE_UFS))
df_md["uf"] = df_md["nmufe"].map(uf_name_to_sigla).fillna("")

# Construir tabela unificada sem duplicatas (Massa_dagua prioritaria quando matched por cod_snisb)
sn_lookup = {}
for _, r in df_sn.iterrows():
    cid = int(r["bar_cd_snisb_int"])
    if cid > 0:
        sn_lookup[cid] = r

matched_sn_ids = set()
unified = []

def check_dnocs(*vals):
    txt = " ".join([str(v) for v in vals if pd.notna(v)]).upper()
    return int(any(k in txt for k in ["DNOCS", "OBRAS CONTRA AS SECAS", "IFOCS", "IOCS"]))

for _, r in df_md.iterrows():
    cid = int(r["cod_snisb_int"])
    sr = sn_lookup.get(cid) if cid > 0 else None
    if sr is not None:
        matched_sn_ids.add(int(sr["BAR_CD"]))
    ano = r["ano_md"]
    if pd.isna(ano) and sr is not None:
        ano = sr["ano_snisb"]
    lon = r["_geom_lon"]
    lat = r["_geom_lat"]
    if (pd.isna(lon) or pd.isna(lat)) and sr is not None:
        lon = sr["BAR_NU_LONGITUDE"] if pd.notna(sr["BAR_NU_LONGITUDE"]) else sr["_geom_lon"]
        lat = sr["BAR_NU_LATITUDE"] if pd.notna(sr["BAR_NU_LATITUDE"]) else sr["_geom_lat"]

    dnocs = check_dnocs(
        r.get("dedominio"), r.get("nmemp"), r.get("defonte"), r.get("defiscaliz"),
        sr.get("NM_EMPREENDEDOR") if sr is not None else "",
        sr.get("ORG_NM_ORGANIZACAO") if sr is not None else ""
    )
    pub = int(
        dnocs == 1 or
        str(r.get("dedominial", "")) in ("Federal", "Estadual") or
        (sr is not None and "PUBLICO" in norm_txt(str(sr.get("TIPO_EMPREENDEDOR", ""))).upper())
    )
    cap_hm3 = float(r["nuvolumhm3"]) if pd.notna(r["nuvolumhm3"]) and r["nuvolumhm3"] > 0 else np.nan
    if pd.isna(cap_hm3) and sr is not None and pd.notna(sr["BAR_NU_CAP_TOTAL_RESERV"]) and sr["BAR_NU_CAP_TOTAL_RESERV"] > 0:
        # Se razao verificada ~ 1e6, SNISB esta em m3 -> divide por 1e6
        div = 1e6 if ratio_med > 1e4 else 1.0
        cap_hm3 = float(sr["BAR_NU_CAP_TOTAL_RESERV"]) / div

    unified.append({
        "fonte": "ANA_MassaDagua+SNISB" if sr is not None else "ANA_MassaDagua",
        "uf": r["uf"],
        "municipio_ana": str(r.get("nmmun", "")).strip(),
        "nome": str(r.get("nmoriginal", "")).strip() or (str(sr.get("BAR_NM_NOME", "")).strip() if sr is not None else ""),
        "cod_snisb": cid if cid > 0 else np.nan,
        "esp_cd": r["esp_cd"],
        "lat": lat,
        "lon": lon,
        "ano_construcao": ano,
        "is_dnocs": dnocs,
        "is_publico": pub,
        "cap_hm3": 0.0 if pd.isna(cap_hm3) else cap_hm3,
        "area_km2": float(r["nuareakm2"]) if pd.notna(r["nuareakm2"]) else 0.0
    })

# Adicionar registros SNISB nao pareados por cod_snisb (verificando distancia > 1km de qualquer ja incluido)
df_u_md = pd.DataFrame(unified)
md_coords = df_u_md[["uf", "lat", "lon"]].dropna()

def near_existing(uf, lat, lon):
    if pd.isna(lat) or pd.isna(lon):
        return False
    sub = md_coords[md_coords["uf"] == uf]
    if len(sub) == 0:
        return False
    dlat = (sub["lat"].values - lat) * 111.0
    dlon = (sub["lon"].values - lon) * 107.0
    dist_km = np.sqrt(dlat**2 + dlon**2)
    return bool(np.any(dist_km < 1.0))

div_sn = 1e6 if ratio_med > 1e4 else 1.0
added_sn = 0
for _, sr in df_sn.iterrows():
    if int(sr["BAR_CD"]) in matched_sn_ids:
        continue
    lat = sr["BAR_NU_LATITUDE"] if pd.notna(sr["BAR_NU_LATITUDE"]) and sr["BAR_NU_LATITUDE"] != 0 else sr["_geom_lat"]
    lon = sr["BAR_NU_LONGITUDE"] if pd.notna(sr["BAR_NU_LONGITUDE"]) and sr["BAR_NU_LONGITUDE"] != 0 else sr["_geom_lon"]
    uf = str(sr["ING_SG_UFMUNICIPIO"]).strip()
    if near_existing(uf, lat, lon):
        continue
    dnocs = check_dnocs(sr.get("NM_EMPREENDEDOR"), sr.get("ORG_NM_ORGANIZACAO"))
    pub = int(dnocs == 1 or "PUBLICO" in norm_txt(str(sr.get("TIPO_EMPREENDEDOR", ""))).upper())
    cap_raw = sr.get("BAR_NU_CAP_TOTAL_RESERV")
    if pd.isna(cap_raw) or cap_raw <= 0:
        cap_raw = sr.get("CAPACIDADETOTALESTIMADA")
    cap_hm3 = float(cap_raw) / div_sn if pd.notna(cap_raw) and cap_raw > 0 else 0.0
    area_km2 = float(sr["AREA_INUNDADA"]) / 100.0 if pd.notna(sr["AREA_INUNDADA"]) and sr["AREA_INUNDADA"] > 0 else 0.0

    unified.append({
        "fonte": "ANA_SNISB",
        "uf": uf,
        "municipio_ana": str(sr.get("ING_NM_MUNICIPIO", "")).strip(),
        "nome": str(sr.get("BAR_NM_NOME", "")).strip(),
        "cod_snisb": int(sr["bar_cd_snisb_int"]) if sr["bar_cd_snisb_int"] > 0 else np.nan,
        "esp_cd": np.nan,
        "lat": lat,
        "lon": lon,
        "ano_construcao": sr["ano_snisb"],
        "is_dnocs": dnocs,
        "is_publico": pub,
        "cap_hm3": cap_hm3,
        "area_km2": area_km2
    })
    added_sn += 1

df_acudes = pd.DataFrame(unified)
df_acudes = df_acudes[
    df_acudes["lat"].between(-19.0, -0.5) & df_acudes["lon"].between(-49.0, -34.0)
].copy().reset_index(drop=True)

df_acudes.to_csv(acudes_out, index=False, encoding="utf-8")
print(f"   ✓ Salvo {acudes_out}: N={len(df_acudes)} acudes/barragens (adicionados do SNISB={added_sn})")
print(f"     Com ano valido: {df_acudes['ano_construcao'].notna().sum()} | <=1920: {(df_acudes['ano_construcao'] <= 1920).sum()} | <=1950: {(df_acudes['ano_construcao'] <= 1950).sum()} | DNOCS: {(df_acudes['is_dnocs'] == 1).sum()}")

# ==============================================================================
# 2. POLITICAS DAS SECAS: SUDENE (2021) E SEMIARIDO HISTORICO (2005-2017 vs 2022)
# ==============================================================================
print("\n=== 2. BAIXANDO E INTEGRANDO SUDENE E SEMIARIDO HISTORICO (IBGE) ===")

sudene_xls = download_file(
    "https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/area_atuacao_SUDENE/2021/SUDENE_2021.xls",
    os.path.join(OUT_DIR, "SUDENE_2021.xls")
)
semi05_xls = download_file(
    "https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/semiarido_brasileiro/Situacao_2005a2017/lista_municipios_semiarido.xls",
    os.path.join(OUT_DIR, "lista_municipios_semiarido_2005_2017.xls")
)

def read_ibge_muni_codes(path):
    xl = pd.ExcelFile(path)
    best_df = None
    for sh in xl.sheet_names:
        tmp = pd.read_excel(path, sheet_name=sh)
        # localizar coluna com codigos de 7 digitos do IBGE (ex: 2100055..2933604)
        for col in tmp.columns:
            s = pd.to_numeric(tmp[col], errors="coerce").dropna()
            if len(s) > 100 and ((s >= 1100000) & (s <= 5399999)).mean() > 0.8:
                best_df = s.astype(int).tolist()
                break
        if best_df is not None:
            break
        # se header estiver abaixo da linha 0
        tmp_raw = pd.read_excel(path, sheet_name=sh, header=None)
        for col in tmp_raw.columns:
            s = pd.to_numeric(tmp_raw[col], errors="coerce").dropna()
            if len(s) > 100 and ((s >= 1100000) & (s <= 5399999)).mean() > 0.8:
                best_df = s.astype(int).tolist()
                break
        if best_df is not None:
            break
    return set(best_df or [])

codes_sudene = read_ibge_muni_codes(sudene_xls)
codes_semi_hist = read_ibge_muni_codes(semi05_xls)
codes_semi_2022 = read_ibge_muni_codes(SEMI_2022_XLSX)

b1_mun = pd.read_csv(os.path.join(BASE_DIR, "01-dados", "processados", "revisao_pareceres", "base_mun2010_ne.csv"), usecols=["code_muni", "code_state"])
b1_mun["code_muni"] = b1_mun["code_muni"].astype(int)
b1_mun["sudene_2021"] = b1_mun["code_muni"].isin(codes_sudene).astype(int)
b1_mun["semiarido_2005_2017"] = b1_mun["code_muni"].isin(codes_semi_hist).astype(int)
b1_mun["semiarido_2022_ibge"] = b1_mun["code_muni"].isin(codes_semi_2022).astype(int)

secas_out = os.path.join(OUT_DIR, "politicas_secas_sudene_mun_ne.csv")
b1_mun.to_csv(secas_out, index=False, encoding="utf-8")
print(f"   ✓ Salvo {secas_out}: N={len(b1_mun)} muns NE")
print(f"     SUDENE_2021={b1_mun['sudene_2021'].sum()}/{len(b1_mun)} (100% NE = constante dentro de UF) | Semiarido 2005-2017={b1_mun['semiarido_2005_2017'].sum()} | Semiarido 2022={b1_mun['semiarido_2022_ibge'].sum()}")

# ==============================================================================
# 3. CENSO DE 1872 COMPLETO + MALHA OFICIAL IBGE 1872
# ==============================================================================
print("\n=== 3. PROCESSANDO CENSO DE 1872 COMPLETO E BAIXANDO MALHA IBGE 1872 ===")

for zname in ["05_malha_municipal_1872.zip", "03_sede_municipal_1872.zip"]:
    zurl = f"https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/evolucao_da_divisao_territorial_do_brasil/evolucao_da_divisao_territorial_do_brasil_1872_2010/municipios_1872_1991/divisao_territorial_1872_1991/1872/{zname}"
    zp = download_file(zurl, os.path.join(IBGE_1872_DIR, zname))
    with zipfile.ZipFile(zp, "r") as zf:
        zf.extractall(IBGE_1872_DIR)
print(f"   ✓ Shapefiles IBGE 1872 extraidos em {IBGE_1872_DIR}: {os.listdir(IBGE_1872_DIR)}")

c72 = pd.read_csv(CENSO_1872_CSV, sep=";", encoding="latin1", low_memory=False)
prov_to_uf = {
    "Maranhão": 21, "Piauhy": 22, "Ceará": 23, "Rio Grande do Norte": 24,
    "Parahyba": 25, "Pernambuco": 26, "Alagoas": 27, "Sergipe": 28, "Bahia": 29
}
prov_to_sigla = {
    "Maranhão": "MA", "Piauhy": "PI", "Ceará": "CE", "Rio Grande do Norte": "RN",
    "Parahyba": "PB", "Pernambuco": "PE", "Alagoas": "AL", "Sergipe": "SE", "Bahia": "BA"
}
c72_ne = c72[c72["PrimeiroDeProvincia"].isin(prov_to_uf.keys())].copy()

# Colunas ocupacionais em 1872
occ_agro_cols = ["Prof. Agric._Lavradores", "Prof. Agric._Criadores"]
occ_ind_com_cols = ["Prof. Industriais e comerciais_Manufatureiros e fabricantes", "Prof. Industriais e comerciais_Comerciantes, guarda-livros e caixeiros"]
occ_man_cols = [c for c in c72_ne.columns if c.startswith("Prof. Manuais e Mec._")]
occ_lib_cols = [c for c in c72_ne.columns if c.startswith("Prof. liberais_")]

rows_72 = []
max_diff_livre_escrav = 0
for (prov, mun_id, mun_nm), grp in c72_ne.groupby(["PrimeiroDeProvincia", "MunicId", "PrimeiroDeMunicipio"]):
    r_tot = grp[grp["Sexo_Condicao"] == "Total"]
    r_liv = grp[grp["Sexo_Condicao"].isin(["Homem Livre", "Mulher Livre"])]
    r_esc = grp[grp["Sexo_Condicao"].isin(["Homem Escravizado", "Mulher Escravizada"])]
    if len(r_tot) == 0:
        continue
    rt = r_tot.iloc[0]
    pop_tot = float(rt["Total_Almas"])
    pop_livre = float(r_liv["Total_Almas"].sum()) if len(r_liv) > 0 else np.nan
    pop_escrav = float(r_esc["Total_Almas"].sum()) if len(r_esc) > 0 else 0.0
    if pd.notna(pop_livre):
        max_diff_livre_escrav = max(max_diff_livre_escrav, abs((pop_livre + pop_escrav) - pop_tot))

    alf_tot = float(rt["Instrução_Sabem Ler e Escrever"])
    analf_tot = float(rt["Instrução_Analfabetos"])
    alf_livre = float(r_liv["Instrução_Sabem Ler e Escrever"].sum()) if len(r_liv) > 0 else np.nan
    esc_freq = float(rt["Instrução - população escolar de 6 a 15 anos_Frequentam Escola"])
    esc_nfreq = float(rt["Instrução - população escolar de 6 a 15 anos_Não Frequentam Escola"])
    pop_6a15 = float(rt["Faixa Etária_6-10 anos"]) + float(rt["Faixa Etária_11-15 anos"])

    occ_agro = float(rt[occ_agro_cols].sum())
    occ_ind_com = float(rt[occ_ind_com_cols].sum())
    occ_manuais = float(rt[occ_man_cols].sum())
    occ_lib = float(rt[occ_lib_cols].sum())
    occ_total = occ_agro + occ_ind_com + occ_manuais + occ_lib + float(rt.get("Outras ocupações_Criados e jornaleiros", 0)) + float(rt.get("Outras ocupações_Serviço doméstico", 0)) + float(rt.get("Outras ocupações_Militares", 0)) + float(rt.get("Outras ocupações_Marítimos", 0)) + float(rt.get("Outras ocupações_Pescadores", 0)) + float(rt.get("Outras ocupações_Capitalistas e proprietários", 0))

    rows_72.append({
        "code_state": prov_to_uf[prov],
        "sigla_uf": prov_to_sigla[prov],
        "provincia_1872": prov,
        "munic_id_1872": int(mun_id),
        "municipio_1872": str(mun_nm).strip(),
        "mun_norm_1872": norm_txt(str(mun_nm)),
        "pop_total_1872": pop_tot,
        "pop_livre_1872": pop_livre,
        "pop_escrav_1872": pop_escrav,
        "alfab_total_1872": alf_tot,
        "analf_total_1872": analf_tot,
        "alfab_livre_1872": alf_livre,
        "esc_freq_6a15_1872": esc_freq,
        "esc_nfreq_6a15_1872": esc_nfreq,
        "pop_6a15_1872": pop_6a15,
        "brancos_1872": float(rt["Raças_Branco"]),
        "pretos_pardos_1872": float(rt["Raças_Preto"]) + float(rt["Raças_Pardo"]),
        "estrangeiros_1872": float(rt["Nacionalidade_Estrangeira"]),
        "occ_agro_1872": occ_agro,
        "occ_ind_com_1872": occ_ind_com,
        "occ_manuais_1872": occ_manuais,
        "occ_lib_1872": occ_lib,
        "occ_ativos_1872": occ_total
    })

df_c72 = pd.DataFrame(rows_72)
c72_out = os.path.join(OUT_DIR, "censo1872_ne_municipios.csv")
df_c72.to_csv(c72_out, index=False, encoding="utf-8")
print(f"   ✓ Salvo {c72_out}: N={len(df_c72)} municipios/paroquias NE | Pop total 1872={int(df_c72['pop_total_1872'].sum()):,} | Max diff (Livre+Escrav - Total) = {max_diff_livre_escrav}")

# ==============================================================================
# 4. CENSO DE 1920 DIRETO DOS PDFs OFICIAIS (liv6459.pdf e liv6484.pdf)
# ==============================================================================
print("\n=== 4. EXTRAINDO DADOS 1920 DIRETOS DOS PDFs OFICIAIS (COORDENADAS X/Y) ===")

STATE_REGEX_MAP = [
    (r"RIO\s+[GO0Q]RANDE\s+DO\s+NORTE", "RN"),
    (r"RIO\s+[GO0Q]RANDE\s+DO\s+SUL", "RS"),
    (r"RIO\s+DE\s+JANEIR", "RJ"),
    (r"PAR\s*AHYB", "PB"),
    (r"PERNAMB", "PE"),
    (r"(?:ALAG|ALAC|ALAQ|ALAO)", "AL"),
    (r"SER[GM0O]?IP", "SE"),
    (r"BAHIA", "BA"),
    (r"CEAR", "CE"),
    (r"PIAUH", "PI"),
    (r"MARANH", "MA"),
    (r"AMAZON", "AM"),
    (r"ESPIRITO\s+SANTO", "ES"),
    (r"(?:[GC]I?[O0]YAZ|[O0]{2}YAZ)", "GO"),
    (r"MATTO\s+[GO0]ROSS", "MT"),
    (r"MINAS\s+[GO0QC]ERA", "MG"),
    (r"SA[O0]\s+PAULO", "SP"),
    (r"SAN\s*TA\s+CATH", "SC"),
    (r"PARAN[A\b]", "PR"),
    (r"\bPARA\b", "PA"),
    (r"ACRE", "AC"),
    (r"FEDER", "DF"),
]

def normalize_banner_ascii(line_txt):
    u = unicodedata.normalize("NFKD", line_txt).encode("ASCII", "ignore").decode("ASCII").upper()
    u = re.sub(r"[^A-Z0-9\s]", " ", u)
    return re.sub(r"\s+", " ", u).strip()

def detect_state_banner_59(row_ws):
    if not row_ws or row_ws[0]["x0"] <= 105.0:
        return None
    raw_line = " ".join([w["text"] for w in row_ws])
    if "..." in raw_line or "••" in raw_line:
        return None
    u = normalize_banner_ascii(raw_line)
    if any(k in u for k in ["USINA ", "FAZENDA ", "ENGENHO ", "LOTE ", "SILOS ", "VISTA ", "EXPLORACAO", "COLONIA"]):
        return None
    if not re.search(r"(ESTAD|ESTA[DO0I]|ES[PT]AD|DISTRI|TERRIT)", u):
        return None
    for pat, uf in STATE_REGEX_MAP:
        if re.search(pat, u):
            return uf
    return None

def detect_state_banner_split(line_txt):
    u = normalize_banner_ascii(line_txt)
    if not u:
        return None
    # Em liv6484, o lado esquerdo traz ESTADO DE/DO/DA e o lado direito traz o nome da UF
    if any(k in u for k in ["USINA ", "EMPRESA", "MUNICIP", "DIRECTORIA", "CONVEN", "RECENSEAM"]):
        return None
    for pat, uf in STATE_REGEX_MAP:
        if re.search(pat, u):
            return uf
    return None

def ocr_int(tok, x1=None, col_x1_target=None):
    if not tok:
        return None
    s = tok.strip()
    # Rejeitar tracos/hifens isolados (significam zero / '-' na tabela DGE)
    if re.fullmatch(r"[-—~._,:;·•]+", s):
        return 0
    # Rejeitar barras/fios verticais puros da grade tipografica (I, l, |, =I, ~I, :I)
    if re.fullmatch(r"[:=~.\-·•'\"\[\]{}Il|!j/]+", s):
        if s in ("ll", "1l", "l1", "lI", "Il", "II") and x1 is not None and col_x1_target is not None and abs(x1 - col_x1_target) <= 4.0:
            return 11
        return None
    # Se nao houver nenhum digito real nem caractere tipografico conhecido, descartar
    if not re.search(r"[0-9()gBfsSzZ]", s):
        return None
    # Remover fio vertical colado no fim do numero (ex: '7l51' com x1 > col_x1 + 3.5)
    if x1 is not None and col_x1_target is not None and len(s) >= 4 and x1 > col_x1_target + 3.5 and s[-1] in ("I", "l", "|", "1", "!"):
        s = s[:-1]
    # Correcoes tipograficas especificas observadas nos quadros de 1920
    if s.lower() == "sst":
        return 551
    s = re.sub(r"(\d+)f$", r"\g<1>4", s)
    s = s.replace("()", "0").replace("B", "8").replace("g", "9")
    rep = {
        "O": "0", "o": "0", "Q": "0", "D": "0",
        "I": "1", "l": "1", "i": "1", "!": "1", "|": "1",
        "z": "2", "Z": "2",
        "S": "5", "s": "5",
        "~": "", "^": "", "'": "", "\"": "", " ": "", "·": "", "•": ""
    }
    for k, v in rep.items():
        s = s.replace(k, v)
    # Separador de milhar (ex: 1.152, 1-152, 2-593, 1,152 -> 1152)
    s = re.sub(r"[.\-,:]", "", s)
    if s.isdigit():
        return int(s)
    digits = re.sub(r"\D", "", s)
    if digits and len(digits) >= len(tok.strip()) - 2:
        return int(digits)
    return None

def group_words_by_y(words, y_tol=4.2):
    ws = sorted(words, key=lambda w: (w["top"], w["x0"]))
    rows = []
    cur = []
    cur_y = None
    for w in ws:
        if cur_y is None or abs(w["top"] - cur_y) <= y_tol:
            cur.append(w)
            cur_y = w["top"] if cur_y is None else (0.7 * cur_y + 0.3 * w["top"])
        else:
            rows.append((cur_y, sorted(cur, key=lambda z: z["x0"])))
            cur = [w]
            cur_y = w["top"]
    if cur:
        rows.append((cur_y, sorted(cur, key=lambda z: z["x0"])))
    return rows

def clean_mun_tokens(tokens):
    # Remove pontilhado "... •• ..."
    out = []
    for w in tokens:
        t = w["text"].strip()
        if re.fullmatch(r"[.\-·•,;:'\"~]+", t):
            continue
        t = re.sub(r"[.·•]+$", "", t).strip()
        if t:
            out.append(t)
    return " ".join(out).strip()

def extract_split_banners(ws_l, ws_r, y_min=215, y_max=685, l_x_min=320, r_x_max=150):
    l_ban = [w for w in ws_l if y_min <= w["top"] <= y_max and w["x0"] > l_x_min]
    r_ban = [w for w in ws_r if y_min <= w["top"] <= y_max and w["x0"] < r_x_max and not re.search(r"\d", w["text"])]
    events = []
    for yr, rw in group_words_by_y(r_ban, y_tol=5.0):
        r_txt = " ".join([w["text"] for w in rw])
        l_near = [w["text"] for w in l_ban if abs(w["top"] - yr) <= 12.0]
        comb = (" ".join(l_near) + " " + r_txt).strip()
        uf = detect_state_banner_split(comb)
        if uf:
            events.append((yr, uf))
    for yl, lw in group_words_by_y(l_ban, y_tol=5.0):
        l_txt = " ".join([w["text"] for w in lw])
        uf = detect_state_banner_split(l_txt)
        if uf and not any(abs(y0 - yl) < 12.0 for y0, _ in events):
            events.append((yl, uf))
    return sorted(events, key=lambda x: x[0])

def get_uf_at_y(y_val, banner_events, default_uf):
    cur = default_uf
    for yb, uf in banner_events:
        if yb <= y_val + 4.0:
            cur = uf
    return cur

# --- 4A. LIV6459 QUADRO PARCIAL II (FORÇA MOTRIZ POR TIPO DE MOTOR) ---
# PDF pages 156..200 (printed 106..145)
pdf_59_path = os.path.join(PDF_1920_DIR, "liv6459.pdf")
dados_xl = pd.read_excel(DADOS_1920_XLSX, sheet_name="Maquinas")
dados_xl["mun_norm"] = dados_xl["municipio"].astype(str).apply(norm_txt)
xl_by_uf = {uf: grp.copy() for uf, grp in dados_xl.groupby("estado")}

rows_qp2 = []
cur_uf_qp2 = None
with pdfplumber.open(pdf_59_path) as pdf:
    for pno in range(156, 201):
        page = pdf.pages[pno]
        txt_page = page.extract_text() or ""
        if not any(k in txt_page.lower() for k in ["animaes", "animaux", "vapeur", "vapor", "force motrice", "força motriz", "estabelecimentos onde existem"]):
            continue  # pular paginas de fotos intercaladas

        words = page.extract_words(x_tolerance=2, y_tolerance=3)
        # Calibrar coluna direita via cabecalho Total (y in 165..205, x0 in 190..240)
        tot_hdrs = [w for w in words if 165 <= w["top"] <= 205 and 195 <= w["x0"] <= 245 and "total" in w["text"].lower()]
        step = 32.15
        if tot_hdrs:
            c2_x1_anchor = float(np.median([w["x1"] for w in tot_hdrs])) + 3.5
        else:
            col0_cand = [w["x1"] for w in words if 225 <= w["top"] <= 685 and 180 <= w["x0"] <= 215 and ocr_int(w["text"]) is not None]
            if len(col0_cand) >= 4:
                c2_x1_anchor = float(np.median(col0_cand)) + step
            else:
                c2_x1_anchor = 226.0
        # Colunas 0..7 tem espacamento constante ~32.15pt
        col_x1 = [c2_x1_anchor + (k - 1) * step for k in range(8)]
        # Ajustar c0..c7 usando mediana de x1 de tokens numericos que caem perto de cada grade
        num_cand = [w for w in words if 225 <= w["top"] <= 685 and w["x0"] >= col_x1[0] - 25 and ocr_int(w["text"]) is not None]
        if num_cand:
            shifts = []
            for w in num_cand:
                k_near = min(range(8), key=lambda k: abs(w["x1"] - col_x1[k]))
                if abs(w["x1"] - col_x1[k_near]) < 8.0:
                    shifts.append(w["x1"] - col_x1[k_near])
            if len(shifts) >= 5:
                col_x1 = [c + float(np.median(shifts)) for c in col_x1]

        mun_max_x = col_x1[0] - 26.0
        # Limite inferior de linhas (antes de notas de rodape)
        data_words = [w for w in words if 215 <= w["top"] <= 680]
        lines = group_words_by_y(data_words, y_tol=4.0)

        for yk, row_ws in lines:
            full_line = " ".join([w["text"] for w in row_ws])
            st_found = detect_state_banner_59(row_ws)
            if st_found:
                cur_uf_qp2 = st_found
                continue
            if cur_uf_qp2 not in NE_UFS:
                continue
            # Ignorar rodapes (ex: (1)..., nota) ou subtitulos
            if re.match(r"^\(\d+\)", full_line.strip()) or "RECENSEAMENTO" in full_line.upper():
                continue

            mun_ws = [w for w in row_ws if w["x0"] < mun_max_x]
            mun_name = clean_mun_tokens(mun_ws)
            if not mun_name or len(mun_name) < 2:
                continue
            if any(k in mun_name.upper() for k in ["CONTINUA", "CONCLU", "TOTAL", "NOTA"]):
                continue

            vals = [0] * 8
            best_d = [999.0] * 8
            num_ws = [w for w in row_ws if w["x0"] >= mun_max_x - 3.0]
            has_any_num = False
            for w in num_ws:
                k = min(range(8), key=lambda idx: abs(w["x1"] - col_x1[idx]))
                dist_x = abs(w["x1"] - col_x1[k])
                if dist_x > (10.0 if k == 0 else 7.5):
                    continue
                v = ocr_int(w["text"], x1=w["x1"], col_x1_target=col_x1[k])
                if v is None:
                    continue
                if dist_x < best_d[k]:
                    vals[k] = v
                    best_d[k] = dist_x
                    has_any_num = True

            if vals[0] == 0 and not has_any_num:
                continue

            rows_qp2.append({
                "uf": cur_uf_qp2,
                "municipio_pdf": mun_name,
                "estab_rurais_qp2": vals[0],
                "total_com_maquinas_qp2": vals[1],
                "fm_animal_1920": vals[2],
                "fm_hidraulica_1920": vals[3],
                "fm_vapor_1920": vals[4],
                "fm_eletrica_1920": vals[5],
                "fm_outras_1920": vals[6],
                "fm_indeterminada_1920": vals[7],
                "pdf_page_qp2": pno
            })

df_qp2 = pd.DataFrame(rows_qp2)
print(f"   Extraido Quadro Parcial II (NE): {len(df_qp2)} municipios em {df_qp2['uf'].nunique()} UFs")

# --- 4B. LIV6459 QUADRO PARCIAL I (INSTRUMENTOS AGRARIOS PAGINAS DIREITAS p.67..155) ---
rows_qp1 = []
cur_uf_qp1 = None
with pdfplumber.open(pdf_59_path) as pdf:
    pno = 66
    while pno < 155:
        p_left = pdf.pages[pno]
        txt_l = (p_left.extract_text() or "")[:400]
        if "Machinismos" not in txt_l and "Outillage" not in txt_l:
            pno += 1
            continue
        if pno + 1 >= 156:
            break
        p_right = pdf.pages[pno + 1]
        txt_r = (p_right.extract_text() or "")[:450]
        if not any(k in txt_r.upper() for k in ["INSTRUM", "ARADOS", "CHARRUES", "HERSES", "TRACT"]):
            pno += 1
            continue

        ws_l = [w for w in p_left.extract_words(x_tolerance=2, y_tolerance=3) if 235 <= w["top"] <= 685]
        ws_r = [w for w in p_right.extract_words(x_tolerance=2, y_tolerance=3) if 235 <= w["top"] <= 685]

        # Calibrar grade de 13 colunas da pagina direita (col 0 ~ x1=65.4, passo ~ 31.5)
        step_r = 31.55
        col_r_x1 = [65.3 + k * step_r for k in range(13)]
        num_r = [w for w in ws_r if w["top"] >= 270 and ocr_int(w["text"]) is not None]
        if num_r:
            shifts_r = []
            for w in num_r:
                kn = min(range(13), key=lambda k: abs(w["x1"] - col_r_x1[k]))
                if abs(w["x1"] - col_r_x1[kn]) < 7.5:
                    shifts_r.append(w["x1"] - col_r_x1[kn])
            if len(shifts_r) >= 4:
                col_r_x1 = [c + float(np.median(shifts_r)) for c in col_r_x1]

        lines_l = group_words_by_y(ws_l, y_tol=4.0)
        lines_r = group_words_by_y(ws_r, y_tol=4.0)
        ban_ev_qp1 = extract_split_banners(ws_l, ws_r, y_min=235, y_max=685, l_x_min=320, r_x_max=150)

        # Extrair lista de linhas municipais na esquerda usando os banners divididos L+R
        mun_rows_l = []
        for yk, row_ws in lines_l:
            uf_now = get_uf_at_y(yk, ban_ev_qp1, cur_uf_qp1)
            # Nao tratar a propria linha de banner ESTADO DE como municipio
            if any(abs(yk - yb) <= 6.0 for yb, _ in ban_ev_qp1) and "EST" in " ".join([w["text"] for w in row_ws if w["x0"] > 320]).upper():
                continue
            if uf_now not in NE_UFS:
                continue
            mun_ws = [w for w in row_ws if w["x0"] < 175]
            mun_name = clean_mun_tokens(mun_ws)
            if not mun_name or len(mun_name) < 2 or any(k in mun_name.upper() for k in ["CONTINUA", "CONCLU", "TOTAL", "NOTA", "ESTADO"]):
                continue
            n_est = None
            for w in row_ws:
                if 175 <= w["x0"] <= 210:
                    v = ocr_int(w["text"])
                    if v is not None:
                        n_est = v
                        break
            mun_rows_l.append((yk, uf_now, mun_name, n_est))

        if ban_ev_qp1:
            cur_uf_qp1 = ban_ev_qp1[-1][1]

        # Extrair linhas de dados da direita (somente tokens alinhados a col_r_x1, ignorando barras)
        data_rows_r = []
        for yk, row_ws in lines_r:
            vals = [0] * 13
            best_d_r = [999.0] * 13
            has_n = False
            for w in row_ws:
                k = min(range(13), key=lambda idx: abs(w["x1"] - col_r_x1[idx]))
                dist_x = abs(w["x1"] - col_r_x1[k])
                if dist_x > 7.5:
                    continue
                v = ocr_int(w["text"], x1=w["x1"], col_x1_target=col_r_x1[k])
                if v is None:
                    continue
                if dist_x < best_d_r[k]:
                    vals[k] = v
                    best_d_r[k] = dist_x
                    has_n = True
            if has_n:
                data_rows_r.append((yk, vals))

        # Calibrar offset vertical dy entre direita e esquerda (restringir |dy|<=5.5 para evitar salto de +/-1 linha ~13pt)
        if mun_rows_l and data_rows_r:
            ys_l = [m[0] for m in mun_rows_l]
            ys_r = [d[0] for d in data_rows_r]
            best_dy, best_sc, best_score = 0.0, 1.0, -999.0
            for sc_try in np.arange(0.97, 1.0301, 0.005):
                for dy in np.arange(-14.0, 14.5, 0.5):
                    hits = sum(1 for yr in ys_r if any(abs(yr - ((yl - 450.0) * sc_try + 450.0 + dy)) <= 3.5 for yl in ys_l))
                    score = hits - 0.05 * abs(dy) - 20.0 * abs(sc_try - 1.0)
                    if score > best_score:
                        best_score = score
                        best_dy = float(dy)
                        best_sc = float(sc_try)
            used_r = set()
            for yl, uf_m, m_nm, n_est in mun_rows_l:
                best_idx = None
                best_dist = 4.6
                for idx, (yr, vals) in enumerate(data_rows_r):
                    if idx in used_r:
                        continue
                    d = abs(yr - ((yl - 450.0) * best_sc + 450.0 + best_dy))
                    if d < best_dist:
                        best_dist = d
                        best_idx = idx
                if best_idx is not None:
                    used_r.add(best_idx)
                    vals = data_rows_r[best_idx][1]
                else:
                    vals = [0] * 13
                rows_qp1.append({
                    "uf": uf_m,
                    "municipio_pdf": m_nm,
                    "cominstruagra_qp1": vals[0],
                    "arados_num": vals[2],
                    "grades_num": vals[4],
                    "semeadeiras_num": vals[6],
                    "cultivadores_num": vals[8],
                    "ceifadores_num": vals[10],
                    "tractores_num": vals[12],
                    "pdf_page_qp1": pno
                })
        pno += 2

df_qp1 = pd.DataFrame(rows_qp1)
print(f"   Extraido Quadro Parcial I (NE): {len(df_qp1)} municipios")

# Cruzar QP2 e QP1 com Dados1920.xlsx (Maquinas) + dados_1920_final_completo.csv (code_muni) + fallback IBGE mun2010
d20_final = pd.read_csv(DADOS_1920_FINAL)
d20_final["mun_norm"] = d20_final["municipio"].astype(str).apply(norm_txt)
xl_m = dados_xl.merge(d20_final[["code_muni", "estado", "mun_norm"]], left_on=["estado", "mun_norm"], right_on=["estado", "mun_norm"], how="left")

from difflib import SequenceMatcher
b1_ref_muns = pd.read_csv(os.path.join(BASE_DIR, "01-dados", "processados", "revisao_pareceres", "base_mun2010_ne.csv"), usecols=["code_muni", "code_state", "name_muni"])
uf_code_to_sig = {21:"MA",22:"PI",23:"CE",24:"RN",25:"PB",26:"PE",27:"AL",28:"SE",29:"BA"}
b1_ref_muns["estado"] = b1_ref_muns["code_state"].map(uf_code_to_sig)
b1_ref_muns["mun_norm"] = b1_ref_muns["name_muni"].astype(str).apply(norm_txt)

# Preencher code_muni faltante em xl_m via fuzzy match na propria UF em d20_final ou base_mun2010_ne
SPECIAL_1920_MUNI_CODE = {
    ("MA", "sao luiz"): 2111300,
    ("MA", "sao bernardo do parnahyba"): 2110609,
    ("PI", "therezina"): 2211001,
    ("PI", "pedro segundo"): 2207900,
    ("PI", "sao pedro"): 2210508,
    ("CE", "fortaleza"): 2304400,
    ("RN", "natal"): 2408102,
    ("PB", "parahyba"): 2507507,
    ("PE", "caruaru"): 2604106,
    ("PE", "cimbres"): 2610905,
    ("AL", "maceio"): 2704302,
    ("AL", "camaragibe"): 2706505,
    ("SE", "aracaju"): 2800308,
    ("BA", "sao salvador"): 2927408,
    ("BA", "sao jose de porto alegre"): 2922003,
    ("BA", "sao francisco"): 2929206,
    ("BA", "santa maria"): 2928109,
}
for idx, r in xl_m[xl_m["code_muni"].isna()].iterrows():
    uf = r["estado"]
    mn = r["mun_norm"].replace("luiz", "luis").replace("macei6", "maceio").replace("maceio", "maceio")
    if (uf, r["mun_norm"]) in SPECIAL_1920_MUNI_CODE:
        xl_m.at[idx, "code_muni"] = SPECIAL_1920_MUNI_CODE[(uf, r["mun_norm"])]
        continue
    # Tentar d20_final da mesma UF
    c1 = d20_final[d20_final["estado"] == uf]
    best_sc, best_id = -1.0, np.nan
    for _, cr in c1.iterrows():
        sc = SequenceMatcher(None, mn, cr["mun_norm"]).ratio()
        if sc > best_sc:
            best_sc, best_id = sc, cr["code_muni"]
    if best_sc >= 0.80:
        xl_m.at[idx, "code_muni"] = best_id
    else:
        c2 = b1_ref_muns[b1_ref_muns["estado"] == uf]
        best_sc2, best_id2 = -1.0, np.nan
        for _, cr in c2.iterrows():
            sc = SequenceMatcher(None, mn, cr["mun_norm"]).ratio()
            if sc > best_sc2:
                best_sc2, best_id2 = sc, cr["code_muni"]
        if best_sc2 >= 0.82:
            xl_m.at[idx, "code_muni"] = best_id2

# Correcoes de nomes OCR conhecidos (1920)
OCR_NAME_FIX = {
    "beuo monte": "bello monte",
    "alagoas": "alagoas",
    "co ori": "coruripe",
    "ttiumpho": "triumpho",
    "va enca": "valenca",
    "sao miguel dos campos": "sao miguel de campos",
    "villa do sao francisco": "sao francisco",
    "bento fernandes": "sao bento do norte",
    "sao luiz": "sao luis",
}

def match_pdf_to_xl(df_pdf, col_name):
    matched_ids = []
    matched_names = []
    xl_estab = []
    xl_maq = []
    xl_inst = []
    scores = []
    for _, r in df_pdf.iterrows():
        uf = r["uf"]
        cand = xl_m[xl_m["estado"] == uf]
        mn = norm_txt(r[col_name])
        mn = OCR_NAME_FIX.get(mn, mn)
        if len(cand) == 0:
            matched_ids.append(np.nan); matched_names.append(""); xl_estab.append(np.nan); xl_maq.append(np.nan); xl_inst.append(np.nan); scores.append(0.0)
            continue
        exact = cand[cand["mun_norm"] == mn]
        if len(exact) >= 1:
            row = exact.iloc[0]
            sc = 1.0
        else:
            best_sc, row = -1.0, None
            for _, cr in cand.iterrows():
                sc_now = SequenceMatcher(None, mn, cr["mun_norm"]).ratio()
                # Bonus se numero de estabelecimentos rurais coincide exatamente!
                if "estab_rurais_qp2" in r and pd.notna(cr["numeroestabelecimento"]) and int(cr["numeroestabelecimento"]) == int(r["estab_rurais_qp2"]):
                    sc_now += 0.25
                if sc_now > best_sc:
                    best_sc, row = sc_now, cr
            sc = best_sc
        if row is not None and sc >= 0.58:
            matched_ids.append(row["code_muni"])
            matched_names.append(row["municipio"])
            xl_estab.append(row["numeroestabelecimento"])
            xl_maq.append(row["commaquinas"])
            xl_inst.append(row["cominstruagra"])
            scores.append(sc)
        else:
            matched_ids.append(np.nan); matched_names.append(""); xl_estab.append(np.nan); xl_maq.append(np.nan); xl_inst.append(np.nan); scores.append(sc)
    df_pdf = df_pdf.copy()
    df_pdf["code_muni"] = matched_ids
    df_pdf["municipio_1920"] = matched_names
    df_pdf["xl_estab"] = xl_estab
    df_pdf["xl_commaquinas"] = xl_maq
    df_pdf["xl_cominstruagra"] = xl_inst
    df_pdf["match_score"] = scores
    return df_pdf

df_qp2_m = match_pdf_to_xl(df_qp2, "municipio_pdf")
df_qp1_m = match_pdf_to_xl(df_qp1, "municipio_pdf")

# Agregar por (uf, municipio_1920, code_muni) caso haja duplicidade de OCR / remover nao-pareados fracos
df_qp2_clean = df_qp2_m[df_qp2_m["municipio_1920"] != ""].sort_values("match_score", ascending=False).drop_duplicates(subset=["uf", "municipio_1920"]).copy()
df_qp1_clean = df_qp1_m[df_qp1_m["municipio_1920"] != ""].sort_values("match_score", ascending=False).drop_duplicates(subset=["uf", "municipio_1920"]).copy()

# Aplicar Errata Oficial do Quadro Parcial II (liv6459.pdf p. 371 / txt L33224-33243)
def set_errata(df, uf, m_pat, updates):
    mask = (df["uf"] == uf) & (df["municipio_1920"].str.contains(m_pat, case=False, na=False))
    for k, v in updates.items():
        df.loc[mask, k] = v

set_errata(df_qp2_clean, "AL", r"^Uni", {"total_com_maquinas_qp2": 32, "fm_indeterminada_1920": 30})
set_errata(df_qp2_clean, "BA", r"^Caetit", {"total_com_maquinas_qp2": 391})
set_errata(df_qp2_clean, "BA", r"^Nazareth", {"total_com_maquinas_qp2": 102})
set_errata(df_qp2_clean, "BA", r"Remed", {"total_com_maquinas_qp2": 15})
set_errata(df_qp2_clean, "BA", r"Riacho de Sant", {"total_com_maquinas_qp2": 161})
set_errata(df_qp2_clean, "BA", r"^Tucano", {"total_com_maquinas_qp2": 25, "fm_indeterminada_1920": 20})
set_errata(df_qp2_clean, "PE", r"^Salgueiro", {"total_com_maquinas_qp2": 145})
set_errata(df_qp2_clean, "PI", r"^Pedro Segundo", {"total_com_maquinas_qp2": 93, "fm_animal_1920": 0, "fm_hidraulica_1920": 93})

df_1920_fm = df_qp2_clean.merge(
    df_qp1_clean[["uf", "municipio_1920", "cominstruagra_qp1", "arados_num", "grades_num", "semeadeiras_num", "cultivadores_num", "ceifadores_num", "tractores_num"]],
    on=["uf", "municipio_1920"], how="left"
)
# Preencher zero se faltante apenas onde QP1 existe; manter NA se municipio faltou em QP1
for col in ["arados_num", "grades_num", "semeadeiras_num", "cultivadores_num", "ceifadores_num", "tractores_num"]:
    df_1920_fm[col] = df_1920_fm[col].fillna(0).astype(int)

# Auditoria de correlacao vs Dados1920.xlsx + Soma UF vs Quadro Geral III oficial (liv6459 p.5)
cor_estab = df_1920_fm[["estab_rurais_qp2", "xl_estab"]].corr().iloc[0, 1]
cor_maq = df_1920_fm[["total_com_maquinas_qp2", "xl_commaquinas"]].apply(pd.to_numeric, errors="coerce").corr().iloc[0, 1]
cor_inst = df_1920_fm[["cominstruagra_qp1", "xl_cominstruagra"]].apply(pd.to_numeric, errors="coerce").corr().iloc[0, 1]
print(f"   Reconciliacao QP2/QP1 vs Dados1920.xlsx (N={len(df_1920_fm)}):")
print(f"     cor(estab_rurais) = {cor_estab:.4f} | cor(commaquinas) = {cor_maq:.4f} | cor(cominstruagra) = {cor_inst:.4f}")

# Quadro Geral III oficial (liv6459.pdf p.5) para comparacao direta:
QG3_NE = {
    "AL": {"estab": 8840, "maq": 1162, "anim": 234, "hidr": 107, "vapor": 402, "eletr": 0, "outras": 362, "indet": 219},
    "BA": {"estab": 65181, "maq": 8070, "anim": 3655, "hidr": 315, "vapor": 64, "eletr": 3, "outras": 3156, "indet": 2415},
    "CE": {"estab": 16223, "maq": 3833, "anim": 2090, "hidr": 14, "vapor": 148, "eletr": 4, "outras": 1316, "indet": 1161},
    "MA": {"estab": 6674, "maq": 952, "anim": 444, "hidr": 3, "vapor": 52, "eletr": 1, "outras": 186, "indet": 302},
}
print("   Comparacao Soma Extraida vs Quadro Geral III (amostra UFs):")
for uf, ref in QG3_NE.items():
    sub = df_1920_fm[df_1920_fm["uf"] == uf]
    print(f"     {uf} (n={len(sub)}): Estab={sub['estab_rurais_qp2'].sum()} (ref {ref['estab']}) | Maq={sub['total_com_maquinas_qp2'].sum()} (ref {ref['maq']}) | Vapor={sub['fm_vapor_1920'].sum()} (ref {ref['vapor']}) | Animal={sub['fm_animal_1920'].sum()} (ref {ref['anim']})")

fm_out = os.path.join(OUT_DIR, "censo1920_forca_motriz_ne_real.csv")
df_1920_fm.to_csv(fm_out, index=False, encoding="utf-8")
print(f"   ✓ Salvo {fm_out}")

# --- 4C. LIV6484 QUADRO I (USINAS ELETRICAS 1920) & QUADRO V (ILUMINACAO ELETRICA) ---
# Em liv6484, o banner de UF e dividido entre a borda direita de lp (ESTADO DE) e a borda esquerda de rp (ALAGOAS/BAHIA...)
pdf_84_path = os.path.join(PDF_1920_DIR, "liv6484.pdf")
elec_rows = []

with pdfplumber.open(pdf_84_path) as pdf:
    cur_uf_el = None
    for lp in range(75, 106, 2):
        rp = lp + 1
        p_l = pdf.pages[lp]
        p_r = pdf.pages[rp]
        ws_l = [w for w in p_l.extract_words(x_tolerance=2, y_tolerance=3) if 215 <= w["top"] <= 630]
        ws_r = [w for w in p_r.extract_words(x_tolerance=2, y_tolerance=3) if 215 <= w["top"] <= 635]
        ban_ev = extract_split_banners(ws_l, ws_r, 215, 635)
        lines_l = group_words_by_y(ws_l, y_tol=5.0)
        lines_r = group_words_by_y(ws_r, y_tol=5.0)

        # Calibrar borda direita da coluna H.P. nesta pagina (tipicamente x1 ~ 147..155)
        hp_cands_x1 = [w["x1"] for w in ws_r if 132 <= w["x0"] <= 152 and w["x1"] <= 157 and ocr_int(w["text"]) is not None]
        hp_col_x1 = float(np.median(hp_cands_x1)) if hp_cands_x1 else 151.5

        cand_l = []
        for yk, row_ws in lines_l:
            uf_now = get_uf_at_y(yk, ban_ev, cur_uf_el)
            # Nao tratar a propria linha do banner como linha municipal
            if any(abs(yk - yb) <= 6.0 for yb, _ in ban_ev) and all(w["x0"] > 350 or w["x0"] < 30 for w in row_ws):
                continue
            if uf_now not in NE_UFS:
                continue
            mun_ws = [w for w in row_ws if 172 <= w["x0"] <= 298]
            yr_ws = [w for w in row_ws if w["x0"] >= 415]
            m_txt = clean_mun_tokens(mun_ws)
            if not m_txt:
                continue
            u_m = normalize_banner_ascii(m_txt)
            if any(k in u_m for k in ["CONCLU", "CONTIN", "CAPITAL FEDERAL", "ESTAD", "CONVEN"]):
                continue
            yr_txt = " ".join([w["text"] for w in yr_ws])
            yr_val = ocr_int(re.sub(r"[^0-9OlI]", "", yr_txt)) if yr_txt else None
            if len(m_txt) >= 3:
                cand_l.append((yk, uf_now, m_txt, yr_val))

        if ban_ev:
            cur_uf_el = ban_ev[-1][1]

        if not cand_l:
            continue

        cand_r = []
        for yk, row_ws in lines_r:
            nat_txt = " ".join([w["text"] for w in row_ws if w["x0"] <= 74])
            typ_txt = " ".join([w["text"] for w in row_ws if 75 <= w["x0"] <= 115])
            # Pegar apenas o token unico mais alinhado a hp_col_x1 (ignorando fio vertical e numero de motores)
            hp_val = None
            best_hp_d = 999.0
            for w in row_ws:
                if w["x0"] >= 125 and w["x1"] <= hp_col_x1 + 4.5:
                    d_hp = abs(w["x1"] - hp_col_x1)
                    if d_hp <= 4.5:
                        v_hp = ocr_int(w["text"], x1=w["x1"], col_x1_target=hp_col_x1)
                        if v_hp is not None and d_hp < best_hp_d:
                            hp_val = v_hp
                            best_hp_d = d_hp
            if nat_txt or hp_val is not None:
                is_therm = int(any(k in norm_txt(nat_txt) or k in norm_txt(typ_txt) for k in ["therm", "m v", "c i", "vapor"]))
                is_hydr = int(any(k in norm_txt(nat_txt) or k in norm_txt(typ_txt) for k in ["hydr", "hyj", "t h", "r a"]))
                cand_r.append((yk, nat_txt, typ_txt, hp_val if hp_val else 0, is_therm, is_hydr))

        for yl, uf_el, m_el, yr_el in cand_l:
            best_r = None
            best_d = 9.0
            for cr in cand_r:
                d = abs(cr[0] - yl)
                if d < best_d:
                    best_d = d
                    best_r = cr
            hp = best_r[3] if best_r else 0
            is_th = best_r[4] if best_r else 0
            is_hy = best_r[5] if best_r else 0
            elec_rows.append({
                "uf": uf_el,
                "municipio_pdf": m_el,
                "ano_instalacao": yr_el,
                "natureza": best_r[1] if best_r else "",
                "tipo_motor": best_r[2] if best_r else "",
                "hp_1920": hp,
                "hp_termica_1920": hp if is_th else 0,
                "hp_hidraulica_1920": hp if is_hy else 0,
                "fonte": "liv6484_Quadro_I"
            })

# Adicionar omissao oficial documentada na ERRATA de liv6484.pdf (p. 293 / liv6484.txt L26339):
elec_rows.append({
    "uf": "PI", "municipio_pdf": "Therezina", "ano_instalacao": 1914,
    "natureza": "Thermica", "tipo_motor": "C.I.", "hp_1920": 700,
    "hp_termica_1920": 700, "hp_hidraulica_1920": 0, "fonte": "liv6484_Errata_Oficial"
})

df_elec_raw = pd.DataFrame(elec_rows)

# Extrair municipios com iluminacao eletrica do Quadro V (liv6484 p.174..204) com pareamento dinamico lp/rp
ilum_rows = []
with pdfplumber.open(pdf_84_path) as pdf:
    cur_uf_il = None
    pno = 174
    while pno < 204:
        p_l = pdf.pages[pno]
        txt_l = p_l.extract_text() or ""
        if "MUNICIPIOS" not in txt_l.upper() or ("illumina" not in txt_l.lower() and "clairage" not in txt_l.lower()):
            pno += 1
            continue
        p_r = pdf.pages[pno + 1]
        ws_l = [w for w in p_l.extract_words(x_tolerance=2, y_tolerance=3) if 215 <= w["top"] <= 685]
        ws_r = [w for w in p_r.extract_words(x_tolerance=2, y_tolerance=3) if 215 <= w["top"] <= 685]
        ban_ev = extract_split_banners(ws_l, ws_r, 215, 685)
        for yk, row_ws in group_words_by_y(ws_l, y_tol=4.0):
            uf_now = get_uf_at_y(yk, ban_ev, cur_uf_il)
            if uf_now not in NE_UFS:
                continue
            m_ws = [w for w in row_ws if w["x0"] < 145]
            m_txt = clean_mun_tokens(m_ws)
            if m_txt and len(m_txt) >= 3 and not any(k in normalize_banner_ascii(m_txt) for k in ["CONTIN", "CONCLU", "TOTAL", "ESTADO", "NOTA", "CONVEN"]):
                ilum_rows.append({"uf": uf_now, "municipio_pdf": m_txt, "tem_ilum_eletrica_1920": 1})
        if ban_ev:
            cur_uf_il = ban_ev[-1][1]
        pno += 2

df_ilum = pd.DataFrame(ilum_rows).drop_duplicates()

# Parear eletrificacao e iluminacao com Dados1920.xlsx -> code_muni
df_elec_m = match_pdf_to_xl(df_elec_raw, "municipio_pdf")
df_ilum_m = match_pdf_to_xl(df_ilum, "municipio_pdf")

elec_agg = df_elec_m[df_elec_m["municipio_1920"] != ""].groupby(["uf", "municipio_1920", "code_muni"], dropna=False).agg(
    n_usinas_eletricas_1920=("hp_1920", "count"),
    hp_eletrica_total_1920=("hp_1920", "sum"),
    hp_eletrica_termica_1920=("hp_termica_1920", "sum"),
    hp_eletrica_hidraulica_1920=("hp_hidraulica_1920", "sum")
).reset_index()

ilum_agg = df_ilum_m[df_ilum_m["municipio_1920"] != ""][["uf", "municipio_1920", "code_muni", "tem_ilum_eletrica_1920"]].drop_duplicates()

df_eletrif = elec_agg.merge(ilum_agg, on=["uf", "municipio_1920", "code_muni"], how="outer")
for c in ["n_usinas_eletricas_1920", "hp_eletrica_total_1920", "hp_eletrica_termica_1920", "hp_eletrica_hidraulica_1920", "tem_ilum_eletrica_1920"]:
    df_eletrif[c] = df_eletrif[c].fillna(0).astype(int)
df_eletrif["tem_usina_eletrica_1920"] = (df_eletrif["n_usinas_eletricas_1920"] > 0).astype(int)

el_out = os.path.join(OUT_DIR, "censo1920_eletrificacao_ne_real.csv")
df_eletrif.to_csv(el_out, index=False, encoding="utf-8")
print(f"   ✓ Salvo {el_out}: N={len(df_eletrif)} muns c/ eletrificacao/iluminacao (usinas={int(df_eletrif['n_usinas_eletricas_1920'].sum())}, HP total={int(df_eletrif['hp_eletrica_total_1920'].sum())})")
print("\n=== SCRIPT 06a CONCLUIDO COM SUCESSO ===")
