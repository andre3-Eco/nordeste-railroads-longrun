import pandas as pd
import numpy as np

df = pd.read_csv("03-resultados/csv/second_stage_multiraio.csv")
df = df[df['ano_tratamento'] == 1936]

def get_stars(pval):
    if pd.isna(pval): return ""
    if pval < 0.01: return "***"
    if pval < 0.05: return "**"
    if pval < 0.10: return "*"
    return ""

def fmt(row):
    if row.empty:
        return "-"
    coef = row['coeficiente'].iloc[0]
    se = row['erro_padrao'].iloc[0]
    pval = row['p_valor'].iloc[0]
    stars = get_stars(pval)
    return f"\\num{{{coef:.3f}}}{stars} (\\num{{{se:.3f}}})"

outcomes = [
    ("pibag_2021", "Agricultural GDP (2021)"),
    ("pibi_2021", "Industrial GDP (2021)"),
    ("pibse_2021", "Services GDP (2021)"),
    ("adh_idhm_2010", "MHDI (2010)"),
    ("adh_idhm_r_2010", "MHDI income (2010)")
]

radii = [
    ("densidade_buffer_real_5km_1936", "Buffer 5 km"),
    ("densidade_buffer_real_10km_1936", "Buffer 10 km"),
    ("densidade_buffer_real_20km_1936", "Buffer 20 km")
]

# Generate Table
print("\\begin{table}[!htbp]")
print("\\centering")
print("\\tablefont")
print("\\standardtablespacing")
print("\\caption{Robustness: second stage by buffer radius, treatment in 1936}")
print("\\label{tab:robustez_multirraios_1936}")
print("\\begin{tabular}{lccc}")
print("\\toprule")
print("Outcome & " + " & ".join([r[1] for r in radii]) + " \\\\")
print("\\midrule")

for out_col, out_label in outcomes:
    row_strs = [out_label]
    for rad_col, _ in radii:
        sub = df[(df['outcome_coluna'] == out_col) & (df['variavel_endogena'] == rad_col)]
        row_strs.append(fmt(sub))
    print(" & ".join(row_strs) + " \\\\")

# Bottom stats
print("\\midrule")
f_stats = ["First-stage F"]
obs = ["Observations"]
for rad_col, _ in radii:
    sub = df[df['variavel_endogena'] == rad_col]
    if len(sub) > 0:
        f_val = sub['F_stat_1estagio'].dropna().iloc[0]
        n_val = int(sub['n_observacoes'].dropna().iloc[0])
        f_stats.append(f"\\num{{{f_val:.2f}}}")
        obs.append(str(n_val))
    else:
        f_stats.append("-")
        obs.append("-")

print(" & ".join(f_stats) + " \\\\")
print(" & ".join(obs) + " \\\\")
print("\\bottomrule")
print("\\end{tabular}")
print("\\begin{minipage}{0.96\\textwidth}")
print("\\tablenotefont \\textit{Notes:} Cells report IV coefficients and standard errors in parentheses. In each column, the treatment is real railway-buffer density constructed with the indicated radius and instrumented by synthetic LCP density constructed with the same radius. All specifications include state fixed effects and climate, hydrographic, and soil controls; MCAs that were network endpoints in the treatment year are excluded. Sectoral GDP outcomes are in logarithms. The table uses the most recent outcome available for each series in the multiradius database. *** p$<$0.01; ** p$<$0.05; * p$<$0.10.")
print("\\end{minipage}")
print("\\end{table}")
