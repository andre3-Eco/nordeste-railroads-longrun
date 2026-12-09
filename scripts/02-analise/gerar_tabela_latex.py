import pandas as pd

df = pd.read_csv("03-resultados/csv/tabela_inferencia_espacial_1936.csv")

def get_stars(pval):
    if pval < 0.01:
        return "***"
    elif pval < 0.05:
        return "**"
    elif pval < 0.10:
        return "*"
    return ""

def fmt(coef, se, pval):
    c_str = f"\\num{{{coef:.3f}}}"
    se_str = f"(\\num{{{se:.3f}}})"
    stars = get_stars(pval)
    return f"{c_str}{stars} {se_str}"

outcomes = ["log(pib_2021)", "log(pop_total_2022)", "adh_idhm_2010", "tx_urbanizacao_2010"]
methods = [
    ("hetero", "Heteroskedastic"),
    ("cluster", "State cluster"),
    ("conley_50", "Conley 50 km"),
    ("conley_100", "Conley 100 km"),
    ("conley_200", "Conley 200 km")
]

# extract F-stat and obs (should be same across methods for the same outcome)
f_stats = []
n_obs = []
for out in outcomes:
    sub = df[(df['outcome_var'] == out) & (df['tipo_inferencia'] == 'hetero')]
    if len(sub) > 0:
        f_stats.append(f"\\num{{{sub['F_stat_1estagio'].iloc[0]:.2f}}}")
        n_obs.append(str(int(sub['n_obs'].iloc[0])))
    else:
        f_stats.append("-")
        n_obs.append("-")

print("\\begin{table}[!htbp]")
print("\\centering")
print("\\tablefont")
print("\\standardtablespacing")
print("\\caption{Robustness of the 1936 railway treatment to alternative inference methods}")
print("\\label{tab:robustez_inferencia_espacial_1936}")
print("\\begin{tabular}{lcccc}")
print("\\toprule")
print("Inference method & Log GDP 2021 & Log population 2022 & MHDI 2010 & Urbanization 2010 \\\\")
print("\\midrule")

for m_key, m_name in methods:
    row = [m_name]
    for out in outcomes:
        sub = df[(df['outcome_var'] == out) & (df['tipo_inferencia'] == m_key)]
        if len(sub) > 0:
            coef = sub['coef'].iloc[0]
            se = sub['se'].iloc[0]
            pval = sub['p_valor'].iloc[0]
            row.append(fmt(coef, se, pval))
        else:
            row.append("-")
    print(" & ".join(row) + " \\\\")

print("\\midrule")
print("First-stage F & " + " & ".join(f_stats) + " \\\\")
print("Observations & " + " & ".join(n_obs) + " \\\\")
print("\\bottomrule")
print("\\end{tabular}")
print("\\begin{minipage}{0.95\\textwidth}")
print("\\tablenotefont \\textit{Notes:} Cells report IV coefficients and standard errors in parentheses. The treatment is real railway-buffer density accumulated through 1936, instrumented by synthetic LCP density for the same cut. All specifications include state fixed effects and climate, hydrographic, and soil controls and exclude MCAs that were network endpoints in 1936. Conley standard errors use MCA centroids and 50 km, 100 km, and 200 km cutoffs. *** p$<$0.01; ** p$<$0.05; * p$<$0.10.")
print("\\end{minipage}")
print("\\end{table}")
