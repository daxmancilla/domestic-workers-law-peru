# Did Peru's 2020 domestic workers law formalise domestic work? Evidence from the ENAHO

Evaluation of Law 31047, published on 1 October 2020, which changed the employment regime of domestic workers in Peru. The law set the minimum wage (RMV) as the wage floor, required a written contract registered with the Ministry of Labour, doubled paid holidays and raised the statutory bonuses (gratificaciones) to a full monthly wage. The study estimates its effects on contracts, pension enrolment, formal employment, wages and working hours of women aged 18 to 64 working in private households, using Peru's National Household Survey (ENAHO) from 2015 to 2024.

The report (16 pages, in Spanish) is [`informe/Informe_Ley31047_trabajadoras_hogar_Dax_Mancilla.pdf`](informe/Informe_Ley31047_trabajadoras_hogar_Dax_Mancilla.pdf). Code comments and figure labels are also in Spanish.

## Main results

- The share of domestic workers with a written contract rose by 4.0 percentage points relative to the comparison group (wild bootstrap p-value 0.007), from 0.5% before the law. The increase appears after 2020 and grows over the years, but in 2024 only 6.1% of domestic workers reported having a contract, although the law requires one for all of them.
- Pension enrolment (+0.05 points, p = 0.965) and formal employment (-0.7 points, p = 0.690), which depends on employer-paid health insurance, did not change. More than nine in ten domestic workers remain informal.
- Hourly wages and the share paid at least the minimum wage were already rising faster than in the comparison group from 2015. A placebo with a fictitious law in 2017 gives similar effects, so the wage gains cannot be attributed to the law.
- The share working more than 48 hours a week fell by 7.3 points more than in the comparison group, mostly in Metropolitan Lima, but the estimate is not significant with the bootstrap (p = 0.114).
- Employment did not fall. There were about 355 thousand domestic workers a year in 2022-2024, close to the 354 thousand of 2015-2019, after a drop to 306 thousand in 2021.

![Event study: effect by year relative to 2019](resultados/figuras/F4_estudio_eventos.png)

![Outcomes of domestic workers and the comparison group, 2015-2024](resultados/figuras/F1_evolucion_indicadores.png)

## Data

INEI, *Encuesta Nacional de Hogares* (ENAHO), module 500 (employment and income), annual files for 2015-2019 and 2021-2024. 2020 is left out because it is the year of the pandemic and of the law. The microdata are public and can be downloaded from the [INEI microdata portal](https://proyectos.inei.gob.pe/microdatos/). They are not included in this repository.

Save each year's file as `datos_enaho/<year>/enaho01a-<year>-500.dta`, or point the environment variable `ENAHO_DIR` to a folder with that structure.

The analysis sample has 27,218 employed women aged 18 to 64 with at most complete secondary education: 6,787 domestic workers and 20,431 women in the comparison group.

## Method

The comparison group is women employed as private wage earners in firms of up to 10 workers with the same education levels. The difference-in-differences model is

$$y_{it} = \beta\,(\text{Domestic}_i \times \text{Post}_t) + \gamma\,\text{Domestic}_i + X_{it}'\delta + \mu_d + \tau_m + \varepsilon_{it}$$

where Post covers 2021-2024, $X_{it}$ includes age, age squared, education, urban area, Quechua, Aymara or Amazonian self-identification and being head of household, $\mu_d$ are department fixed effects and $\tau_m$ are fixed effects for the month and year of the interview.

Domestic workers are older than the comparison group and more concentrated in Lima, so each year the comparison group is reweighted by $p/(1-p)$, where $p$ is the propensity score of being a domestic worker. Weights are trimmed at the 99th percentile and multiplied by the survey expansion factor (Abadie, 2005; Sant'Anna and Zhao, 2020).

Standard errors are clustered by department. With only 25 clusters, conventional clustered errors can understate uncertainty, so inference relies on a restricted wild cluster bootstrap with Webb weights and 999 replications (Cameron, Gelbach and Miller, 2008; Webb, 2023).

The robustness checks drop the reweighting, change the comparison group (wage earners in firms of any size, or elementary occupations), drop 2021, add a linear trend for domestic workers and run the 2017 placebo. The report also estimates effects by subgroup (Metropolitan Lima and the rest of the country, ages 18-34 and 35-64, live-in and live-out workers).

## How to run

```r
install.packages(c("haven", "data.table", "sandwich", "lmtest", "ggplot2"))
```

Then, from the `codigo/` folder:

```
Rscript ejecutar_todo.R
```

Figures are saved in `resultados/figuras/` and the LaTeX tables in `informe/tablas/`. The report compiles with `pdflatex` from the `informe/` folder.

## Repository structure

```
domestic-workers-law-peru/
├── codigo/
│   ├── ejecutar_todo.R              # runs the whole pipeline in order
│   ├── 00_config.R                  # paths, minimum wage history, nominal wage function
│   ├── 01_preparar_datos.R          # reads ENAHO module 500 and builds the outcomes
│   ├── 02_ponderacion.R             # propensity score weights and balance
│   ├── 03_funciones_estimacion.R    # difference-in-differences and wild cluster bootstrap
│   ├── 04_descriptivos.R            # descriptive statistics and figures
│   ├── 05_estimaciones.R            # main estimates and event study
│   ├── 06_robustez.R                # robustness checks and placebo
│   ├── 07_heterogeneidad.R          # effects by subgroup
│   └── 08_tablas_latex.R            # tables for the report
├── datos_enaho/                     # ENAHO microdata (not tracked)
├── resultados/figuras/
└── informe/                         # report: LaTeX source, tables and PDF
```

## A note on wages

Wages are computed from the amount reported in `p524a1` and the pay frequency in `p523`, not from the INEI variable `i524a1`, which INEI deflates within each year and therefore cannot be compared with the nominal minimum wage.

## References

- Abadie, A. (2005). Semiparametric difference-in-differences estimators. *The Review of Economic Studies*, 72(1), 1-19.
- Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2008). Bootstrap-based improvements for inference with clustered errors. *The Review of Economics and Statistics*, 90(3), 414-427.
- Dinkelman, T. and Ranchhod, V. (2012). Evidence on the impact of minimum wage laws in an informal sector: Domestic workers in South Africa. *Journal of Development Economics*, 99(1), 27-45.
- Roth, J. (2022). Pretest with caution: Event-study estimates after testing for parallel trends. *American Economic Review: Insights*, 4(3), 305-322.
- Sant'Anna, P. H. C. and Zhao, J. (2020). Doubly robust difference-in-differences estimators. *Journal of Econometrics*, 219(1), 101-122.
- Webb, M. D. (2023). Reworking wild bootstrap-based inference for clustered errors. *Canadian Journal of Economics*, 56(3), 839-858.

The report cites the full list.

## Author

Dax Mancilla, economist. [github.com/daxmancilla](https://github.com/daxmancilla)
