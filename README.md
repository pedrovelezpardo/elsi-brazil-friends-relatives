# In-person contact with friends and relatives and depressive symptoms in ELSI-Brazil

Analysis code and aggregate results for the article "In-Person Contact With Friends and Relatives and Depressive Symptoms Among Middle-Aged and Older Adults: A Preregistered Test in ELSI-Brazil", by Pedro Velez-Pardo and Daniela Parra-Dunoyer.

The study was registered on the Open Science Framework on December 23, 2026, before the file of Wave 3 was downloaded (https://doi.org/10.17605/OSF.IO/FSM5V). Waves 1 and 2 are exploratory, and Wave 3 is the registered test.

Comments in the code and column names in the result files are in Spanish. The tables below say in English what each file does.

## Data

This repository has no individual data. The terms of use of ELSI-Brazil do not allow users to share the files. Each user can download them after registering at https://elsi.cpqrr.fiocruz.br/en/. The folder `00_datos_crudos/` has a note with the expected file names, sizes, and hashes.

## Files

| File in `01_scripts/` | Purpose | Status |
|---|---|---|
| `00_correr_todo.sh` | Runs the numbered scripts in order | Registered |
| `01_preparar_datos.R` | Reads Waves 1 and 2, builds the variables, and writes the sample flow | Registered |
| `02_imputar.R` | Creates 20 imputed data sets per wave | Registered |
| `03_exploracion.R` | Runs all analyses in Waves 1 and 2 | Registered |
| `04_especificaciones.R` | Specification curve in Waves 1 and 2 | Registered |
| `05_potencia.R` | Expected precision and power in Wave 3 | Registered |
| `06_ensayo_ola3.R` | Rehearses the confirmatory analysis with a simulated Wave 3 | Registered |
| `07_caida_hogar.R` | Compares the usual model with the comparison within households | Registered |
| `confirmar_ola3.R` | Registered analysis of Wave 3 | Registered |
| `adicionales_ola3.R` | Two sensitivity analyses about data entry problems, written before the outcomes of Wave 3 were opened | Not registered |
| `posteriores_ola3.R` | Analyses without the count of conditions and by place, written after the results were known | Not registered, exploratory |
| `entre_unidades_tres_olas.R` | Splits the difference into its part within sampling units and its part between them, written after the results were known | Not registered, exploratory |
| `revision_tres_olas.R` | Compares having no friends with having no relatives, estimates Hypothesis 1 within and between sampling units, and computes its robustness value, written after the results were known | Not registered, exploratory |
| `descriptivos_tres_olas.R`, `residentes_tres_olas.R` | Descriptive tables of the article | Descriptive |
| `figura_tres_olas.R`, `figuras_articulo.R`, `tablas_articulo.py` | Figures and tables of the article, made only from `02_salidas/tablas/` | Presentation |
| `funciones/elsi.R` | Reads each wave and builds the variables | Registered, one line changed |
| `funciones/analisis.R` | Models, contrasts, imputation, pooled estimates, and robustness value | Registered |
| `funciones/simular.R` | Simulates a file in the format of Wave 3 | Registered |
| `pruebas/pruebas_rapidas.R` | Quick tests of the functions | Registered |
| `kit/` | Frozen copy of general functions for reading paths, tables, and figures | Registered. Some comments about other work were removed from `kit/analisis/contratos.R`, and its code is the same |

| Folder | Contents |
|---|---|
| `02_salidas/tablas/` | Aggregate results in CSV. Files that start with `ola3_` belong to Wave 3. In `ola3_posterior_estratos.csv`, the description of the three strata with fewer than 30 participants is left out. |
| `02_salidas/verificacion_independiente/` | A second program (`recalculo.R` for Waves 1 and 2 and `recalculo_ola3.R` for Wave 3), written from the text of the registration without access to the first program or its results, with the comparison of both. It also has the checks of labels, questions, and file structure that were run before the outcomes of Wave 3 were opened, and a second computation of two results of `revision_tres_olas.R`. |
| `03_plan/` | SHA-256 hashes of the registered code (`huellas_codigo_v1.txt`) and of the code closed before the outcomes were opened (`CODIGO_FINAL_OLA3.txt`), and the only difference between them in the registered files (`cambios_desde_el_registro.diff`). In this copy, 22 of the 23 files in the second list match their hashes. The other one is `kit/analisis/contratos.R`, for the reason given above. |

## How to run it

The analysis used R 4.6.1 with survey 4.5, mice 3.19.0, haven 2.5.5, ggplot2 4.0.3, and here 1.0.2. The presentation scripts also use Python 3.

1. Put the three Stata files in `00_datos_crudos/` with the names given there.
2. Run `./01_scripts/00_correr_todo.sh`. It takes about eight minutes with four cores and covers Waves 1 and 2 and the rehearsal with a simulated Wave 3.
3. Move the `ola3_*.csv` files out of `02_salidas/tablas/`. The program for Wave 3 stops if its results already exist.
4. Move `03_plan/CODIGO_FINAL_OLA3.txt` to another folder and write your own list with `./01_scripts/huellas_codigo.sh 03_plan/CODIGO_FINAL_OLA3.txt`. The programs for Wave 3 compare the code and the table of Waves 1 and 2 with that list and stop if something changed.
5. Run `Rscript 01_scripts/confirmar_ola3.R confirmar`. It takes about three minutes.
6. Run `adicionales_ola3.R`, `posteriores_ola3.R`, and the other scripts without a number with `Rscript`.

The random seed is 20261109. On December 23, 2026, we ran this repository from an empty folder with the files of Waves 1 and 2. All result files of those waves were identical to the ones published here. We did not repeat the registered analysis of Wave 3, which was run once.

## Use of artificial intelligence

The code was written and run with Claude (Anthropic; models Opus 5.6 and Haiku 5.5) under the supervision of the authors, who take responsibility for it.

## License and citation

The code has an MIT license. The aggregate results in `02_salidas/` have a CC BY 4.0 license. `CITATION.cff` says how to cite the repository. Please also cite ELSI-Brazil:

- Lima-Costa, M. F., de Andrade, F. B., Souza, P. R. B. de, Neri, A. L., Duarte, Y. A. de O., Castro-Costa, E., & de Oliveira, C. (2018). The Brazilian Longitudinal Study of Aging (ELSI-Brazil): Objectives and design. *American Journal of Epidemiology*, *187*(7), 1345–1353. https://doi.org/10.1093/aje/kwx387
- Lima-Costa, M. F., de Melo Mambrini, J. V., Bof de Andrade, F., de Souza, P. R. B., de Vasconcellos, M. T. L., Neri, A. L., Castro-Costa, E., Macinko, J., & de Oliveira, C. (2023). Cohort profile: The Brazilian Longitudinal Study of Ageing (ELSI-Brazil). *International Journal of Epidemiology*, *52*(1), e57–e65. https://doi.org/10.1093/ije/dyac132

## En español

Este repositorio trae el código y los resultados agregados del artículo sobre el contacto en persona con amigos y familiares y los síntomas depresivos en ELSI-Brazil. Las olas 1 y 2 son exploratorias y la 3 es la prueba registrada. Las bases no están aquí, porque las condiciones de uso no permiten compartirlas. Cada persona las descarga con su cuenta en el sitio de ELSI-Brazil. Para repetir el análisis se siguen los seis pasos de «How to run it».
