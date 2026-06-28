# SDEM working dictionary

This file documents the main SDEM variables used in this project.

It is not a replacement for the official INEGI descriptors. It is a project-specific working dictionary intended to make the analysis easier to understand, reproduce, and reuse.

The dictionary includes:

* the original ENOE variable name;
* the Spanish meaning of the variable;
* the English translation;
* official codes from the INEGI descriptors;
* observed values in the selected 2006 Q3 and 2023 Q3 files;
* the coding decision used in this project;
* notes about comparability across 2006 Q3 and 2023 Q3.

## General universe for INEGI pre-coded SDEM variables

In this document, "pre-coded variables" means variables already constructed by INEGI from the original questionnaire answers. Examples include `clase1`, `clase2`, `niv_ins`, and `anios_esc`.
The official descriptor states that pre-coded SDEM variables should be used with the following universe:

* `R_DEF = 00`
* `C_RES = 1 or 3`
* age from 15 to 98 years

In R, `R_DEF = 00` is read as numeric `0`.

Therefore, the cleaning rule will be:

```r
filter(
  r_def == 0,
  c_res %in% c(1, 3),
  eda >= 15,
  eda <= 98
)
```

This rule will be applied before using labor market pre-coded variables such as `clase1`, `clase2`, and related indicators.

---

## Variable: r_def

**Spanish label:** Resultado definitivo de la entrevista  
**English label:** Final interview result  

**Official information:**

In the SDEM table, `R_DEF` refers to the final interview result. The official descriptor states that, for pre-coded SDEM variables, the universe should use `R_DEF = 00`.

In R, `00` is read as numeric `0`.

**Codes observed in this project:**

- `0` = corresponds to official code `00`; valid universe required for pre-coded SDEM variables.
- `15` = observed final interview result code outside the required `R_DEF = 00` universe.

**Use:** Sample restriction.

**Coding decision:**

- Keep `0`.
- Exclude `15`.
- More generally, exclude any value different from `0`.

**Reason:**

The official descriptor defines the universe for pre-coded SDEM variables using `R_DEF = 00`. Since R reads `00` as numeric `0`, the analysis will keep `r_def == 0`.

---

## Variable: c_res

**Spanish label:** Condición de residencia
**English label:** Residence condition

**Codes:**

* `1` = Residente habitual / Usual resident
* `2` = Ausente definitivo / Permanent absentee
* `3` = Nuevo residente / New resident

**Use:** Sample restriction.

**Coding decision:**

* Keep `1` and `3`.
* Exclude `2`.

**Reason:**

The analysis should include people who are part of the current household population. A usual resident and a new resident belong to the current household. A permanent absentee does not belong to the current household universe for this analysis.

---

## Variable: eda

**Spanish label:** Edad
**English label:** Age

**Codes observed in this project:**

* Values from `0` to `99`
* Some missing values in the raw file

**Use:** Sample restriction, birth cohort construction, and regression controls.

**Coding decision:**

* For the main labor market analysis, keep ages 15 to 98.
* Age 99 is treated as a special code and excluded from the main analysis.
* Ages below 15 are excluded from the main labor market universe.

**Reason:**

The official universe for pre-coded SDEM variables uses ages 15 to 98.

---

## Variable: sex

**Spanish label:** Sexo
**English label:** Sex

**Codes:**

* `1` = Hombre / Male
* `2` = Mujer / Female

**Use:** Education indicators by sex, descriptive statistics, and regression controls.

**Coding decision:**

Create two readable labels:

```r
sex_label_es = case_when(
  sex == 1 ~ "Hombre",
  sex == 2 ~ "Mujer",
  TRUE ~ NA_character_
)

sex_label_en = case_when(
  sex == 1 ~ "Male",
  sex == 2 ~ "Female",
  TRUE ~ NA_character_
)
```

---

## Variable: nac_anio

**Spanish label:** Año de nacimiento
**English label:** Year of birth

**Codes observed in this project:**

* Calendar years
* `9999` appears as a special code

**Use:** Birth cohort construction.

**Coding decision:**

* Use valid calendar years.
* Treat `9999` and missing values as missing.
* Birth decade will be constructed from valid year of birth.

**Example:**

```r
birth_decade = floor(nac_anio / 10) * 10
```

---

## Variable: cs_p12

**Spanish label:** ¿Sabe leer y escribir un recado?
**English label:** Can read and write a note?

**Codes:**

* `1` = Sí / Yes
* `2` = No / No
* `9` = No sabe / Does not know
* `NA` = Not applicable or missing in the raw file

**Use:** Literacy and illiteracy indicators.

**Coding decision:**

```r
literate = case_when(
  cs_p12 == 1 ~ 1,
  cs_p12 == 2 ~ 0,
  TRUE ~ NA_real_
)

illiterate = case_when(
  cs_p12 == 1 ~ 0,
  cs_p12 == 2 ~ 1,
  TRUE ~ NA_real_
)
```

**Reason:**

Only clear yes/no answers are used to construct the literacy indicator. Code `9` and missing values are not treated as either literate or illiterate.

---

## Variable: cs_p13_1

**Spanish label:** Nivel escolar aprobado
**English label:** Highest school level attended or approved

**Use:** Schooling construction and validation.

**Coding decision:**

Use as a supporting variable to validate schooling. The main years-of-schooling variable will be `anios_esc`.

**Notes:**

This variable has categorical education-level codes. Because codes may be more complex than a simple numeric scale, it should be interpreted using the official descriptor.

---

## Variable: cs_p13_2

**Spanish label:** Grado aprobado dentro del nivel escolar
**English label:** Highest grade approved within school level

**Use:** Schooling construction and validation.

**Coding decision:**

Use as a supporting variable to validate schooling. The main years-of-schooling variable will be `anios_esc`.

**Notes:**

This variable should be interpreted together with `cs_p13_1`.

---

## Variable: niv_ins

**Spanish label:** Nivel de instrucción
**English label:** Education level

**Use:** Schooling validation and descriptive statistics.

**Coding decision:**

Use as a pre-coded education-level variable. It can be useful for checking broad education categories, but the main schooling measure will be `anios_esc`.

---

## Variable: anios_esc

**Spanish label:** Años de escolaridad
**English label:** Years of schooling

**Codes observed in this project:**

* Values from `0` to `99`

**Use:** Main schooling indicator.

**Coding decision:**

* Use values below `99` as valid years of schooling.
* Treat `99` as missing or special code.
* Use this variable for schooling averages by birth decade and sex.

**Planned recoding:**

```r
years_schooling = case_when(
  anios_esc < 99 ~ as.numeric(anios_esc),
  TRUE ~ NA_real_
)
```

---

## Variable: fac

**Spanish label:** Factor de expansión
**English label:** Expansion factor

**Available in:** 2006 Q3

**Use:** Survey weight for 2006.

**Coding decision:**

Use `fac` as the 2006 quarterly expansion factor.

---

## Variable: fac_tri

**Spanish label:** Factor de expansión trimestral
**English label:** Quarterly expansion factor

**Available in:** 2023 Q3

**Use:** Survey weight for 2023.

**Coding decision:**

Use `fac_tri` as the 2023 quarterly expansion factor.

**Reason:**

The project compares full quarters, so the quarterly expansion factor is the correct weight for the main analysis.

---

## Variable: fac_men

**Spanish label:** Factor de expansión mensual
**English label:** Monthly expansion factor

**Available in:** 2023 Q3

**Use:** Not used in the main analysis.

**Coding decision:**

Do not use `fac_men` for the main analysis.

**Reason:**

The assignment compares complete quarters, not individual calendar months.

---

## Variable: clase1

**Spanish label:** Clasificación de la población en PEA y PNEA
**English label:** Classification into labor force and non-labor force

**Codes:**

* `1` = Población económicamente activa / Labor force
* `2` = Población no económicamente activa / Not in labor force
* `0` = Outside universe or not applicable, based on observed data

**Use:** Labor force participation indicators.

**Coding decision:**

Use after applying the official SDEM universe filter:

```r
r_def == 0
c_res %in% c(1, 3)
eda >= 15
eda <= 98
```

---

## Variable: clase2

**Spanish label:** Clasificación de la población ocupada, desocupada, disponible y no disponible
**English label:** Classification into employed, unemployed, available, and not available

**Codes:**

* `1` = Población ocupada / Employed
* `2` = Población desocupada / Unemployed
* `3` = Disponible / Available
* `4` = No disponible / Not available
* `0` = Outside universe or not applicable, based on observed data

**Use:** Employment, unemployment, and labor status indicators.

**Coding decision:**

Use after applying the official SDEM universe filter.

Planned derived variables:

```r
employed = case_when(
  clase2 == 1 ~ 1,
  clase2 %in% c(2, 3, 4) ~ 0,
  TRUE ~ NA_real_
)

unemployed = case_when(
  clase2 == 2 ~ 1,
  clase2 == 1 ~ 0,
  TRUE ~ NA_real_
)
```

---

## Variable: hrsocup

**Spanish label:** Horas ocupadas
**English label:** Hours worked

**Use:** Labor indicators and Mincerian regressions.

**Coding decision:**

* For descriptive labor indicators, use carefully after applying the labor-market sample.
* For wage regressions, keep only positive hours worked.

**Planned regression restriction:**

```r
hrsocup > 0
```

---

## Variable: ingocup

**Spanish label:** Ingreso por ocupación
**English label:** Labor income

**Use:** Labor income indicators and Mincerian regressions.

**Coding decision:**

* For wage regressions, keep only positive labor income.
* Zero income should not be used in log-income regressions.

**Planned regression restriction:**

```r
ingocup > 0
```

**Planned outcome:**

```r
log_labor_income = log(ingocup)
```

---

## Working notes

This dictionary is a living document. It will be updated as the cleaning and analysis scripts are written.

Before using any variable in final tables or regressions, its coding should be checked against the official descriptor.
