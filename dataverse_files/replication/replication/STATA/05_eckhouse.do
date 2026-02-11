/*==============================================================
  Replicacion: Eckhouse (2022) AJPS
  Equivalente a: papers/Eckhouse_2022.R

  Y:      SHAREPT2
  D:      HASCOMPSTAT
  Unit:   AGENCY (string -> encode a numerico)
  Time:   YEAR (recodificado a factor numerico 1,2,3...)
  FE paper original: AGENCY + YEAR
  FE replicacion:    unit_num + year_num
  Cluster: ninguno en reportado (vce robust / hetero)
           unit_num en secciones 3-8
  Controles: ninguno
  drop.period: TRUE (eliminar unidades con 1 solo periodo)

  Valores de referencia R (eckhouse de summary.RData):
    reported:   0.013020  SE: 0.004016
    twfe:       0.012995  SE: 0.008725
    iw(SA):     0.016935  SE: 0.035263
    stack:      0.017088  SE: 0.017869
    cs_ny:      0.003599  SE: 0.010380
    cs_nv:            NA  SE:       NA
    didm:       0.006810  SE: 0.009790
    fect:       0.014490  boot_SE: 0.013618

  Paquetes necesarios:
    ssc install reghdfe
    ssc install ftools
    ssc install eventstudyinteract
    ssc install did_multiplegt_dyn
    ssc install csdid
    ssc install drdid
    ssc install did_imputation
==============================================================*/

clear all
set more off
cap set maxvar 32000

* --- Instalar paquetes si no existen ---
cap which reghdfe
if _rc ssc install reghdfe
cap which ftools
if _rc ssc install ftools
cap which eventstudyinteract
if _rc ssc install eventstudyinteract
cap which did_multiplegt_dyn
if _rc ssc install did_multiplegt_dyn
cap which csdid
if _rc ssc install csdid
cap which drdid
if _rc ssc install drdid
cap which did_imputation
if _rc ssc install did_imputation

* --- Ruta base ---
global path "C:/Users/Usuario/Downloads/dataverse_files/replication/replication"
cd "$path"


*==============================================================
* 0. CARGAR Y PREPARAR DATOS
*==============================================================

use "STATA/data_eckhouse.dta", clear

* AGENCY puede ser string, convertir a numerico si es necesario
cap confirm string variable AGENCY
if !_rc {
    encode AGENCY, gen(unit_num)
    drop AGENCY
}
else {
    gen unit_num = AGENCY
}

* YEAR: crear year_num como factor numerico (1,2,3,...)
* El codigo R hace: df[[time]] <- as.numeric(factor(df[[time]]))
* Para replicar, convertimos YEAR a factor numerico
cap confirm numeric variable YEAR
if !_rc {
    * YEAR es numerico, crear year_num como ranking
    egen year_num = group(YEAR)
}
else {
    * YEAR es string, encode y luego usar como numerico
    encode YEAR, gen(year_num)
}

* Variables principales
local Y "SHAREPT2"
local D "HASCOMPSTAT"

di "=== DATOS CARGADOS ==="
describe
summarize `Y' `D' YEAR year_num unit_num


*==============================================================
* 1. TWFE REPORTADO (FE del paper: AGENCY + YEAR, vce robust)
*    R: feols(SHAREPT2~HASCOMPSTAT|AGENCY+YEAR, vcov="hetero")
*==============================================================

reghdfe `Y' `D', absorb(unit_num year_num) vce(robust)

* Guardar con scalar
scalar rep_est = _b[`D']
scalar rep_se  = _se[`D']

di ""
di "=== 1. REPORTED TWFE ==="
di "Estimate: " rep_est
di "SE:       " rep_se
di "(R ref:    0.013020  SE: 0.004016)"


*==============================================================
* 2. PREPROCESAMIENTO (equivalente a data.preprocess en R)
*==============================================================

* 2a. Eliminar always-treated
bysort unit_num: egen treat_mean = mean(`D')
tab treat_mean
count if treat_mean == 1
di "Obs always-treated a eliminar: " r(N)
drop if treat_mean == 1
drop treat_mean

* 2b. drop.period: eliminar PERIODOS donde TODOS estan tratados
*     R: group_by(time) %>% mutate(treatment_mean = mean(D))
*        data <- data[which(data$treatment_mean < 1), ]
bysort year_num: egen _period_tmean = mean(`D')
tab year_num _period_tmean
di "Periodos a eliminar (todos tratados):"
count if _period_tmean >= 1
drop if _period_tmean >= 1
drop _period_tmean

* 2c. FirstTreat (primer periodo de tratamiento por unidad)
*     Usar year_num (factor numerico) para consistencia con R
gen _ts = year_num if `D' == 1
bysort unit_num: egen FirstTreat = min(_ts)
replace FirstTreat = 0 if missing(FirstTreat)
drop _ts

* 2d. Time_to_Treatment
gen rel_time = year_num - FirstTreat if FirstTreat > 0

* 2e. Indicador de unidad tratada
gen treat = (FirstTreat > 0)

* Verificar
tab FirstTreat treat, m
di "Obs restantes: " _N


*==============================================================
* 3. TWFE REPLICADO (sin always-treated, FE: unit + year)
*    Secciones 3-8 usan cluster a nivel de unidad
*==============================================================

reghdfe `Y' `D', absorb(unit_num year_num) cluster(unit_num)

scalar twfe_est = _b[`D']
scalar twfe_se  = _se[`D']

di ""
di "=== 3. TWFE REPLICADO ==="
di "Estimate: " twfe_est
di "SE:       " twfe_se
di "(R ref:    0.012995  SE: 0.008725)"


*==============================================================
* 4. SUN & ABRAHAM (Interaction Weighted)
*    R: sa.point.coef() -> feols(Y ~ sunab(FirstTreat, year, att=TRUE))
*    Stata: eventstudyinteract
*==============================================================

* Indicador de nunca tratado (control cohort)
gen never_treat = (FirstTreat == 0)

* Dummies de relative time (omitiendo -1)
summ rel_time if treat == 1
local tmin = r(min)
local tmax = r(max)
* Sin capar rango para coincidir con sunab() de R

* Generar dummies
local relvars ""
forvalues k = `tmin'/`tmax' {
    if `k' != -1 {
        gen _rt`=`k'+100' = (rel_time == `k')
        replace _rt`=`k'+100' = 0 if missing(_rt`=`k'+100')
        local relvars "`relvars' _rt`=`k'+100'"
    }
}

* Lista de solo los post (k >= 0) para referencia
local postvars ""
forvalues k = 0/`tmax' {
    local postvars "`postvars' _rt`=`k'+100'"
}

* Correr Sun & Abraham
eventstudyinteract `Y' `relvars', ///
    cohort(FirstTreat) control_cohort(never_treat) ///
    absorb(unit_num year_num) vce(cluster unit_num)

* ATT agregado: promedio PONDERADO por # obs tratadas en cada periodo
* Usar e(b_iw) y e(V_iw) de eventstudyinteract
local n_post = `tmax' + 1
matrix _sa_wts = J(`n_post', 2, 0)
local _row = 1
forvalues k = 0/`tmax' {
    qui count if rel_time == `k'
    matrix _sa_wts[`_row', 1] = `k' + 100
    matrix _sa_wts[`_row', 2] = r(N)
    local _row = `_row' + 1
}

mata:
    b = st_matrix("e(b_iw)")
    V = st_matrix("e(V_iw)")
    names = st_matrixcolstripe("e(b_iw)")
    wts = st_matrix("_sa_wts")

    w = J(1, cols(b), 0)
    total_n = 0
    for (j = 1; j <= rows(wts); j++) total_n = total_n + wts[j,2]

    for (i = 1; i <= cols(b); i++) {
        nm = strtrim(names[i, 2])
        if (substr(nm, 1, 3) == "_rt") {
            num = strtoreal(substr(nm, 4, .))
            if (num >= 100 & num < .) {
                for (j = 1; j <= rows(wts); j++) {
                    if (wts[j,1] == num) {
                        w[i] = wts[j,2] / total_n
                        break
                    }
                }
            }
        }
    }

    att = w * b'
    se_att = sqrt(w * V * w')

    st_numscalar("sa_est", att)
    st_numscalar("sa_se", se_att)
end
matrix drop _sa_wts

di ""
di "=== 4. SUN & ABRAHAM ==="
di "ATT: " sa_est
di "SE:  " sa_se
di "(R ref:    0.016935  SE: 0.035263)"

* Limpiar dummies
drop _rt* never_treat


*==============================================================
* 5. STACKED DID
*    R: stack.point.coef()
*==============================================================

tempfile maindata
save `maindata'

levelsof FirstTreat if FirstTreat > 0, local(cohorts)

tempfile stacked
local first_stack = 1

foreach g of local cohorts {
    use `maindata', clear
    keep if FirstTreat == `g' | FirstTreat == 0
    gen stack = `g'

    if `first_stack' == 1 {
        save `stacked', replace
        local first_stack = 0
    }
    else {
        append using `stacked'
        save `stacked', replace
    }
}

use `stacked', clear

* Nuevos IDs
egen st_unit = group(stack unit_num)
egen st_time = group(stack year_num)

reghdfe `Y' `D', absorb(st_unit st_time) cluster(st_unit)

scalar stack_est = _b[`D']
scalar stack_se  = _se[`D']

di ""
di "=== 5. STACKED DID ==="
di "Estimate: " stack_est
di "SE:       " stack_se
di "(R ref:    0.017088  SE: 0.017869)"

use `maindata', clear


*==============================================================
* 6. CALLAWAY & SANT'ANNA
*    R: cs.point.coef() -> att_gt() + aggte(type="simple")
*    Stata: csdid + estat simple
*==============================================================

* 6a. Not Yet Treated
scalar cs_ny_est = .
scalar cs_ny_se  = .
cap noi csdid `Y', ivar(unit_num) time(year_num) gvar(FirstTreat) notyet method(reg)
if _rc == 0 {
    estat simple
    * estat simple guarda en r(b) y r(V), NO en e(b)/e(V)
    matrix b_cs = r(b)
    matrix V_cs = r(V)
    scalar cs_ny_est = b_cs[1,1]
    scalar cs_ny_se  = sqrt(V_cs[1,1])
}

di ""
di "=== 6a. CS (Not Yet Treated) ==="
di "ATT: " cs_ny_est
di "SE:  " cs_ny_se
di "(R ref:    0.003599  SE: 0.010380)"


* 6b. Never Treated (puede no existir suficiente grupo de control)
scalar cs_nv_est = .
scalar cs_nv_se  = .
cap noi csdid `Y', ivar(unit_num) time(year_num) gvar(FirstTreat) method(reg)
if _rc == 0 {
    estat simple
    matrix b_cs2 = r(b)
    matrix V_cs2 = r(V)
    scalar cs_nv_est = b_cs2[1,1]
    scalar cs_nv_se  = sqrt(V_cs2[1,1])
}

di ""
di "=== 6b. CS (Never Treated) ==="
di "ATT: " cs_nv_est
di "SE:  " cs_nv_se
di "(R ref:    NA  SE: NA)"


*==============================================================
* 7. DID_M (did_multiplegt_dyn)
*    R: get.didm.results() con effects=15
*==============================================================

cap noi did_multiplegt_dyn `Y' unit_num year_num `D', ///
    effects(15) placebo(0) cluster(unit_num) graph_off

if _rc == 0 {
    scalar didm_est = .
    scalar didm_se  = .
    cap scalar didm_est = e(effect_average)
    cap scalar didm_se  = e(se_effect_average)
    if missing(scalar(didm_est)) {
        cap scalar didm_est = _b[Av_tot_eff]
        cap scalar didm_se  = _se[Av_tot_eff]
    }
    di "DID_M estimate capturado: " scalar(didm_est)
    ereturn list
}
else {
    scalar didm_est = .
    scalar didm_se  = .
}

di ""
di "=== 7. DID_M ==="
di "ATT: " didm_est
di "SE:  " didm_se
di "(R ref:    0.006810  SE: 0.009790)"


*==============================================================
* 8. IMPUTATION (Borusyak et al.)
*    R: fect.coef() -> fect(method="fe")
*==============================================================

* Nunca tratados necesitan FirstTreat = .
gen FT_imp = FirstTreat
replace FT_imp = . if FirstTreat == 0

cap noi did_imputation `Y' unit_num year_num FT_imp, pretrend(5) minn(0) autosample
if _rc == 0 {
    scalar fect_est = _b[tau]
    scalar fect_se  = _se[tau]
}
else {
    scalar fect_est = .
    scalar fect_se  = .
}

di ""
di "=== 8. IMPUTATION ==="
di "ATT: " fect_est
di "SE:  " fect_se
di "(R ref:    0.014490  boot_SE: 0.013618)"

drop FT_imp


*==============================================================
* 9. GUARDAR TODOS LOS RESULTADOS Y COMPARAR CON R
*==============================================================

preserve
clear
set obs 8

gen paper = "eckhouse"
gen str30 name = ""
gen double estimate = .
gen double se = .

replace name = "Reported"     in 1
replace name = "TWFE"         in 2
replace name = "Sun_Abraham"  in 3
replace name = "Stacked_DID"  in 4
replace name = "CS_NotYet"    in 5
replace name = "CS_Never"     in 6
replace name = "DID_M"        in 7
replace name = "Imputation"   in 8

replace estimate = scalar(rep_est)    in 1
replace estimate = scalar(twfe_est)   in 2
replace estimate = scalar(sa_est)     in 3
replace estimate = scalar(stack_est)  in 4
replace estimate = scalar(cs_ny_est)  in 5
replace estimate = scalar(cs_nv_est)  in 6
replace estimate = scalar(didm_est)   in 7
replace estimate = scalar(fect_est)   in 8

replace se = scalar(rep_se)    in 1
replace se = scalar(twfe_se)   in 2
replace se = scalar(sa_se)     in 3
replace se = scalar(stack_se)  in 4
replace se = scalar(cs_ny_se)  in 5
replace se = scalar(cs_nv_se)  in 6
replace se = scalar(didm_se)   in 7
replace se = scalar(fect_se)   in 8

* Valores de referencia R (eckhouse de summary.RData)
gen double r_est = .
gen double r_se  = .
replace r_est = 0.013020 in 1
replace r_est = 0.012995 in 2
replace r_est = 0.016935 in 3
replace r_est = 0.017088 in 4
replace r_est = 0.003599 in 5
* CS_Never = NA en R
replace r_est = 0.006810 in 7
replace r_est = 0.014490 in 8

replace r_se = 0.004016 in 1
replace r_se = 0.008725 in 2
replace r_se = 0.035263 in 3
replace r_se = 0.017869 in 4
replace r_se = 0.010380 in 5
* CS_Never = NA en R
replace r_se = 0.009790 in 7
replace r_se = 0.013618 in 8

gen double diff_est = estimate - r_est
gen double diff_se  = se - r_se
gen str5 match = "OK" if abs(diff_est) < 0.01
replace match = "CLOSE" if abs(diff_est) >= 0.01 & abs(diff_est) < 0.05
replace match = "DIFF" if abs(diff_est) >= 0.05 | missing(diff_est)

gen double lb = estimate - 1.96 * se
gen double ub = estimate + 1.96 * se
gen double z_score = estimate / se

save "$path/STATA/output/eckhouse_estimates.dta", replace

di ""
di "============================================"
di "  RESULTADOS FINALES: Eckhouse (2022)"
di "============================================"
list name estimate se z_score, clean

di ""
di "=== COMPARACION STATA vs R ==="
list name estimate r_est diff_est se r_se diff_se match, clean

di ""
di "=== Normalizados (coef / reported_se) para Figura 4 ==="
di "Reported (z):  " scalar(rep_est) / scalar(rep_se)
di "TWFE:          " scalar(twfe_est) / scalar(rep_se)
di "Sun&Abraham:   " scalar(sa_est) / scalar(rep_se)
di "Stacked DID:   " scalar(stack_est) / scalar(rep_se)
di "CS (NotYet):   " scalar(cs_ny_est) / scalar(rep_se)
di "CS (Never):    " scalar(cs_nv_est) / scalar(rep_se)
di "DID_M:         " scalar(didm_est) / scalar(rep_se)
di "Imputation:    " scalar(fect_est) / scalar(rep_se)

restore
