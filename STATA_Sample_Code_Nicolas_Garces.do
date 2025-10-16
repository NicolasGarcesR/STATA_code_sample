/*********************************************************************************************************/
/*                                                  RCT ANALYSIS                                         */
/*                                            NICOLAS GARCES RODRIGUEZ                                   */
/*			                                  LAST UPDATE: 02/07/2023                                    */
/*********************************************************************************************************/
/**********************************************************************************************************/
*Description: This code process the endline data and estimates the RCT results.
*Data requirements : A634_SEC_1_MATRIZ_IDENTIFICACION.xlsx, key.dta (randomization cluster from baseline)
* Controles.dta (control variables from the baseline), key_2.dta (Training assistance) 
*Disclaimer: Data is confidential and it cannot be publicly shared until 2025. Only the main researchers 
*have access.
/**********************************************************************************************************/
/* Housekeeping */
clear all
set more off
global DIR "~/Desktop/DATOS_SECONDLINE" // Adjust path as needed

/* Import Endline Data */
import excel "$DIR/A634_SEC_1_MATRIZ_IDENTIFICACION.xlsx", firstrow clear

/************************************************/
/*            DEFINING VARIABLES                */
/************************************************/

/* TRUST INDEX */
local fcp_vars M1_3122 M1_3124 M1_3125 M1_3126
foreach var of local fcp_vars {
    gen fcp_`var' = cond(`var' == 1, 5, cond(`var' == 2, 1, cond(`var' == 3, 0, .)))
}
gen fcp_knowledge = rowtotal(fcp_*)

/* FCP Knowledge - Equally weighted sum */
gen fcp_knowledge = rowtotal(fcp_M1_3122 fcp_M1_3124 fcp_M1_3125 fcp_M1_3126)

/* Financial TRUST - Rename and calculate Trust Index */
rename (M1_3127A M1_3127B M1_3127V M1_3127D M1_3127E M1_3127F) (t1 t2 t3 t4 t5 t6)
gen Trust_index = rowtotal(t1 t2 t3 t4 t5 t6)

/* DIRECT FINANCIAL TRUST - Efficient recoding and computation */
foreach var in M1_3129 M1_3130 {
    gen direct_trust_`var' = cond(`var' == 1, 5, cond(`var' == 2, 3, cond(`var' == 3, 1, 0)))
}
gen direct_trust_comp = rowmean(direct_trust_*)

/* FINANCIAL BEHAVIOR - Combine similar recoding tasks */
local behavior_vars M1_3134 M1_3133
foreach var of local behavior_vars {
    gen b_`var' = cond(`var' == 1, 5, cond(`var' == 2, 3, cond(`var' == 3, 1, 0)))
}
gen b_3 = cond(M1_3132 == 1, 5, cond(inlist(M1_3132, 2, 3), 1, 0))

/* General Trust */
rename (M1_3136A M1_3136B) (gen_t_1 gen_t_2)
gen gen_t_comp = rowtotal(gen_t_*)

/* Risk */
rename M1_3137 risk

/* FINANCIAL LITERACY */
gen fl_1 = cond(M1_3138 == 2, 5, cond(M1_3138 == 1, 1, 0))
gen fl_2 = cond(M1_3140 == 15000, 5, cond(M1_3140 != 15000, 1, cond(M1_3140 == 1, 0, .)))
gen fl_tot = rowtotal(fl_1 fl_2)

/* ABUSIVE PAST Experiences */
gen ab_victim = cond(M1_3143 == 1, 5, cond(M1_3143 == 2, 3, cond(M1_3143 == 3, 1, cond(inlist(M1_3143, 4, 5), 0, .))))

/* Intent to take-up */
gen ittu = cond(M1_3142 == 1, 5, cond(M1_3142 == 2, 1, cond(M1_3142 == 3, 0, .)))

/* Empowerment Index - Weighted composite score */
gen Empowerment_index = (rowtotal(t1 t2 t3 t4 t5 t6) + rowtotal(b_*) + fcp_knowledge + fl_tot) * 0.25

/************************************************/
/*             MISSINGS MANAGMENT               */
/************************************************/
* Attrition was low (60 farms) so missings wont be a big issue 
* We are keeping the observations that took this part of the questioner
* Either the head of household or the assistant to the training 

keep if t1 != . // This should gave us one observation per household

** SPECIAL CASE **

*In Rovira, two members of the same household assisted to the training session
* So they both took this part of the survey. As we knew the case, we drop one   
* of them by name.
drop if M1_102 == "DIVIER YOHANI CIFUENTES RUIZ" 


/************************************************/
/*    MERGE WITH GROUP ASSIGNMENT DUMMY         */
/************************************************/

* Here we merge the survey with the key of group assingment
sort NIM
merge 1:1 NIM using key.dta, nogen

* NOT MATCHED FROM USING: 60 (Attrition)

* Defining dummy for treatment
gen treat = 1 if Grupo_Tratamiento == "Tratamiento"
replace treat = 0 if Grupo_Tratamiento == "Control"

/************************************************/
/*         MERGE WITH CONTROL VARIABLES         */
/************************************************/

*These are variables collected at baseline 
merge 1:1 NIM using controles.dta, nogen

* NOT MATCHED FROM MASTER: 0 


/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/*                                        RCT RESULTS                                           */
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/
/************************************************************************************************/

/************************************************/
/*                    Balance                   */
/************************************************/

/************************/
/* Confounders balance  */
/************************/
*Randomization was done prior to knowning any level of trust in the sample
* So we needed to check if the counfunders where balnaced, otherwise we would need to add them in the regression 

iebaltab gen_t_comp risk fl_tot ab_victim, grpvar(Grupo_Tratamiento)savetex("$DIR/confounders.tex")

* BALANCE ON CONFOUNDERS, NO NEED TO INCLUDE CONTROL VARIABLES IN MAIN REGRESSION

/************************************/
/* Y variables in levels by groups  */
/************************************/
* Quick exploration on the main variables
preserve

collapse (mean) Trust_index Empowerment_index direct_trust, by(treat)
list

restore


/*******************************/
/*  Intention to Treat (ITT)   */
/*******************************/

/* Standardizing Variables */
local vars Trust_index Empowerment_index direct_trust direct_trust_2 direct_trust_comp
foreach var of local vars {
    egen `var'_ = std(`var')
}

/*********************/
/*   SIMPLE ITT      */
/*********************/

/* Regressions */
reg Trust_index_ treat, cluster(Gluster)
eststo ITT_Trust

reg Empowerment_index_ treat, cluster(Gluster)
est store ITT_Empowerment

reg direct_trust_ treat, cluster(Gluster)
est store ITT_DTrust

reg direct_trust_2_ treat, cluster(Gluster)
est store ITT_DTrust_2

reg direct_trust_comp_ treat, cluster(Gluster)
est store ITT_DTrust_comp

/* Graphs */
local graph_vars Trust_index Empowerment_index
foreach var of local graph_vars {
    twoway (histogram `var' if treat == 1, width(1) color(red%30)) ///
           (histogram `var' if treat == 0, width(1) color(blue%30) ///
           , legend(order(1 "Treated" 2 "Control")))
    graph export "$DIR/`var'.png", as(png) name("`var'") replace
}

/* ITT Table */
esttab ITT_Trust ITT_Empowerment ITT_DTrust_comp using $DIR/table1.tex, ///
    mtitles("Trust Index" "Empowerment Index" "Direct Trust Compiled") ///
    keep(treat _cons) star(* 0.10 ** 0.05 *** 0.01)

/************************/
/* ITT WITH CONTROLS    */
/************************/
foreach var of local vars {
    reg `var'_ treat gen_t_comp fl_tot risk ab_victim, cluster(Gluster)
    est store ITT_`var'_controls
}
esttab ITT_Trust_index_controls ITT_Empowerment_index_controls ITT_direct_trust_controls using $DIR/table2.tex, ///
    mtitles("Trust Index" "Empowerment Index" "Direct Trust") ///
    keep(treat _cons) star(* 0.10 ** 0.05 *** 0.01)

/***********************/
/* TAKE UP CREDIT      */
/***********************/
* Define Variables
gen M1_329 = cond(M1_329A == ., 2, M1_329A)

/* Aggregated Credit Levels */
gen tiene_credito = cond(rowtotal(M1_329 M1_334 M1_339 M1_344 M1_349 M1_354 M1_359 M1_364 M1_369 M1_374 M1_379) > 0, 1, 0)

/* Staged Credit Levels */
local credit_vars M1_330_1 M1_330_2 M1_335_1 M1_335_2 M1_340_1 M1_340_2 M1_345_1 M1_345_2 ///
                  M1_350_1 M1_350_2 M1_355_1 M1_355_2 M1_360_1 M1_360_2 M1_365_1 M1_365_2 ///
                  M1_370_1 M1_370_2 M1_375_1 M1_375_2 M1_380_1 M1_380_2
foreach var of local credit_vars {
    replace `var' = . if `var' == 0
}

/* Previous and Posterior Credit Levels */
gen tiene_credito_pre = cond(rowtotal(M1_330_1 M1_335_1 M1_340_1 M1_345_1 M1_350_1 M1_355_1 ///
                                      M1_360_1 M1_365_1 M1_370_1 M1_375_1 M1_380_1) > 0, 1, 0)
replace tiene_credito_pre = . if tiene_credito == .

gen tiene_credito_post = cond(rowtotal(M1_330_2 M1_335_2 M1_340_2 M1_345_2 M1_350_2 M1_355_2 ///
                                       M1_360_2 M1_365_2 M1_370_2 M1_375_2 M1_380_2) > 0, 1, 0)
replace tiene_credito_post = . if tiene_credito == .

/* Formal Credit Levels */
foreach level in pre post {
    gen formal_`level' = cond(rowtotal(M1_355_`level' M1_360_`level' M1_365_`level' M1_370_`level' M1_375_`level' M1_380_`level') > 0, 1, 0)
    replace formal_`level' = . if tiene_credito == .
}

/************************/
/* CREDIT BALANCE CHECK */
/************************/
logit tiene_credito treat, cluster(Gluster)
est store ITT_check

/*********************************/
/* CREDIT POST-TREATMENT TAKEUP */
/*********************************/
logit tiene_credito_post treat, cluster(Gluster)
est store ITT_Takeup_1

logit tiene_credito_post treat tiene_credito_pre tiene_credito_pre##treat, cluster(Gluster)
est store ITT_Takeup

/****************************************/
/* FORMAL CREDIT POST-TREATMENT TAKEUP */
/****************************************/
logit formal_post treat, cluster(Gluster)
est store ITT_Takeup_formal_1

logit formal_post treat formal_pre formal_pre##treat, cluster(Gluster)
est store ITT_Takeup_formal

/****************************************/
/*       INTENT TO TAKE-UP CREDIT       */
/****************************************/

/* Regression Analysis */
reg ittu treat, cluster(Gluster)
est store ITT_tu_1

reg ittu treat tiene_credito tiene_credito#treat, cluster(Gluster)
est store ITT_tu

/* Saving Results */
esttab ITT_Takeup_1 ITT_Takeup ITT_Takeup_formal_1 ITT_Takeup_formal ITT_tu_1 ITT_tu using $DIR/table4.tex, ///
    mtitles("Credit Take-Up" "Credit Take-Up (Formal)" "Intent to Take-Up") ///
    star(* 0.10 ** 0.05 *** 0.01)

/****************************************/
/*       TAKE-UP SAVINGS BEHAVIOR       */
/****************************************/

/* Define Savings Variable */
gen tiene_ahorro = rowmax(M1_301 M1_304 M1_307 M1_310 M1_313 M1_316)
replace tiene_ahorro = 0 if rowmin(M1_301 M1_304 M1_307 M1_310 M1_313 M1_316) == 2

/* Clean Stage Variables */
local savings_vars M1_302_1 M1_302_2 M1_305_1 M1_305_2 M1_308_1 M1_308_2 ///
                   M1_311_1 M1_311_2 M1_314_1 M1_314_2 M1_320_1 M1_320_2
foreach var of local savings_vars {
    replace `var' = . if `var' == 0
}

/* Previous and Posterior Savings Levels */
gen tiene_ahorro_pre = rowmax(M1_302_1 M1_305_1 M1_308_1 M1_311_1 M1_314_1 M1_320_1)
replace tiene_ahorro_pre = 0 if rowmin(M1_302_1 M1_305_1 M1_308_1 M1_311_1 M1_314_1 M1_320_1) == 0
replace tiene_ahorro_pre = . if tiene_ahorro == .

gen tiene_ahorro_post = rowmax(M1_302_2 M1_305_2 M1_308_2 M1_311_2 M1_314_2 M1_320_2)
replace tiene_ahorro_post = 0 if rowmin(M1_302_2 M1_305_2 M1_308_2 M1_311_2 M1_314_2 M1_320_2) == 0
replace tiene_ahorro_post = . if tiene_ahorro == .

/* Formal Savings Levels */
foreach level in pre post {
    gen formal_ahorro_`level' = rowmax(M1_305_`level' M1_308_`level' M1_311_`level' M1_314_`level' M1_320_`level')
    replace formal_ahorro_`level' = 0 if rowmin(M1_305_`level' M1_308_`level' M1_311_`level' M1_314_`level' M1_320_`level') == 0
    replace formal_ahorro_`level' = . if tiene_ahorro == .
}

/* Balance Check */
logit tiene_ahorro treat, cluster(Gluster)
est store ITT_check

/*********************************/
/* POST-TREATMENT SAVINGS TAKE-UP */
/*********************************/
logit tiene_ahorro_post treat tiene_ahorro_pre tiene_ahorro_pre##treat, cluster(Gluster)
est store ITT_Takeup

logit formal_ahorro_post treat formal_ahorro_pre formal_ahorro_pre##treat, cluster(Gluster)
est store ITT_Takeup_formal

/************************************************/
/* LOCAL AVERAGE TREATMENT EFFECTS (LATE)      */
/************************************************/

/* Merge Assistance Data */
merge 1:1 NIM using key_2.dta, nogen
replace late = cond(late == ., 0, late)

/* Define First Stage Variables */
gen d_r = real(dependance_ratio) // Dependency Ratio
gen group_treatment = (Tipo == "grupal") // Group Sessions
gen morning_treatment = (Hora == "am") // Morning Sessions

/* Estimate LATE */
foreach var in Trust_index Empowerment_index direct_trust {
    ivregress 2sls `var'_ (late = treat d_r dist_2_bank), cluster(Gluster)
    eststo LATE_`var'
}

/* Save LATE Results */
esttab LATE_Trust_index LATE_Empowerment_index LATE_direct_trust using $DIR/table_late.tex, ///
    mtitles("Trust Index" "Empowerment Index" "Direct Trust") star(* 0.10 ** 0.05 *** 0.01)

/****************************************/
/*      PREFERENCES EFFECTS ANALYSIS   */
/****************************************/

/* Define Preference Variables */
gen preferences_1 = cond(pref1 == "Formal", 1, 0)
gen preferences_2 = cond(pref2 == "Formal", 2, cond(pref2 == "Mixto", 1, 0))

/* ITT on Preferences */
logit preferences_1 treat, cluster(Gluster)
eststo ITT_pref
mlogit preferences_2 treat, cluster(Gluster)

/* Save Preferences Results */
esttab ITT_pref using $DIR/table_pref.tex, mtitles("Prefer Formal Credit (=1 if True)") star(* 0.10 ** 0.05 *** 0.01)

/****************************************/
/*         HETEROGENEOUS EFFECTS       */
/****************************************/

/* Merge Individual Characteristics */
egen id = concat(NIM MATRIZ_IDENTIFICACION__ID)
merge 1:1 id using sex.dta, nogen

/* Define Heterogeneous Variables */
gen female = cond(M1_108 == 2, 1, cond(M1_108 == 1, 0, cond(sexo == "Mujer", 1, 0)))
gen elder = cond(M1_105 >= 54, 1, 0)
gen f_l = cond(fl_tot >= 5, 1, 0)

/* Regressions for Heterogeneous Effects */
foreach het_var in female elder f_l {
    reg Trust_index_ treat `het_var' treat##`het_var', cluster(Gluster)
    est store ITT_Hetero_`het_var'
}

/* Save Heterogeneous Effects */
esttab ITT_Hetero_female ITT_Hetero_elder ITT_Hetero_f_l using $DIR/table3.tex, ///
    mtitles("Heterogeneous Effects by Variable") star(* 0.10 ** 0.05 *** 0.01)
