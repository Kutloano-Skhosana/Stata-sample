////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////2002//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
clear
cd "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\PCFA (satisfaction)\Satisfaction 2026 (Final)"
use "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\Public perception datasets\sabssm1_2002.dta"

******************************************************PUBLIC PERCEPTION******************************************************
*===============================================================================
* POLYCHORIC FACTOR ANALYSIS: HIV/AIDS GOVERNMENT RESPONSE SCALE
* Creates final binary political perception composite: 1 = Satisfied, 0 = Dissatisfied
*===============================================================================
* Create binary criticism variables where Disagree=0, Agree=1
* This creates a scale where higher scores indicate less criticism of government

//(cq17_3a: Political leaders are committed to controlling HIV/AIDS in South Africa)
codebook cq17_3a
gen gov_commit = 1 if inlist(cq17_3a,1,2)	//Agree = Satisfied
replace gov_commit = 0 if inlist(cq17_3a,4,5)	//Disagree = Dissatisfied
label define gov_commit 1 "Satisfied" 0 "Dissatisfied"
label val gov_commit gov_commit
label var gov_commit "Political leaders are committed to HIV control in South Africa"
tab gov_commit

//(cq17_3b: Political leaders publicly recognise the importance of HIV/AIDS)
codebook cq17_3b
gen gov_recog = 1 if inlist(cq17_3b,1,2)	//Agree = Satisfied
replace gov_recog = 0 if inlist(cq17_3b,4,5)	//Disagree = Dissatisfied
label define gov_recog 1 "Satisfied" 0 "Dissatisfied"
label val gov_recog gov_recog
label var gov_recog "Political leaders publicly recognise the importance of HIV/AIDS"
tab gov_recog

//(cq17_3c: The government allocates sufficient funds to control the spread of HIV infections)
codebook cq17_3c
gen gov_funds = 1 if inlist(cq17_3c,1,2)	//Agree = Satisfied
replace gov_funds = 0 if inlist(cq17_3c,4,5)	//Disagree = Dissatisfied
label define gov_funds 1 "Satisfied" 0 "Dissatisfied"
label val gov_funds gov_funds
label var gov_funds "The government allocates sufficient funds to control the spread of HIV infections"
tab gov_funds

* Note: Missing values (don't know/refused) remain as missing
* FACTOR ANALYSIS TO CONFIRM UNIDIMENSIONALITY
* Generate polychoric correlation matrix (appropriate for binary variables)
polychoric gov_commit gov_recog gov_funds
matrix R_poly = r(R)
factormat R_poly, n(`=r(N)') factors(1) ml
estat structure

/*
. polychoric gov_commit gov_recog gov_funds

Polychoric correlation matrix

            gov_commit   gov_recog   gov_funds
gov_commit           1
 gov_recog   .92528027           1
 gov_funds   .70380093    .7198628           1

. matrix R_poly = r(R)

. factormat R_poly, n(`=r(N)') factors(1) ml
(obs=4,541)
Iteration 0:  Log likelihood = -363.50438
Iteration 1:  Log likelihood = -.01234235
Iteration 2:  Log likelihood = -4.721e-09

Factor analysis/correlation                      Number of obs    =      4,541
    Method: maximum likelihood                   Retained factors =          1
    Rotation: (unrotated)                        Number of params =          3
                                                 Schwarz's BIC    =    25.2627
    Log likelihood = -4.72e-09                   (Akaike's) AIC   =          6
    --------------------------------------------------------------------------
         Factor  |   Eigenvalue   Difference        Proportion   Cumulative
    -------------+------------------------------------------------------------
        Factor1  |      2.39858            .            1.0000       1.0000
    --------------------------------------------------------------------------
    LR test: independent vs. saturated:  chi2(3)  = 1.2e+04 Prob>chi2 = 0.0000
    (the model with 1 factors is saturated)

Factor loadings (pattern matrix) and unique variances

    ---------------------------------------
        Variable |  Factor1 |   Uniqueness 
    -------------+----------+--------------
      gov_commit |   0.9511 |      0.0954  
       gov_recog |   0.9728 |      0.0536  
       gov_funds |   0.7400 |      0.4524  
    ---------------------------------------

. estat structure

Structure matrix: correlations between variables and common factors

    ------------------------
        Variable |  Factor1 
    -------------+----------
      gov_commit |   0.9511 
       gov_recog |   0.9728 
       gov_funds |   0.7400 
    ------------------------
*/

/*Bottom line interpretation:
The three items (gov_commit, gov_recog, gov_funds) all reflect a single underlying latent construct (call it "perceived government commitment to HIV response" or similar).

- gov_commit and gov_recog are near-perfect indicators of this construct.

- gov_funds also contributes but is less strongly aligned (more noise/uniqueness).
*/

* CREATE SATISFACTION SCALE (0–3, higher = MORE satisfied)
egen total_satisfaction = rowtotal(gov_commit gov_recog gov_funds), missing
label var total_satisfaction "Satisfaction Scale (0-3 items)"

sum total_satisfaction, detail

* Create a binary political perception variable (1 = Satisfied; 0 = Dissatisfied)
* Based on distribution: median = 2, mean = 1.98
* Using median split: 0-1 = Dissatisfied, 2-3 = Satisfied
gen political_perception = (total_satisfaction >= 2) if !missing(total_satisfaction)
* Label the final binary variable
label define perception 0 "Dissatisfied" 1 "Satisfied"
label values political_perception perception
label var political_perception "Government HIV Response Perception"

*Check the distributions
tab total_satisfaction
tab political_perception	//OUTCOME VARIABLE
sum total_satisfaction political_perception

********************************************************AGE******************************************************
tab cq1_1
recode cq1_1 (15/24=1 "15-24")(25/34=2 "25-34")(35/49=3 "35-49")(50/max=4 "50+"), gen(agecat1)
label var agecat1 "Age"
tab agecat1

*******************************************************SEX*******************************************************
codebook cq1_2
clonevar sex1 = cq1_2
label var sex1 "Sex"
tab sex1

*******************************************************RACE*******************************************************
codebook cq1_3
recode cq1_3 (1=1 "Black African")(2=2 "White")(3=3 "Coloured")(4=4 "Indian/Asian")(5=.), gen(race1)
label var race1 "Race"
tab race1

*******************************************************PROVINCE*******************************************************
codebook cprov
clonevar province1 = cprov
label var province1 "Province"
tab province1

*******************************************************GEOTYPE*******************************************************
codebook geotypen
recode geotypen (1/2=1 "Urban")(3/4=2 "Rural"), gen(geotype1)
label var geotype1 "Locality"
tab geotype1

//use this for consistency
recode geotypen (1/2=1 "Urban")(3=2 "Rural informal (tribal)") (4=3 "Rural formal (farms)"), gen(geotype)
tab geotype, missing

********************************************************MARITAL STATUS********************************************************
tab cq4_3
recode cq4_3 (1/5=1 "Married")(6/9=2 "Not married")(10 999=.), gen(marstat1)
label var marstat1 "Marital status"
tab marstat1

***********************************************************HIGHEST EDUCATION LEVEL***********************************************************
/*tab cq1_12
recode cq1_12 (1=1 "No schooling")(2/4=2 "Some primary")(5/7=3 "Some secondary")(8=4 "Matric")(9/12=5 "Some tertiary")(999=.), gen(educat)
label var educat "Highest education level"
tab educat
*/

tab cq1_12
recode cq1_12 (1/4=1 "No schooling/Primary")(5/8=2 "Some secondary/Matric")(9/12=3 "Some tertiary")(999=.), gen(educat1)
label var educat1 "Highest education level"
tab educat1

**********************************************************EMPLOYMENT**********************************************************
tab cq1_21
recode cq1_21 (1/4 6 7=3 "Unemployed")(5 9/12=1 "Employed")(8=2 "Student")(13 999=.), gen(employ1)
label var employ1 "Employment status"
tab employ1

*Healthcare access
codebook cq18_6
recode cq18_6 (3 7=1 "Public healthcare facilities")(1/2 8=2 "Private healthcare facilities")(4 5/6 9=.), gen(healthaccs1)
label var healthaccs1 "Healthcare access"
tab healthaccs1

************************************************************HIV KNOWLEDGE************************************************************
/*How do people get HIV in South Africa?*/
//cq15_1b: Multiple sexual partners (sleeping around)
//cq15_1c: Lack of condom use
codebook cq15_1b
codebook cq15_1c

recode cq15_1b (1=1 "Yes") (.=2 "No"), gen(multipart)
label var multipart "Multiple sexual partners (sleeping around)"
tab multipart

recode cq15_1c (1=1 "Yes") (.=2 "No"), gen(condomuse)
label var condomuse "Lack of condom use"
tab condomuse

gen knowledge=.
replace knowledge=1 if multipart==1 & condomuse==1	//CORRECT ("YES")
replace knowledge=0 if multipart!=1 | condomuse!=1	//INCORRECT ("NO")
replace knowledge=. if multipart==. & condomuse==.
label var knowledge "Knowledge of HIV" 
label define knowledgelabel  1 "Yes" 0 "No"
label val knowledge knowledgelabel
tab knowledge,mi

***Reject all myths***********
//cq2_6a: There is a cure for HIV/AIDS
//cq2_6b: AIDS can be cured by having sex with a virgin
//cq2_6d: AIDS can be caused by witchcraft
codebook cq2_6a
codebook cq2_6b
codebook cq2_6d

gen cure_hiv = .
replace cure_hiv = 1 if inlist(cq2_6a, 1, 2)	// strongly agree, agree (CORRECT)
replace cure_hiv = 2 if inlist(cq2_6a, 4, 5)	// disagree, strongly disagree (INCORRECT)
label var cure_hiv "There is a cure for hiv/aids"
label define cure_hivlbl 1 "Yes" 2 "No"
label val cure_hiv cure_hivlbl
tab cure_hiv

gen aids_virgin = .
replace aids_virgin = 1 if inlist(cq2_6b, 1, 2)	// strongly agree, agree (INCORRECT)
replace aids_virgin = 2 if inlist(cq2_6b, 4, 5)	// strongly disagree, disagree (CORRECT)
label var aids_virgin "AIDS can be cured by having sex with a virgin"
label define aids_virginlbl 1 "Yes" 2 "No"
label val aids_virgin aids_virginlbl
tab aids_virgin

gen aids_witchcraft = .
replace aids_witchcraft = 1 if inlist(cq2_6d, 1, 2)	// strongly agree, agree (INCORRECT)
replace aids_witchcraft = 2 if inlist(cq2_6d, 4, 5)	// disagree, strongly disagree (CORRECT)
label var aids_witchcraft "AIDS can be caused by witchcraft"
label define aids_witchcraftlbl 1 "Yes" 2 "No"
label val aids_witchcraft aids_witchcraftlbl
tab aids_witchcraft

gen mythreject=.
replace mythreject=1 if cure_hiv==2 & aids_virgin==2 & aids_witchcraft==2	//CORRECT (no; no; no)
replace mythreject=0 if cure_hiv!=2 | aids_virgin!=2 | aids_witchcraft!=2	//INCORRECT (yes; yes; yes)
replace mythreject=. if cure_hiv==. & aids_virgin==. & aids_witchcraft==.
label define mythrejectlabel  1 "Yes (correct)" 0 "No (incorrect)"
label var mythreject "Rejected all 3 myths"
label val mythreject mythrejectlabel
tab mythreject

//COMBINE CORRECT KNOWLEDGE AND REJECTION OF MYTHS
gen know_myth=.
replace know_myth=1 if mythreject==1 & knowledge==1
replace know_myth=0 if mythreject!=1 | knowledge!=1
replace know_myth=. if mythreject==. | knowledge==.
label var know_myth "Correct Knowledge and Rejection of Myths"
label define know_mythlabel  1 "Yes" 0 "No"
label val know_myth know_mythlabel
tab know_myth

/**USE THIS ONE!!!!!!!!!!!!!! (MYTHS)
///KNOWLEDGE (2 questions)
*(1) cq2_6e: A baby can become HIV positive through breastfeeding
codebook cq2_6e
gen baby_hiv = .
replace baby_hiv = 1 if inlist(cq2_6e, 1, 2)	// strongly agree, agree (CORRECT)
replace baby_hiv = 0 if inlist(cq2_6e, 4, 5)	// disagree, strongly disagree (INCORRECT)
tab baby_hiv

*(2) cq2_6g: HIV causes AIDS
codebook cq2_6g
gen hiv_causes_aids = .
replace hiv_causes_aids = 1 if inlist(cq2_6g, 1, 2)	// strongly agree, agree (CORRECT)
replace hiv_causes_aids = 0 if inlist(cq2_6g, 4, 5)	// disagree, strongly disagree (INCORRECT)
tab hiv_causes_aids

//MYTH (3 questions)
*(1) cq2_6b: AIDS can be cured by having sex with a virgin
codebook cq2_6b
gen aids_virgin_myth = .
replace aids_virgin_myth = 1 if inlist(cq2_6b, 1, 2)	// agree (INCORRECT)
replace aids_virgin_myth = 0 if inlist(cq2_6b, 4, 5)	// disagree (CORRECT)
tab aids_virgin_myth

*(2) cq2_6c: HIV can be passed on by kissing
codebook cq2_6c
gen hiv_kissing = .
replace hiv_kissing = 1 if inlist(cq2_6c, 1, 2)	// strongly agree, agree (INCORRECT)
replace hiv_kissing = 0 if inlist(cq2_6c, 4, 5)	// disagree, strongly disagree (CORRECT)
tab hiv_kissing

*(3) cq2_6d: AIDS can be caused by witchcraft
codebook cq2_6d
gen aids_witchcraft = .
replace aids_witchcraft = 1 if inlist(cq2_6d, 1, 2)	// strongly agree, agree (INCORRECT)
replace aids_witchcraft = 0 if inlist(cq2_6d, 4, 5)	// disagree, strongly disagree (CORRECT)
tab aids_witchcraft

*HIV Knowledge & myth rejection variables ("baby_hiv, hiv_causes_aids, aids_virgin_myth, hiv_kissing, aids_witchcraft")
gen hivknwl1=.

*Incorrect knowledge & myth = anything wrong (myth belief OR missing fact)
replace hivknwl1 = 2 if baby_hiv != 1 | hiv_causes_aids != 1 | aids_virgin_myth != 0 | hiv_kissing != 0 | aids_witchcraft != 0

*Correct knowledge & myth = all correct answers simultaneously
replace hivknwl1 = 1 if baby_hiv == 1 & hiv_causes_aids == 1 & aids_virgin_myth == 0 & hiv_kissing == 0 & aids_witchcraft == 0

label define hivknwl1_lbl 1 "Correct knowledge" 2 "Incorrect knowledge"
label values hivknwl1 hivknwl1_lbl
label var hivknwl1 "Correct HIV knowledge & myth rejection"
tab hivknwl1
*/

************************************************************HIV TESTING************************************************************
tab cq8_1
gen hivtest=.
replace hivtest=1 if cq8_1==1	//yes (have tested)
replace hivtest=2 if cq8_1==2	//no (haven't tested)
label var hivtest "HIV testing (ever tested)"
label define hivtest 1 "Yes" 2 "No"
label val hivtest hivtest
tab hivtest

************************************************************HIV STATUS************************************************************
tab cresultr
recode cresultr (3=.)
rename cresultr hivstat1
label var hivstat1 "HIV status"
tab hivstat1

***************************************************************AGE (RESTRICTION)***************************************************************
tab cq1_1
rename cq1_1 age_q
tab age_q

***************************************************************VARIABLES***************************************************************
/*
political_perception

agecat1 sex1 race1 province1 geotype1 marstat1 educat1 employ1 healthaccs1 know_myth

age_q!=.
*/

***************************************************************TABOUT***************************************************************
svyset [iw=weight], strata(cprov) psu(ceanum)

tabout agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth political_perception if (age_q!=. & age_q>=15) using 2002satisfaction_2026.xls,c(row ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

***************************************************************OTHER VARIABLES***************************************************************

*WEIGHT
rename weight sabssm_weight
label var sabssm_weight "SABSSM weight"

*SAL
rename ceanum sal
label var sal "Small area layer"

*PERSON NUMBER
rename cpernum pers_no
label var pers_no "Person number"

*BARCODE
rename cbarcode barcode
label var barcode "Barcode identifier"

*SURVEY YEAR
gen sab_2002 = 2002
label var sab_2002 "Survey year"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*
sabssm_weight sal pers_no barcode sab_2002
*/

browse

***************************************************************KEEP VARIABLES OF INTEREST***************************************************************
keep agecat1 sex1 race1 province1 geotype1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth hivstat1 political_perception age_q sabssm_weight sal pers_no barcode sab_2002

*keep if age_q>=15 & age_q!=. /*suppressing this, will restrict on the tables and models */ 
save publpercpt_2002satis_2026.dta, replace
clear

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////2005//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

use "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\Public perception datasets\adultf SAB 2_2005.dta"

******************************************************PUBLIC PERCEPTION******************************************************

//(q13_1a: Political leaders are committed to controlling HIV/AIDS in South Africa)
codebook q13_1a
gen gov_commit = 1 if q13_1a == 1	//Agree = Satisfied
replace gov_commit = 0 if q13_1a == 2	//Disagree = Dissatisfied
label define gov_commit 1 "Satisfied" 0 "Dissatisfied"
label val gov_commit gov_commit
label var gov_commit "Political leaders are committed to HIV control in South Africa"
tab gov_commit

//(q13_1b: Political leaders publicly recognise the importance of HIV/AIDS)
codebook q13_1b
gen gov_recog = 1 if q13_1b == 1	//Agree = Satisfied
replace gov_recog = 0 if q13_1b == 2	//Disagree = Dissatisfied
label define gov_recog 1 "Satisfied" 0 "Dissatisfied"
label val gov_recog gov_recog
label var gov_recog "Political leaders publicly recognise the importance of HIV/AIDS"
tab gov_recog

//(q13_1c: The government allocates sufficient funds to control the spread of HIV infections)
codebook q13_1c
gen gov_funds = 1 if q13_1c == 1	//Agree = Satisfied
replace gov_funds = 0 if q13_1c == 2	//Disagree = Dissatisfied
label define gov_funds 1 "Satisfied" 0 "Dissatisfied"
label val gov_funds gov_funds
label var gov_funds "The government allocates sufficient funds to control the spread of HIV infections"
tab gov_funds

* Note: Missing values (don't know/refused) remain as missing
* FACTOR ANALYSIS TO CONFIRM UNIDIMENSIONALITY
* Generate polychoric correlation matrix (appropriate for binary variables)
polychoric gov_commit gov_recog gov_funds
matrix R_poly = r(R)
factormat R_poly, n(`=r(N)') factors(1) ml
estat structure

/*
. polychoric gov_commit gov_recog gov_funds

Polychoric correlation matrix

            gov_commit   gov_recog   gov_funds
gov_commit           1
 gov_recog   .89545765           1
 gov_funds   .65269756   .68466405           1

. matrix R_poly = r(R)

. factormat R_poly, n(`=r(N)') factors(1) ml
(obs=9,745)
Iteration 0:  Log likelihood = -750.40023
Iteration 1:  Log likelihood = -.16505467
Iteration 2:  Log likelihood = -4.595e-07

Factor analysis/correlation                      Number of obs    =      9,745
    Method: maximum likelihood                   Retained factors =          1
    Rotation: (unrotated)                        Number of params =          3
                                                 Schwarz's BIC    =    27.5535
    Log likelihood = -4.59e-07                   (Akaike's) AIC   =          6
  --------------------------------------------------------------------------
         Factor  |   Eigenvalue   Difference        Proportion   Cumulative
    -------------+------------------------------------------------------------
        Factor1  |      2.29197            .            1.0000       1.0000
    --------------------------------------------------------------------------
    LR test: independent vs. saturated:  chi2(3)  = 2.2e+04 Prob>chi2 = 0.0000
    (the model with 1 factors is saturated)

Factor loadings (pattern matrix) and unique variances

    ---------------------------------------
        Variable |  Factor1 |   Uniqueness 
    -------------+----------+--------------
      gov_commit |   0.9239 |      0.1464  
       gov_recog |   0.9692 |      0.0607  
       gov_funds |   0.7064 |      0.5009  
    ---------------------------------------

. estat structure

Structure matrix: correlations between variables and common factors

    ------------------------
        Variable |  Factor1 
    -------------+----------
      gov_commit |   0.9239 
       gov_recog |   0.9692 
       gov_funds |   0.7064 
    ------------------------

*/

/*Bottom line interpretation:
The three items (gov_commit, gov_recog, gov_funds) all reflect a single underlying latent construct (call it "perceived government commitment to HIV response" or similar).

- gov_commit and gov_recog are near-perfect indicators of this construct.

- gov_funds also contributes but is less strongly aligned (more noise/uniqueness).
*/

* ---------------------------------------------
* CREATE SATISFACTION SCALE (0–3, higher = MORE satisfied)
* ---------------------------------------------
egen total_satisfaction = rowtotal(gov_commit gov_recog gov_funds), missing
label var total_satisfaction "Satisfaction Scale (0-3 items)"

sum total_satisfaction, detail

* Create a binary political perception variable (1 = Satisfied; 0 = Dissatisfied)
* Based on distribution: median = 2, mean = 2.05
* Using median split: 0-1 = Dissatisfied, 2-3 = Satisfied
gen political_perception = (total_satisfaction >= 2) if !missing(total_satisfaction)
* Label the final binary variable
label define perception 0 "Dissatisfied" 1 "Satisfied"
label values political_perception perception
label var political_perception "Government HIV Response Perception"

*Check the distributions
tab total_satisfaction
tab political_perception	//OUTCOME VARIABLE
sum total_satisfaction political_perception

********************************************************AGE******************************************************
tab q1_1
recode q1_1 (15/24=1 "15-24")(25/34=2 "25-34")(35/49=3 "35-49")(50/max=4 "50+"), gen(agecat1)
label var agecat1 "Age"
tab agecat1

*******************************************************SEX*******************************************************
codebook q1_2
clonevar sex1 = q1_2
label var sex1 "Sex"
tab sex1

*******************************************************RACE*******************************************************
codebook q1_3
recode q1_3 (1=1 "Black African")(2=2 "White")(3=3 "Coloured")(4=4 "Indian/Asian")(5=.), gen(race1)
label var race1 "Race"
tab race1

*******************************************************PROVINCE*******************************************************
codebook province
label var province "Province"
rename province province1
tab province1

*******************************************************GEOTYPE*******************************************************
codebook geotype
recode geotype (1/2=1 "Urban")(3/4=2 "Rural"), gen(geotype1)
label var geotype1 "Locality"
tab geotype1

//use this for consistency with the other papers
recode geotype (1/2=1 "Urban")(3=2 "Rural informal (tribal)") (4=3 "Rural formal (farms)"), gen(geotypen)
tab geotypen, missing

drop geotype
rename geotypen geotype
label define geotype 1 "Urban"  2 "Rural informal (tribal)"  3 "Rural formal (farms)"
label values geotype geotype 
tab geotype, missing

********************************************************MARITAL STATUS********************************************************
tab marstat
recode marstat (2=1 "Married")(1 3/4=2 "Not married")(5=.), gen(marstat1)
label var marstat1 "Marital status"
tab marstat1

***********************************************************HIGHEST EDUCATION LEVEL***********************************************************
/*tab q1_7
recode q1_7 (1=1 "No schooling")(2/4=2 "Some primary")(5/7=3 "Some secondary")(8=4 "Matric")(9/11=5 "Some tertiary"), gen(educat)
label var educat "Highest education level"
tab educat
*/

tab q1_7
recode q1_7 (1/4=1 "No schooling/Primary")(5/8=2 "Some secondary/Matric")(9/11=3 "Some tertiary"), gen(educat1)
label var educat1 "Highest education level"
tab educat1

**********************************************************EMPLOYMENT**********************************************************
tab q1_14
recode q1_14 (1/4 6 7=3 "Unemployed")(5 9/12=1 "Employed")(8=2 "Student")(13=.), gen(employ1)
label var employ1 "Employment status"
tab employ1

*Healthcare access
tab1 q17_15a q17_15b q17_15c q17_15d
gen healthaccs1 = .
replace healthaccs1 = 1 if q17_15a ==1 | q17_15b ==1 | q17_15c == 1 | q17_15d == 1
replace healthaccs1 = 1 if q17_15a ==3 | q17_15b ==3 | q17_15c == 3 | q17_15d == 3
replace healthaccs1 = 2 if q17_15a ==2 | q17_15b ==2 | q17_15c == 2 | q17_15d == 2
replace healthaccs1 = 2 if q17_15a ==4 | q17_15b ==4 | q17_15c == 4 | q17_15d == 4
label define healthaccs1 1"Public healthcare facilities" 2"Private healthcare facilities", replace
label val healthaccs1 healthaccs1 
label var healthaccs1 "Healthcare access"
tab healthaccs1

************************************************************HIV KNOWLEDGE************************************************************
/*Do you agree or disagree with the following statements:*/
//q3_2e: HIV infection is prevented by using condoms
//q3_2f: You can reduce the risk of HIV by having fewer sexual partners
codebook q3_2e
codebook q3_2f

gen knowledge=.
replace knowledge=1 if q3_2e==1 & q3_2f==1	//CORRECT ("YES")
replace knowledge=0 if q3_2e!=1 | q3_2f!=1	//INCORRECT ("NO")
replace knowledge=. if q3_2e==. & q3_2f==.
label var knowledge "Knowledge of HIV" 
label define knowledgelabel  1 "Yes" 0 "No"
label val knowledge knowledgelabel
tab knowledge
tab knowledge,mi

***Reject all myths***
/*Do you agree or disagree with the following statements:*/
//q3_2a: There is a cure for AIDS
//q3_2b: AIDS is caused by witchcraft
//q3_2d: AIDS is cured by having sex with a virgin
codebook q3_2a
codebook q3_2b
codebook q3_2d

gen mythreject=.
replace mythreject=1 if q3_2a==2 & q3_2b==2 & q3_2d==2	//CORRECT (no; no; no)
replace mythreject=0 if q3_2a!=2 | q3_2b!=2 | q3_2d!=2	//INCORRECT (yes; yes; yes)
replace mythreject=. if q3_2a==. & q3_2b==. & q3_2d==.
label define mythrejectlabel  1 "Yes (correct)" 0 "No (incorrect)"
label var mythreject "Rejected all 3 myths"
label val mythreject mythrejectlabel
tab mythreject

//COMBINE CORRECT KNOWLEDGE AND REJECTION OF MYTHS
gen know_myth=.
replace know_myth=1 if mythreject==1 & knowledge==1
replace know_myth=0 if mythreject!=1 | knowledge!=1
replace know_myth=. if mythreject==. | knowledge==.
label var know_myth "Correct Knowledge and Rejection of Myths"
label define know_mythlabel  1 "Yes" 0 "No"
label val know_myth know_mythlabel
tab know_myth

/**USE THIS ONE!!!!!!!!!!!!!!
///KNOWLEDGE (2 questions)
*(1) q3_1d: Unprotected vaginal sex
codebook q3_1d
gen unprotected_hiv = .
replace unprotected_hiv = 1 if q3_1d==1	//agree ("YES")
replace unprotected_hiv = 0 if q3_1d==2	//disagree ("NO")
tab unprotected_hiv

*(2) q3_1f: From a mother to her unborn child
codebook q3_1f
gen momchild_hiv = .
replace momchild_hiv = 1 if q3_1f==1	//agree ("YES")
replace momchild_hiv = 0 if q3_1f==2	//disagree ("NO")
tab momchild_hiv

//MYTH (3 questions)
*(1) q3_2a: There is a cure for AIDS
codebook q3_2a
gen hiv_cure = .
replace hiv_cure = 1 if q3_2a==1	//agree ("YES") - INCORRECT
replace hiv_cure = 0 if q3_2a==2	//disagree ("NO") - CORRECT
tab hiv_cure

*(2) q3_2b: AIDS is caused by witchcraft
codebook q3_2b
gen aids_witchcraft = .
replace aids_witchcraft = 1 if q3_2b==1	//agree ("YES") - INCORRECT
replace aids_witchcraft = 0 if q3_2b==2	//disagree ("NO") - CORRECT
tab aids_witchcraft

*(3) q3_2d: AIDS is cured by having sex with a virgin
codebook q3_2d
gen aids_virgin_myth = .
replace aids_virgin_myth = 1 if q3_2d==1	//agree ("YES") - INCORRECT
replace aids_virgin_myth = 0 if q3_2d==2	//disagree ("NO") - CORRECT
tab aids_virgin_myth

*HIV Knowledge & myth rejection variables ("unprotected_hiv, momchild_hiv, hiv_cure, aids_virgin_myth, aids_witchcraft")
gen hivknwl1=.

*Incorrect knowledge & myth = anything wrong (myth belief OR missing fact)
replace hivknwl1 = 2 if unprotected_hiv != 1 | momchild_hiv != 1 | hiv_cure != 0 | aids_virgin_myth != 0 | aids_witchcraft != 0

*Correct knowledge & myth = all correct answers simultaneously
replace hivknwl1 = 1 if unprotected_hiv == 1 & momchild_hiv == 1 & hiv_cure == 0 & aids_virgin_myth == 0 & aids_witchcraft == 0

label define hivknwl1_lbl 1 "Correct knowledge" 2 "Incorrect knowledge"
label values hivknwl1 hivknwl1_lbl
label var hivknwl1 "Correct HIV knowledge & myth rejection"
tab hivknwl1
*/

************************************************************HIV TESTING************************************************************
tab q9_2
gen hivtest=.
replace hivtest=1 if q9_2==1	//yes (have tested)
replace hivtest=2 if q9_2==2	//no (haven't tested)
label var hivtest "HIV testing (ever tested)"
label define hivtest 1 "Yes" 2 "No"
label val hivtest hivtest
tab hivtest

************************************************************HIV STATUS************************************************************
codebook hivstat
rename hivstat hivstat1
label var hivstat1 "HIV status"
tab hivstat1

***************************************************************AGE (RESTRICTION)***************************************************************
tab q1_1
rename q1_1 age_q
tab age_q

***************************************************************VARIABLES***************************************************************
/*
political_perception

agecat1 sex1 race1 province1 geotype1 marstat1 educat1 
employ1 healthaccs1 hivknwl1

age_q!=. & age_q>=15
*/

***************************************************************TABOUT***************************************************************
svyset [iw=ibreal12], strata(province) psu(ea)

tabout agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth political_perception if (age_q!=. & age_q>=15) using 2005satisfaction_2026.xls,c(row ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

***************************************************************OTHER VARIABLES***************************************************************

*WEIGHT
rename ibreal12 sabssm_weight
label var sabssm_weight "SABSSM weight"

*SAL
rename ea sal
label var sal "Small area layer"

*PERSON NUMBER
rename pnresp pers_no
label var pers_no "Person number"

*BARCODE
label var barcode "Barcode identifier"

*SURVEY YEAR
gen sab_2005 = 2005
label var sab_2005 "Survey year"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*
sabssm_weight sal pers_no barcode sab_2002
*/

browse

***************************************************************KEEP VARIABLES OF INTEREST***************************************************************
keep agecat1 sex1 race1 province1 geotype1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth hivstat1 political_perception age_q sabssm_weight sal pers_no barcode sab_2005

*keep if age_q>=15 & age_q!=. /*suppressing this, will restrict on the tables and models */ 
save publpercpt_2005satis_2026.dta, replace
clear

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////2008//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

use "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\Public perception datasets\combinw1_2008.dta"

******************************************************PUBLIC PERCEPTION******************************************************

//(rq236a: Political leaders are committed to controlling HIV/AIDS in South Africa)
codebook rq236a
gen gov_commit = 1 if rq236a == 1	//Agree = Satisfied
replace gov_commit = 0 if rq236a == 2	//Disagree = Dissatisfied
label define gov_commit 1 "Satisfied" 0 "Dissatisfied"
label val gov_commit gov_commit
label var gov_commit "Political leaders are committed to HIV control in South Africa"
tab gov_commit

//(rq236b: Political leaders publicly recognise the importance of HIV/AIDS)
codebook rq236b
gen gov_recog = 1 if rq236b == 1	//Agree = Satisfied
replace gov_recog = 0 if rq236b == 2	//Disagree = Dissatisfied
label define gov_recog 1 "Satisfied" 0 "Dissatisfied"
label val gov_recog gov_recog
label var gov_recog "Political leaders publicly recognise the importance of HIV/AIDS"
tab gov_recog

//(rq236c: The government allocates sufficient funds to control the spread of HIV infections)
codebook rq236c
gen gov_funds = 1 if rq236c == 1	//Agree = Satisfied
replace gov_funds = 0 if rq236c == 2	//Disagree = Dissatisfied
label define gov_funds 1 "Satisfied" 0 "Dissatisfied"
label val gov_funds gov_funds
label var gov_funds "The government allocates sufficient funds to control the spread of HIV infections"
tab gov_funds

* Note: Missing values (don't know/refused) remain as missing
* FACTOR ANALYSIS TO CONFIRM UNIDIMENSIONALITY
* Generate polychoric correlation matrix (appropriate for binary variables)
polychoric gov_commit gov_recog gov_funds
matrix R_poly = r(R)
factormat R_poly, n(`=r(N)') factors(1) ml
estat structure

/*
 polychoric gov_commit gov_recog gov_funds

Polychoric correlation matrix

            gov_commit   gov_recog   gov_funds
gov_commit           1
 gov_recog   .87896559           1
 gov_funds   .66885632   .67355971           1

. matrix R_poly = r(R)

. factormat R_poly, n(`=r(N)') factors(1) ml
(obs=8,706)
Iteration 0:  Log likelihood = -628.47842
Iteration 1:  Log likelihood = -.00774459
Iteration 2:  Log likelihood = -6.379e-11

Factor analysis/correlation                      Number of obs    =      8,706
    Method: maximum likelihood                   Retained factors =          1
    Rotation: (unrotated)                        Number of params =          3
                                                 Schwarz's BIC    =    27.2153
    Log likelihood = -6.38e-11                   (Akaike's) AIC   =          6

    --------------------------------------------------------------------------
         Factor  |   Eigenvalue   Difference        Proportion   Cumulative
    -------------+------------------------------------------------------------
        Factor1  |      2.27053            .            1.0000       1.0000
    --------------------------------------------------------------------------
    LR test: independent vs. saturated:  chi2(3)  = 1.9e+04 Prob>chi2 = 0.0000
    (the model with 1 factors is saturated)

Factor loadings (pattern matrix) and unique variances

    ---------------------------------------
        Variable |  Factor1 |   Uniqueness 
    -------------+----------+--------------
      gov_commit |   0.9343 |      0.1272  
       gov_recog |   0.9408 |      0.1149  
       gov_funds |   0.7159 |      0.4874  
    ---------------------------------------

. estat structure

Structure matrix: correlations between variables and common factors

    ------------------------
        Variable |  Factor1 
    -------------+----------
      gov_commit |   0.9343 
       gov_recog |   0.9408 
       gov_funds |   0.7159 
    ------------------------
*/

/*Bottom line interpretation:
The three items (gov_commit, gov_recog, gov_funds) all reflect a single underlying latent construct (call it "perceived government commitment to HIV response" or similar).

- gov_commit and gov_recog are near-perfect indicators of this construct.

- gov_funds also contributes but is less strongly aligned (more noise/uniqueness).
*/

* ---------------------------------------------
* CREATE SATISFACTION SCALE (0–3, higher = MORE satisfied)
* ---------------------------------------------
egen total_satisfaction = rowtotal(gov_commit gov_recog gov_funds), missing
label var total_satisfaction "Satisfaction Scale (0-3 items)"

sum total_satisfaction, detail

* Create a binary political perception variable (1 = Satisfied; 0 = Dissatisfied)
* Based on distribution: median = 2, mean = 1.70
* Using median split: 0-1 = Dissatisfied, 2-3 = Satisfied
gen political_perception = (total_satisfaction >= 2) if !missing(total_satisfaction)
* Label the final binary variable
label define perception 0 "Dissatisfied" 1 "Satisfied"
label values political_perception perception
label var political_perception "Government HIV Response Perception"

*Check the distributions
tab total_satisfaction
tab political_perception	//OUTCOME VARIABLE
sum total_satisfaction political_perception

********************************************************AGE******************************************************
tab ageyrs
recode ageyrs (15/24=1 "15-24")(25/34=2 "25-34")(35/49=3 "35-49")(50/max=4 "50+")(0/14=.), gen(agecat1)
label var agecat1 "Age"
tab agecat1

*******************************************************SEX*******************************************************
codebook sex
clonevar sex1 = sex
tab sex1

*******************************************************RACE*******************************************************
codebook race
recode race (1=1 "Black African")(2=2 "White")(3=3 "Coloured")(4=4 "Indian/Asian")(5=.), gen(race1)
label var race1 "Race"
tab race1

*******************************************************PROVINCE*******************************************************
codebook prov
clonevar province1 = prov
label var province1 "Province"
tab province1

*******************************************************GEOTYPE*******************************************************
codebook geotype
recode geotype (1/2=1 "Urban")(3/4=2 "Rural"), gen(geotype1)
label var geotype1 "Locality"
tab geotype1

//use this for consistency with the other papers
recode geotype (1/2=1 "Urban")(3=2 "Rural informal (tribal)")(4=3 "Rural formal (farms)"), gen(geotypen)
tab geotypen, missing

drop geotype
rename geotypen geotype
label define geotype 1 "Urban"  2 "Rural informal (tribal)"  3 "Rural formal (farms)"
label values geotype geotype 
tab geotype, missing

********************************************************MARITAL STATUS********************************************************
tab rq104
recode rq104 (1/5=1 "Married")(6/10=2 "Not married")(11=.), gen(marstat1)
label var marstat1 "Marital status"
tab marstat1

***********************************************************HIGHEST EDUCATION LEVEL***********************************************************
/*tab educat
recode educat (0=1 "No schooling")(1/3=2 "Some primary")(4/5=3 "Some secondary")(6=4 "Matric")(7/max=5 "Some tertiary"), gen(educat1)
label var educat "Highest education level"
tab educat1
*/

tab educat
recode educat (0/3=1 "No schooling/Primary")(4/6=2 "Some secondary/Matric")(7/max=3 "Some tertiary"), gen(educat1)
label var educat1 "Highest education level"
tab educat1

**********************************************************EMPLOYMENT**********************************************************
tab rq106
recode rq106 (1/4 6 7=3 "Unemployed")(5 9/12=1 "Employed")(8=2 "Student")(0 13=.), gen(employ1)
label var employ1 "Employment status"
tab employ1

*Healthcare access
codebook rq114
recode rq114 (1 3=1 "Public healthcare facilities")(2 4=2 "Private healthcare facilities")(5/max=.), gen(healthaccs1)
label var healthaccs1 "Healthcare access"
tab healthaccs1

**USE THIS ONE!!!!!!!!!!!!!!
///KNOWLEDGE (2 questions)
/*(1) rq98e: To prevent HIV infection, a condom must be used for every round of sex
codebook rq98e
gen cdm_hiv = .
replace cdm_hiv = 1 if rq98e==1	//agree ("YES")
replace cdm_hiv = 0 if rq98e==2	//disagree ("NO")
tab cdm_hiv

*(2) rq98f: One can reduce the risk of HIV by having fewer sexual partners
codebook rq98f
gen sexpart_hiv = .
replace sexpart_hiv = 1 if rq98f==1	//agree ("YES")
replace sexpart_hiv = 0 if rq98f==2	//disagree ("NO")
tab sexpart_hiv

//MYTH (3 questions)
*(1) rq98a: There is a cure for AIDS
codebook rq98a
gen hiv_cure = .
replace hiv_cure = 1 if rq98a==1	//agree ("YES") - INCORRECT
replace hiv_cure = 0 if rq98a==2	//disagree ("NO") - CORRECT
tab hiv_cure

*(2) rq98c: HIV causes AIDS
codebook rq98c
gen hiv_aids = .
replace hiv_aids = 1 if rq98c==1	//agree ("YES") - INCORRECT
replace hiv_aids = 0 if rq98c==2	//disagree ("NO") - CORRECT
tab hiv_aids

*(3) rq98i: A person with HIV can look healthy
codebook rq98i
gen hiv_healthy = .
replace hiv_healthy = 1 if rq98i==1	//agree ("YES") - INCORRECT
replace hiv_healthy = 0 if rq98i==2	//disagree ("NO") - CORRECT
tab hiv_healthy

*HIV Knowledge & myth rejection variables ("cdm_hiv, sexpart_hiv, hiv_cure, hiv_aids, hiv_healthy")
gen hivknwl1=.

*Incorrect knowledge & myth = anything wrong (myth belief OR missing fact)
replace hivknwl1 = 2 if cdm_hiv != 1 | sexpart_hiv != 1 | hiv_cure != 0 | hiv_aids != 0 | hiv_healthy != 0

*Correct knowledge & myth = all correct answers simultaneously
replace hivknwl1 = 1 if cdm_hiv == 1 & sexpart_hiv == 1 & hiv_cure == 0 & hiv_aids == 0 & hiv_healthy == 0

label define hivknwl1_lbl 1 "Correct knowledge" 2 "Incorrect knowledge"
label values hivknwl1 hivknwl1_lbl
label var hivknwl1 "Correct HIV knowledge & myth rejection"
tab hivknwl1
*/

*****Q3_1B & G  Knowledge of HIV Prevention ****
//rq98e (To prevent HIV infection, a condom must be used for every round of sex)
//rq98f (One can reduce the risk of HIV by having fewer sexual partners)
gen knowledge=.
replace knowledge=1 if rq98e==1 & rq98f==1
replace knowledge=0 if rq98e!=1 | rq98f!=1
replace knowledge=. if rq98e==. & rq98f==.
label var knowledge "Knowledge of HIV" 
label define knowledgelabel  1 "Yes" 0 "No"
tab knowledge,mi

***Reject all myths***********
****rq98c HIV causes AIDS**
****rq98a There is a cure for AIDS****
****rq98i A person with HIV can look healthy****

gen mythreject=.
replace mythreject=1 if rq98a==2 & rq98c==1 &  rq98i==1
replace mythreject=0 if rq98a!=2 | rq98c!=1 |  rq98i!=1
replace mythreject=. if rq98a==. & rq98c==.  & rq98i==.
label define mythrejectlabel  1 "Yes" 0 "No"
label variable mythreject "Rejected all 3 myths"

/*****CORRECT KNOWLEDGE AND REJECTION OF MYTHS ************/
gen know_myth=.
replace know_myth=1 if mythreject==1 & knowledge==1
replace know_myth=0 if mythreject!=1 | knowledge!=1
replace know_myth=. if mythreject==. | knowledge==.
label variable know_myth "Correct Knowledge and Rejection of Myths"
label define know_mythlabel  1 "Yes" 0 "No"
label values know_myth know_mythlabel
tab know_myth

************************************************************HIV TESTING************************************************************
tab rq71
gen hivtest=.
replace hivtest=1 if rq71==1	//yes (have tested)
replace hivtest=2 if rq71==2	//no (haven't tested)
label var hivtest "HIV testing (ever tested)"
label define hivtest 1 "Yes" 2 "No"
label val hivtest hivtest
tab hivtest

************************************************************HIV STATUS************************************************************
codebook hivstat
recode hivstat (1=1)(0=2), gen(hivstat1)
label define hivstat1 1 "Positive" 2 "Negative"
label values hivstat1 hivstat1
label var hivstat1 "HIV status"
tab hivstat1

***************************************************************AGE (RESTRICTION)***************************************************************
tab ageyrs
rename ageyrs age_q
tab age_q

***************************************************************VARIABLES***************************************************************
/*

agecat1 sex1 race1 province1 geotype1 marstat1 educat1 employ1 healthaccs1 hivknwl1

age_q!=. & age_q>=15
*/

**************************************************************************TABOUT*********************************************************************
svyset [iw=bcreal12], strata(prov) psu(ea)
*svyset [iw=ibreal12], strata(prov) psu(ea)

tabout agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth political_perception if age_q!=. & age_q>=15 using 2008satisfaction_2026.xls,c(row ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

***************************************************************OTHER VARIABLES***************************************************************

*WEIGHT
rename bcreal12 sabssm_weight
label var sabssm_weight "SABSSM weight"

*SAL
rename ea sal
label var sal "Small area layer"

*PERSON NUMBER
rename persno pers_no
label var pers_no "Person number"

*BARCODE
label var barcode "Barcode identifier"

*SURVEY YEAR
gen sab_2008 = 2008
label var sab_2008 "Survey year"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*
sabssm_weight sal pers_no barcode sab_2002
*/

browse

***************************************************************KEEP VARIABLES OF INTEREST***************************************************************
keep agecat1 sex1 race1 province1 geotype1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth hivstat1 political_perception age_q sabssm_weight sal pers_no barcode sab_2008

*keep if age_q>=15 & age_q!=. /*suppressing this, will restrict on the tables and models */ 
save publpercpt_2008satis_2026.dta, replace
clear

//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////2012/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

use "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\Public perception datasets\2012 - Combined Weighted Data  PLUS VP  and LAG 28 November 2013 SAB 4.dta"

******************************************************PUBLIC PERCEPTION******************************************************
//(q3_4a: Political leaders are committed to controlling HIV/AIDS in South Africa)
codebook q3_4a
gen gov_commit = 1 if q3_4a == 1	//Agree = Satisfied
replace gov_commit = 0 if q3_4a == 2	//Disagree = Dissatisfied
label define gov_commit 1 "Satisfied" 0 "Dissatisfied"
label val gov_commit gov_commit
label var gov_commit "Political leaders are committed to HIV control in South Africa"
tab gov_commit

//(q3_4b: Political leaders publicly recognise the importance of HIV/AIDS)
codebook q3_4b
gen gov_recog = 1 if q3_4b == 1	//Agree = Satisfied
replace gov_recog = 0 if q3_4b == 2	//Disagree = Dissatisfied
label define gov_recog 1 "Satisfied" 0 "Dissatisfied"
label val gov_recog gov_recog
label var gov_recog "Political leaders publicly recognise the importance of HIV/AIDS"
tab gov_recog

//(q3_4c: The government allocates sufficient funds to control the spread of HIV infections)
codebook q3_4c
gen gov_funds = 1 if q3_4c == 1	//Agree = Satisfied
replace gov_funds = 0 if q3_4c == 2	//Disagree = Dissatisfied
label define gov_funds 1 "Satisfied" 0 "Dissatisfied"
label val gov_funds gov_funds
label var gov_funds "The government allocates sufficient funds to control the spread of HIV infections"
tab gov_funds

* Note: Missing values (don't know/refused) remain as missing
* FACTOR ANALYSIS TO CONFIRM UNIDIMENSIONALITY
* Generate polychoric correlation matrix (appropriate for binary variables)
polychoric gov_commit gov_recog gov_funds
matrix R_poly = r(R)
factormat R_poly, n(`=r(N)') factors(1) ml
estat structure

/*
polychoric gov_commit gov_recog gov_funds

Polychoric correlation matrix

            gov_commit   gov_recog   gov_funds
gov_commit           1
 gov_recog   .90628074           1
 gov_funds   .69624595    .7188571           1

. matrix R_poly = r(R)

. factormat R_poly, n(`=r(N)') factors(1) ml
(obs=19,367)
Iteration 0:  Log likelihood = -1487.4394
Iteration 1:  Log likelihood = -.10743298
Iteration 2:  Log likelihood = -8.252e-08

Factor analysis/correlation                      Number of obs    =     19,367
    Method: maximum likelihood                   Retained factors =          1
    Rotation: (unrotated)                        Number of params =          3
                                                 Schwarz's BIC    =     29.614
    Log likelihood = -8.25e-08                   (Akaike's) AIC   =          6

    --------------------------------------------------------------------------
         Factor  |   Eigenvalue   Difference        Proportion   Cumulative
    -------------+------------------------------------------------------------
        Factor1  |      2.36574            .            1.0000       1.0000
    --------------------------------------------------------------------------
    LR test: independent vs. saturated:  chi2(3)  = 4.8e+04 Prob>chi2 = 0.0000
    (the model with 1 factors is saturated)

Factor loadings (pattern matrix) and unique variances

    ---------------------------------------
        Variable |  Factor1 |   Uniqueness 
    -------------+----------+--------------
      gov_commit |   0.9369 |      0.1222  
       gov_recog |   0.9673 |      0.0643  
       gov_funds |   0.7431 |      0.4477  
    ---------------------------------------

. estat structure

Structure matrix: correlations between variables and common factors

    ------------------------
        Variable |  Factor1 
    -------------+----------
      gov_commit |   0.9369 
       gov_recog |   0.9673 
       gov_funds |   0.7431 
    ------------------------
*/

* ---------------------------------------------
* CREATE SATISFACTION SCALE (0–3, higher = MORE satisfied)
* ---------------------------------------------
egen total_satisfaction = rowtotal(gov_commit gov_recog gov_funds), missing
label var total_satisfaction "Satisfaction Scale (0-3 items)"

sum total_satisfaction, detail

* Create a binary political perception variable (1 = Satisfied; 0 = Dissatisfied)
* Based on distribution: median = 2, mean = 1.77
* Using median split: 0-1 = Dissatisfied, 2-3 = Satisfied
gen political_perception = (total_satisfaction >= 2) if !missing(total_satisfaction)
* Label the final binary variable
label define perception 0 "Dissatisfied" 1 "Satisfied"
label values political_perception perception
label var political_perception "Government HIV Response Perception"

*Check the distributions
tab total_satisfaction
tab political_perception	//OUTCOME VARIABLE
sum total_satisfaction political_perception

********************************************************AGE******************************************************
tab age
recode age (15/24=1 "15-24")(25/34=2 "25-34")(35/49=3 "35-49")(50/max=4 "50+")(0/17=.), gen(agecat1)
label var agecat1 "Age"
tab agecat1

*******************************************************SEX*******************************************************
codebook sex
clonevar sex1 = sex
label var sex1 "Sex"
tab sex1

*******************************************************RACE*******************************************************
codebook race
recode race (1=1 "Black African")(2=2 "White")(3=3 "Coloured")(4=4 "Indian/Asian")(5=.), gen(race1)
label var race1 "Race"
tab race1

*******************************************************PROVINCE*******************************************************
codebook province
clonevar province1 = province
label var province1 "Province"
tab province1

*******************************************************GEOTYPE*******************************************************
codebook geotype
recode geotype (1/2=1 "Urban")(3/4=2 "Rural"), gen(geotype1)
label var geotype1 "Locality"
tab geotype1

//use this for consistency
recode geotype (1/2=1 "Urban")(3=2 "Rural informal (tribal)") (4=3 "Rural formal (farms)"), gen(geotypen)
tab geotypen, missing

drop geotype
rename geotypen geotype
label define geotype 1 "Urban"  2 "Rural informal (tribal)"  3 "Rural formal (farms)"
label values geotype geotype 
tab geotype, missing

********************************************************MARITAL STATUS********************************************************
tab q1_7
recode q1_7 (1/2=1 "Married")(3/8=2 "Not married")(9 99=.), gen(marstat1)
label var marstat1 "Marital status"
tab marstat1

***********************************************************HIGHEST EDUCATION LEVEL***********************************************************
tab education
recode education (1=1 "No schooling/Primary")(2/3=2 "Some secondary/Matric")(4/max=3 "Some tertiary"), gen(educat1)
label var educat1 "Highest education level"
tab educat1

**********************************************************EMPLOYMENT**********************************************************
tab q1_13
recode q1_13 (1/4 6 7=3 "Unemployed")(5 9/12=1 "Employed")(8=2 "Student")(0 13 99=.), gen(employ1)
label var employ1 "Employment status"
tab employ1

*Healthcare access
tab q14_5
recode q14_5 (1/2=1 "Public healthcare facilities")(5 7/8=2 "Private healthcare facilities")(3 4 6 9 99=.), gen(healthaccs1)
label var healthaccs1 "Healthcare access"
tab healthaccs1

************************************************************HIV KNOWLEDGE************************************************************
//q3_1b: Can a person reduce the risk of HIV by having fewer sexual partners?
//q3_1g: Can a person reduce the risk of getting HIV by using a condom every time he/she has sex?
codebook q3_1b
codebook q3_1g

gen knowledge=.
replace knowledge=1 if q3_1b==1 & q3_1g==1	//CORRECT ("YES")
replace knowledge=0 if q3_1b!=1 | q3_1g!=1	//INCORRECT ("NO")
replace knowledge=. if q3_1b==. & q3_1g==.
label var knowledge "Knowledge of HIV" 
label define knowledgelabel  1 "Yes" 0 "No"
label val knowledge knowledgelabel
tab knowledge
tab knowledge,mi

***Reject all myths***********
//q3_1a: Can AIDS be cured?
//q3_1c: Can a healthy-looking person have HIV?
//q3_1f: Can a person get HIV by sharing food with someone who is infected?
codebook q3_1a
codebook q3_1c
codebook q3_1f

gen mythreject=.
replace mythreject=1 if q3_1a==2 & q3_1c==1 & q3_1f==2	//CORRECT (no; yes; no)
replace mythreject=0 if q3_1a!=2 | q3_1c!=1 | q3_1f!=2	//INCORRECT (yes; no; yes)
replace mythreject=. if q3_1a==. & q3_1c==. & q3_1f==.
label define mythrejectlabel  1 "Yes (correct)" 0 "No (incorrect)"
label var mythreject "Rejected all 3 myths"
label val mythreject mythrejectlabel
tab mythreject

//COMBINE CORRECT KNOWLEDGE AND REJECTION OF MYTHS
gen know_myth=.
replace know_myth=1 if mythreject==1 & knowledge==1
replace know_myth=0 if mythreject!=1 | knowledge!=1
replace know_myth=. if mythreject==. | knowledge==.
label var know_myth "Correct Knowledge and Rejection of Myths"
label define know_mythlabel  1 "Yes" 0 "No"
label val know_myth know_mythlabel
tab know_myth

************************************************************HIV TESTING************************************************************
tab q11_2
gen hivtest=.
replace hivtest=1 if q11_2==1	//yes (have tested)
replace hivtest=2 if q11_2==2	//no (haven't tested)
label var hivtest "HIV testing (ever tested)"
label define hivtest 1 "Yes" 2 "No"
label val hivtest hivtest
tab hivtest

************************************************************HIV STATUS***********************************************************
codebook hivstat
recode hivstat (1=1)(0=2), gen(hivstat1)
label define hivstat1 1 "Positive" 2 "Negative"
label values hivstat1 hivstat1
label var hivstat1 "HIV status"
tab hivstat1

***************************************************************AGE (RESTRICTION)***************************************************************
tab age
rename age age_q
tab age_q

***************************************************************VARIABLES***************************************************************
/*
political_perception

agecat1 sex1 race1 province1 geotype1 marstat1 educat1 employ1 healthaccs1 know_myth

age_q!=. & age_q>=15
*/

**************************************************************************TABOUT*********************************************************************
svyset [iw=ibreal12], strata(province) psu(ea)

*svyset [iw=ibreal12_tom], strata(province) psu(ea)

tabout agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth political_perception if age_q!=. & age_q>=15 using 2012satisfaction_2026.xls,c(row ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

***************************************************************OTHER VARIABLES***************************************************************

*WEIGHT
rename ibreal12 sabssm_weight
label var sabssm_weight "SABSSM weight"

*SAL
rename ea sal
label var sal "Small area layer"

*PERSON NUMBER
rename persno pers_no
label var pers_no "Person number"

*BARCODE
label var barcode "Barcode identifier"

*SURVEY YEAR
gen sab_2012 = 2012
label var sab_2012 "Survey year"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*
sabssm_weight sal pers_no barcode sab_2002
*/

browse

***************************************************************KEEP VARIABLES OF INTEREST***************************************************************
keep agecat1 sex1 race1 province1 geotype1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth hivstat1 political_perception age_q sabssm_weight sal pers_no barcode sab_2012

*keep if age_q>=15 & age_q!=. /*suppressing this, will restrict on the tables and models */ 
save publpercpt_2012satis_2026.dta, replace
clear

////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////2017/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

use "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\Public perception datasets\SABSSM2017_Combined.dta"

******************************************************PUBLIC PERCEPTION******************************************************

//(q2_7a: Political leaders are committed to controlling HIV/AIDS in South Africa)
codebook q2_7a
gen gov_commit = 1 if q2_7a == 1	//Agree = Satisfied
replace gov_commit = 0 if q2_7a == 2	//Disagree = Dissatisfied
label define gov_commit 1 "Satisfied" 0 "Dissatisfied"
label val gov_commit gov_commit
label var gov_commit "Political leaders are committed to HIV control in South Africa"
tab gov_commit

//(q2_7b: Political leaders publicly recognise the importance of HIV/AIDS)
codebook q2_7b
gen gov_recog = 1 if q2_7b == 1	//Agree = Satisfied
replace gov_recog = 0 if q2_7b == 2	//Disagree = Dissatisfied
label define gov_recog 1 "Satisfied" 0 "Dissatisfied"
label val gov_recog gov_recog
label var gov_recog "Political leaders publicly recognise the importance of HIV/AIDS"
tab gov_recog

//(q2_7c: The government allocates sufficient funds to control the spread of HIV infections)
codebook q2_7c
gen gov_funds = 1 if q2_7c == 1	//Agree = Satisfied
replace gov_funds = 0 if q2_7c == 2	//Disagree = Dissatisfied
label define gov_funds 1 "Satisfied" 0 "Dissatisfied"
label val gov_funds gov_funds
label var gov_funds "The government allocates sufficient funds to control the spread of HIV infections"
tab gov_funds

* Note: Missing values (don't know/refused) remain as missing
* FACTOR ANALYSIS TO CONFIRM UNIDIMENSIONALITY
* Generate polychoric correlation matrix (appropriate for binary variables)
polychoric gov_commit gov_recog gov_funds
matrix R_poly = r(R)
factormat R_poly, n(`=r(N)') factors(1) ml
estat structure

/*
polychoric gov_commit gov_recog gov_funds

Polychoric correlation matrix

            gov_commit   gov_recog   gov_funds
gov_commit           1
 gov_recog   .95926262           1
 gov_funds   .80409008   .83160483           1

. matrix R_poly = r(R)

. factormat R_poly, n(`=r(N)') factors(1) ml
(obs=28,747)
Iteration 0:  Log likelihood = -2554.7874
Iteration 1:  Log likelihood = -.81617308
Iteration 2:  Log likelihood = -4.223e-07

Factor analysis/correlation                      Number of obs    =     28,747
    Method: maximum likelihood                   Retained factors =          1
    Rotation: (unrotated)                        Number of params =          3
                                                 Schwarz's BIC    =    30.7989
    Log likelihood = -4.22e-07                   (Akaike's) AIC   =          6

    --------------------------------------------------------------------------
         Factor  |   Eigenvalue   Difference        Proportion   Cumulative
    -------------+------------------------------------------------------------
        Factor1  |      2.61662            .            1.0000       1.0000
    --------------------------------------------------------------------------
    LR test: independent vs. saturated:  chi2(3)  = 1.1e+05 Prob>chi2 = 0.0000
    (the model with 1 factors is saturated)

Factor loadings (pattern matrix) and unique variances

    ---------------------------------------
        Variable |  Factor1 |   Uniqueness 
    -------------+----------+--------------
      gov_commit |   0.9631 |      0.0725  
       gov_recog |   0.9960 |      0.0079  
       gov_funds |   0.8349 |      0.3029  
    ---------------------------------------

. estat structure

Structure matrix: correlations between variables and common factors

    ------------------------
        Variable |  Factor1 
    -------------+----------
      gov_commit |   0.9631 
       gov_recog |   0.9960 
       gov_funds |   0.8349 
    ------------------------
*/

/*Bottom line interpretation:
The three items (gov_commit, gov_recog, gov_funds) all reflect a single underlying latent construct (call it "perceived government commitment to HIV response" or similar).

- gov_commit and gov_recog are near-perfect indicators of this construct.

- gov_funds also contributes but is less strongly aligned (more noise/uniqueness).
*/

* ---------------------------------------------
* CREATE SATISFACTION SCALE (0–3, higher = MORE satisfied)
* ---------------------------------------------
egen total_satisfaction = rowtotal(gov_commit gov_recog gov_funds), missing
label var total_satisfaction "Satisfaction Scale (0-3 items)"

sum total_satisfaction, detail

* Create a binary political perception variable (1 = Satisfied; 0 = Dissatisfied)
* Based on distribution: median = 1, mean = 1.48
* Using median split: 0-1 = Dissatisfied, 2-3 = Satisfied
gen political_perception = (total_satisfaction >= 2) if !missing(total_satisfaction)
* Label the final binary variable
label define perception 0 "Dissatisfied" 1 "Satisfied"
label values political_perception perception
label var political_perception "Government HIV Response Perception"

*Check the distributions
tab total_satisfaction
tab political_perception	//OUTCOME VARIABLE
sum total_satisfaction political_perception

********************************************************AGE******************************************************
tab age_q
recode age_q (15/24=1 "15-24")(25/34=2 "25-34")(35/49=3 "35-49")(50/max=4 "50+")(0/14=.), gen(agecat1)
label var agecat1 "Age"
tab agecat1

*******************************************************SEX*******************************************************
codebook sex_q
clonevar sex1 = sex_q
label var sex1 "Sex"
tab sex1

*******************************************************RACE*******************************************************
codebook race_q
recode race_q (1=1 "Black African")(4=2 "White")(2=3 "Coloured")(3=4 "Indian/Asian")(5=.), gen(race1)
label var race1 "Race"
tab race1

*******************************************************PROVINCE*******************************************************
codebook province
clonevar province1 = province
label var province1 "Province"
tab province1

*******************************************************GEOTYPE*******************************************************
codebook geotype
label var geotype "Locality"
tab geotype

********************************************************MARITAL STATUS********************************************************
tab q1_4a
recode q1_4a (1=1 "Married")(2/4=2 "Not married"), gen(marstat1)
label var marstat1 "Marital status"
tab marstat1

***********************************************************HIGHEST EDUCATION LEVEL***********************************************************
tab q1_15c,nol
recode q1_15c (0/7=1 "No schooling/Primary")(8/12=2 "Some secondary/Matric")(13/15=3 "Some tertiary")(98=.), gen(educat1)
label var educat1 "Highest education level"
tab educat1

**********************************************************EMPLOYMENT**********************************************************
codebook q1_7
recode q1_7 (1/2=3 "Unemployed")(4=1 "Employed")(3=2 "Student")(5=.), gen(employ1)
label var employ1 "Employment status"
tab employ1

*2. Access to Information and Healthcare:
*Healthcare access
codebook q13_3
recode q13_3 (1/2=1 "Public healthcare facilities")(5 7/8=2 "Private healthcare facilities")(3/4 6 9 =.), gen(healthaccs1)
label var healthaccs1 "Healthcare access"
tab healthaccs1

************************************************************HIV KNOWLEDGE************************************************************
//q2_2b: Can a person reduce the risk of HIV by having fewer sexual partners?
//q2_2g: Can a person reduce the risk of getting HIV by using a condom every time he/she has sex?

codebook q2_2b
codebook q2_2g

gen knowledge=.
replace knowledge=1 if q2_2b==1 & q2_2g==1	//CORRECT ("YES")
replace knowledge=0 if q2_2b!=1 | q2_2g!=1	//INCORRECT ("NO")
replace knowledge=. if q2_2b==. & q2_2g==.
label var knowledge "Knowledge of HIV" 
label define knowledgelabel  1 "Yes" 0 "No"
label val knowledge knowledgelabel
tab knowledge
tab knowledge,mi

***Reject all myths***********
//q2_2a: Can AIDS be cured?
//q2_2c: Can a healthy-looking person have HIV?
//q2_2f: Can a person get HIV by sharing food with someone who is infected?
codebook q2_2a
codebook q2_2c
codebook q2_2f

gen mythreject=.
replace mythreject=1 if q2_2a==2 & q2_2c==1 & q2_2f==2	//CORRECT (no; yes; no)
replace mythreject=0 if q2_2a!=2 | q2_2c!=1 | q2_2f!=2	//INCORRECT (yes; no; yes)
replace mythreject=. if q2_2a==. & q2_2c==. & q2_2f==.
label define mythrejectlabel  1 "Yes (correct)" 0 "No (incorrect)"
label var mythreject "Rejected all 3 myths"
label val mythreject mythrejectlabel
tab mythreject

//COMBINE CORRECT KNOWLEDGE AND REJECTION OF MYTHS
gen know_myth=.
replace know_myth=1 if mythreject==1 & knowledge==1
replace know_myth=0 if mythreject!=1 | knowledge!=1
replace know_myth=. if mythreject==. | knowledge==.
label var know_myth "Correct Knowledge and Rejection of Myths"
label define know_mythlabel  1 "Yes" 0 "No"
label val know_myth know_mythlabel
tab know_myth

************************************************************HIV TESTING************************************************************
tab q9_2
gen hivtest=.
replace hivtest=1 if q9_2==1	//yes (have tested)
replace hivtest=2 if q9_2==2	//no (haven't tested)
label var hivtest "HIV testing (ever tested)"
label define hivtest 1 "Yes" 2 "No"
label val hivtest hivtest
tab hivtest

************************************************************HIV STATUS************************************************************
codebook hivstat
rename hivstat hivstat1
label var hivstat1 "HIV status"
tab hivstat1

***************************************************************AGE (RESTRICTION)***************************************************************
tab age_q

***************************************************************VARIABLES***************************************************************
/*
political_perception

agecat1 sex1 race1 province1 geotype1 marstat1 educat1 employ1 healthaccs1 know_myth

age_q!=. & age_q>=15
*/

**************************************************************************TABOUT*********************************************************************
svyset [iw=ibreal12_combined], strata(province) psu(sal)

tabout agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth political_perception if age_q!=. & age_q>=15 using 2017satisfaction_2026.xls,c(row ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

***************************************************************OTHER VARIABLES***************************************************************

*WEIGHT
rename ibreal12_combined sabssm_weight
label var sabssm_weight "SABSSM weight"

*SAL
label var sal "Small area layer"

*PERSON NUMBER
rename persno pers_no
label var pers_no "Person number"

*BARCODE
label var barcode "Barcode identifier"

*SURVEY YEAR
gen sab_2017 = 2017
label var sab_2017 "Survey year"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*
sabssm_weight sal pers_no barcode sab_2002
*/

browse

***************************************************************KEEP VARIABLES OF INTEREST***************************************************************
keep agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth hivstat1 political_perception age_q sabssm_weight sal pers_no barcode sab_2017

*keep if age_q>=15 & age_q!=. /*suppressing this, will restrict on the tables and models */ 
save publpercpt_2017satis_2026.dta, replace
clear

//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////2022/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

use "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\Public perception datasets\2022_Overall_Ind_20231121_weighted_Combined_SB6.dta"

******************************************************PUBLIC PERCEPTION******************************************************

//(q2_8a: Political leaders are committed to controlling HIV/AIDS in South Africa)
codebook q2_8a
gen gov_commit = 1 if q2_8a == 1	//Agree = Satisfied
replace gov_commit = 0 if q2_8a == 2	//Disagree = Dissatisfied
label define gov_commit 1 "Satisfied" 0 "Dissatisfied"
label val gov_commit gov_commit
label var gov_commit "Political leaders are committed to HIV control in South Africa"
tab gov_commit

//(q2_8b: Political leaders publicly recognise the importance of HIV/AIDS)
codebook q2_8b
gen gov_recog = 1 if q2_8b == 1	//Agree = Satisfied
replace gov_recog = 0 if q2_8b == 2	//Disagree = Dissatisfied
label define gov_recog 1 "Satisfied" 0 "Dissatisfied"
label val gov_recog gov_recog
label var gov_recog "Political leaders publicly recognise the importance of HIV/AIDS"
tab gov_recog

//(q2_8c: The government allocates sufficient funds to control the spread of HIV infections)
codebook q2_7c
gen gov_funds = 1 if q2_8c == 1	//Agree = Satisfied
replace gov_funds = 0 if q2_8c == 2	//Disagree = Dissatisfied
label define gov_funds 1 "Satisfied" 0 "Dissatisfied"
label val gov_funds gov_funds
label var gov_funds "The government allocates sufficient funds to control the spread of HIV infections"
tab gov_funds

* Note: Missing values (don't know/refused) remain as missing
* FACTOR ANALYSIS TO CONFIRM UNIDIMENSIONALITY
* Generate polychoric correlation matrix (appropriate for binary variables)
polychoric gov_commit gov_recog gov_funds
matrix R_poly = r(R)
factormat R_poly, n(`=r(N)') factors(1) ml
estat structure

/*
polychoric gov_commit gov_recog gov_funds

Polychoric correlation matrix

            gov_commit   gov_recog   gov_funds
gov_commit           1
 gov_recog   .95528321           1
 gov_funds   .86085296   .87698968           1

. matrix R_poly = r(R)

. factormat R_poly, n(`=r(N)') factors(1) ml
(obs=35,458)
Iteration 0:  Log likelihood = -2849.0315
Iteration 1:  Log likelihood = -.08009476
Iteration 2:  Log likelihood = -2.677e-09

Factor analysis/correlation                      Number of obs    =     35,458
    Method: maximum likelihood                   Retained factors =          1
    Rotation: (unrotated)                        Number of params =          3
                                                 Schwarz's BIC    =    31.4283
    Log likelihood = -2.68e-09                   (Akaike's) AIC   =          6

    --------------------------------------------------------------------------
         Factor  |   Eigenvalue   Difference        Proportion   Cumulative
    -------------+------------------------------------------------------------
        Factor1  |      2.70119            .            1.0000       1.0000
    --------------------------------------------------------------------------
    LR test: independent vs. saturated:  chi2(3)  = 1.4e+05 Prob>chi2 = 0.0000
    (the model with 1 factors is saturated)

Factor loadings (pattern matrix) and unique variances

    ---------------------------------------
        Variable |  Factor1 |   Uniqueness 
    -------------+----------+--------------
      gov_commit |   0.9684 |      0.0623  
       gov_recog |   0.9865 |      0.0268  
       gov_funds |   0.8890 |      0.2097  
    ---------------------------------------

. estat structure

Structure matrix: correlations between variables and common factors

    ------------------------
        Variable |  Factor1 
    -------------+----------
      gov_commit |   0.9684 
       gov_recog |   0.9865 
       gov_funds |   0.8890 
    ------------------------
*/

* ---------------------------------------------
* CREATE SATISFACTION SCALE (0–3, higher = MORE satisfied)
* ---------------------------------------------
egen total_satisfaction = rowtotal(gov_commit gov_recog gov_funds), missing
label var total_satisfaction "Satisfaction Scale (0-3 items)"

sum total_satisfaction, detail

* Create a binary political perception variable (1 = Satisfied; 0 = Dissatisfied)
* Based on distribution: median = 2, mean = 1.83
* Using median split: 0-1 = Dissatisfied, 2-3 = Satisfied
gen political_perception = (total_satisfaction >= 2) if !missing(total_satisfaction)
* Label the final binary variable
label define perception 0 "Dissatisfied" 1 "Satisfied"
label values political_perception perception
label var political_perception "Government HIV Response Perception"

*Check the distributions
tab total_satisfaction
tab political_perception	//OUTCOME VARIABLE
sum total_satisfaction political_perception

********************************************************AGE******************************************************
tab age_q
recode age_q (15/24=1 "15-24")(25/34=2 "25-34")(35/49=3 "35-49")(50/max=4 "50+")(0/14=.), gen(agecat1)
label var agecat1 "Age"
tab agecat1

*******************************************************SEX*******************************************************
codebook sex_q
clonevar sex1 = sex_q
label var sex1 "Sex"
tab sex1

*******************************************************RACE*******************************************************
codebook race_q
recode race_q (1=1 "Black African")(2=2 "White")(3=3 "Coloured")(4=4 "Indian/Asian"), gen(race1)
label var race1 "Race"
tab race1

*******************************************************PROVINCE*******************************************************
codebook province
clonevar province1 = province
label var province1 "Province"
tab province1

*******************************************************GEOTYPE*******************************************************
codebook geotype
label var geotype "Locality"
tab geotype

********************************************************MARITAL STATUS********************************************************
tab marstat
recode marstat (1=1 "Married")(2/4=2 "Not married"), gen(marstat1)
label var marstat1 "Marital status"
tab marstat1

***********************************************************HIGHEST EDUCATION LEVEL***********************************************************
tab q1_15
recode q1_15 (1/7=1 "No schooling/Primary")(8/12=2 "Some secondary/Matric")(13/15=3 "Some tertiary")(98=.), gen(educat1)
label var educat1 "Highest education level"
tab educat1

**********************************************************EMPLOYMENT**********************************************************
codebook q1_7
recode q1_7 (1/2=3 "Unemployed")(4=1 "Employed")(3=2 "Student")(5=.), gen(employ1)
label var employ1 "Employment status"
tab employ1

*3. Access to Information and Healthcare:
*Healthcare access
codebook q13_3
recode q13_3 (1/2=1 "Public healthcare facilities")(5 7/8=2 "Private healthcare facilities")(3/4 6 9 =.), gen(healthaccs1)
label var healthaccs1 "Healthcare access"
tab healthaccs1

************************************************************HIV KNOWLEDGE************************************************************
//q2_1b: Can a person reduce the risk of HIV by having fewer sexual partners?
//q2_1g: Can a person reduce the risk of getting HIV by using a condom every time he/she has sex?
codebook q2_1b
codebook q2_1g

gen knowledge=.
replace knowledge=1 if q2_1b==1 & q2_1g==1	//CORRECT ("YES")
replace knowledge=0 if q2_1b!=1 | q2_1g!=1	//INCORRECT ("NO")
replace knowledge=. if q2_1b==. & q2_1g==.
label var knowledge "Knowledge of HIV" 
label define knowledgelabel  1 "Yes" 0 "No"
label val knowledge knowledgelabel
tab knowledge
tab knowledge,mi

***Reject all myths***********
//q2_1a: Can AIDS be cured?
//q2_1c: Can a healthy-looking person have HIV?
//q2_1f: Can a person get HIV by sharing food with someone who is infected?
codebook q2_1a
codebook q2_1c
codebook q2_1f

gen mythreject=.
replace mythreject=1 if q2_1a==2 & q2_1c==1 & q2_1f==2	//CORRECT (no; yes; no)
replace mythreject=0 if q2_1a!=2 | q2_1c!=1 | q2_1f!=2	//INCORRECT (yes; no; yes)
replace mythreject=. if q2_1a==. & q2_1c==. & q2_1f==.
label define mythrejectlabel  1 "Yes (correct)" 0 "No (incorrect)"
label var mythreject "Rejected all 3 myths"
label val mythreject mythrejectlabel
tab mythreject

//COMBINE CORRECT KNOWLEDGE AND REJECTION OF MYTHS
gen know_myth=.
replace know_myth=1 if mythreject==1 & knowledge==1
replace know_myth=0 if mythreject!=1 | knowledge!=1
replace know_myth=. if mythreject==. | knowledge==.
label var know_myth "Correct Knowledge and Rejection of Myths"
label define know_mythlabel  1 "Yes" 0 "No"
label val know_myth know_mythlabel
tab know_myth

************************************************************HIV TESTING************************************************************
tab q9_2
gen hivtest=.
replace hivtest=1 if q9_2==1	//yes (have tested)
replace hivtest=2 if q9_2==2	//no (haven't tested)
label var hivtest "HIV testing (ever tested)"
label define hivtest 1 "Yes" 2 "No"
label val hivtest hivtest
tab hivtest

************************************************************HIV STATUS************************************************************
codebook hiv_results
codebook pcr_results
gen hivstat1=1 if (hiv_results==3) | (pcr_results==3)
replace hivstat1=2 if (hiv_results==2) | (pcr_results==2)
label define hivstat1 1 "Positive" 2 "Negative" 
label val hivstat1 hivstat1
label var hivstat1 "HIV Status"
tab hivstat1

***************************************************************AGE (RESTRICTION)***************************************************************
tab age_q

***************************************************************VARIABLES***************************************************************
/*
political_perception

agecat1 sex1 race1 province1 geotype1 marstat1 educat1 employ1 healthaccs1 know_myth

age_q!=. & age_q>=15
*/

**************************************************************************TABOUT*********************************************************************
svyset [iw=ibreal12_combined], strata(province) psu(final_sal)

tabout agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth political_perception if age_q!=. & age_q>=15 using 2022satisfaction_2026.xls,c(row ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

***************************************************************OTHER VARIABLES***************************************************************

*WEIGHT
rename ibreal12_combined sabssm_weight
label var sabssm_weight "SABSSM weight"

*SAL
rename final_sal sal
label var sal "Small area layer"

*PERSON NUMBER
rename person_no pers_no
label var pers_no "Person number"

*BARCODE
label var barcode "Barcode identifier"

*SURVEY YEAR
gen sab_2022 = 2022
label var sab_2022 "Survey year"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*
sabssm_weight sal pers_no barcode sab_2002
*/

browse

***************************************************************KEEP VARIABLES OF INTEREST***************************************************************
keep agecat1 sex1 race1 province1 geotype marstat1 educat1 employ1 healthaccs1 hivtest know_myth hivstat1 political_perception age_q sabssm_weight sal pers_no barcode sab_2022

*keep if age_q>=15 & age_q!=. /*suppressing this, will restrict on the tables and models */ 
save publpercpt_2022satis_2026.dta, replace
clear

***************************************************************APPENDING ALL DATASETS INTO ONE MASTER DATASET***************************************************************
use "publpercpt_2002satis_2026.dta"
append using "publpercpt_2005satis_2026.dta"
describe
append using "publpercpt_2008satis_2026.dta"
describe
append using "publpercpt_2012satis_2026.dta"
describe
append using "publpercpt_2017satis_2026.dta"
describe
append using "publpercpt_2022satis_2026.dta"
save "publpercpt_yearssatis_2026.dta", replace
clear

***************************************************************USING NEW/APPENDED DATASET***************************************************************

clear
use publpercpt_yearssatis_2026

describe
browse

gen year=2002 if sab_2002 !=.
replace year=2005 if sab_2005 !=.
replace year=2008 if sab_2008 !=.
replace year=2012 if sab_2012 !=.
replace year=2017 if sab_2017 !=.
replace year=2022 if sab_2022 !=.

/******************************************************************* Method 1: Use the weights as they are (WHAT I USED IN THE PAPER!!!) ***************************************************/
svyset [iw=sabssm_weight], strata(province1) psu(sal)

*recode educat1 (1=1 "Primary") (2/3=2 "Secondary") (4=3 "Tertiary"), gen(educat2)

/*with province
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.province1 i.employ1 i.geotype i.healthaccs1 i.know_myth if age_q>=15 & age_q!=.
est store method1
*/

*without province; without hivstat1 (all)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=.
est store method1

*without province; with hivstat1 (+ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=. & hivstat1==1
est store method11

*without province; with hivstat1 (-ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=. & hivstat1==2
est store method111

/******************************************************************* Method 2: divide weights by 6 (produces same results as method 1) ************************************************************/
gen new_weight=sabssm_weight/6
svyset [iw=new_weight], strata(province1) psu(sal)

*without province; without hivstat1 (all)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=.
est store method2

*without province; with hivstat1 (+ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=. & hivstat1==1
est store method22

*without province; with hivstat1 (-ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=. & hivstat1==2
est store method222

/****************************************************************** Method 3: relative weight*****************************************************************/
//generate population estimates for each year
sum sabssm_weight if year==2002
display r(sum)

sum sabssm_weight if year==2005
display r(sum)

sum sabssm_weight if year==2008
display r(sum)

sum sabssm_weight if year==2012
display r(sum)

sum sabssm_weight if year==2017
display r(sum)

sum sabssm_weight if year==2022
display r(sum)

*the total SA population of all ages in 2002 is 21778007
gen pwgt2002=sabssm_weight/21778007 if year==2002
sum pwgt2002
display r(sum) /* sums to 1 */

*the total SA population of all ages in 2005 is 31226032
gen pwgt2005=sabssm_weight/31226032 if year==2005
sum pwgt2005
display r(sum) /* sums to 1 */

*the total SA population of all ages in 2008 is 48687323
gen pwgt2008=sabssm_weight/48687323 if year==2008
sum pwgt2008
display r(sum) /* sums to 1 */

*the total SA population of all ages in 2012 is 52635339
gen pwgt2012=sabssm_weight/52635339 if year==2012
sum pwgt2012
display r(sum) /* sums to 1 */

*the total SA population of all ages in 2017 is 56525723
gen pwgt2017=sabssm_weight/56525723 if year==2017
sum pwgt2017
display r(sum) /* sums to 1 */

*the total SA population of all ages in 2022 is 62027531
gen pwgt2022=sabssm_weight/62027531 if year==2022
sum pwgt2022
display r(sum) /* sums to 1 */

* Relative probability weight to be used in the analysis
gen pwgt=sabssm_weight/21778007 if year==2002
replace pwgt=sabssm_weight/31226032 if year==2005
replace pwgt=sabssm_weight/48687323 if year==2008
replace pwgt=sabssm_weight/52635339 if year==2012
replace pwgt=sabssm_weight/56525723 if year==2017
replace pwgt=sabssm_weight/62027531 if year==2022
label var pwgt "Relative probability weight" 

sum pwgt
display r(sum)
* sums to 6

svyset [iw=pwgt], strata(province1) psu(sal)

*without province; without hivstat1 (all)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=.
est store method3

*without province; with hivstat1 (+ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=. & hivstat1==1
est store method33

*without province; with hivstat1 (+ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth if age_q>=15 & age_q!=. & hivstat1==2
est store method333

//compare all 3 methods: Same results for method 1 and 3, method 3 is slighlty different but results show same direction
*ssc install estout
*ssc install outreg2, replace

*including all people
esttab method1 method2 method3, eform cells("b(fmt(3)) ci(fmt(3)) p(fmt(4))") label title("Comparing the 3 methods") mgroups("Model 1" "Model 2" "Model 3", pattern(1 1 1))	//to get exact p-values

esttab method1 method2 method3, eform ci label title("Comparing the 3 methods")

esttab method1 method2 method3 using "Models_ALL_2026.csv", eform cells("b(fmt(3)) ci(fmt(3)) p(fmt(4))") label compress nonotes title("Comparing the 3 methods") mgroups("Model 1" "Model 2" "Model 3", pattern(1 1 1)) append

*esttab method1 method2 method3 using "Models_ALL.csv", eform ci label title("Comparing the 3 methods") replace

*only HIV+ people
esttab method11 method22 method33, eform cells("b(fmt(3)) ci(fmt(3)) p(fmt(4))") label title("Comparing the 3 methods") mgroups("Model 11" "Model 22" "Model 33", pattern(1 1 1))	//to get exact p-values

esttab method11 method22 method33, eform ci label title("Comparing the 3 methods")

esttab method11 method22 method33 using "Models_HIV_2026.csv", eform cells("b(fmt(3)) ci(fmt(3)) p(fmt(4))") label compress nonotes title("Comparing the 3 methods") mgroups("Model 11" "Model 22" "Model 33", pattern(1 1 1)) append

*esttab method11 method22 method33 using "Models_HIV.csv", eform ci label title("Comparing the 3 methods") replace

*only HIV-ve people
esttab method111 method222 method333, eform cells("b(fmt(3)) ci(fmt(3)) p(fmt(4))") label title("Comparing the 3 methods") mgroups("Model 112" "Model 222" "Model 333", pattern(1 1 1))	//to get exact p-values

esttab method111 method222 method333, eform ci label title("Comparing the 3 methods")

esttab method111 method222 method333 using "Models_HIVneg_2026.csv", eform cells("b(fmt(3)) ci(fmt(3)) p(fmt(4))") label compress nonotes title("Comparing the 3 methods") mgroups("Model 111" "Model 222" "Model 333", pattern(1 1 1)) append

save publpercpt_yearssatis_2026, replace

//final analysis: Based on method 1 (using the weights as they are)

//Restrict dataset
clear

use publpercpt_yearssatis_2026

keep if age_q!=. & age_q>=15

save final_2026, replace

svyset [iw=sabssm_weight], strata(province1) psu(sal)

//************************************************************** Trend test for each variable and level *****************************************************//

*Overall trend test across the 6 surveys
svy:logistic political_perception year	//0.000

//get proportions and plot them on a line graph to see trend over time

//In the first tabout, only take the frequencies and paste them to the % 95%_ci table (same applies to the tables that follow, this process is a bit tedious so need to be careful when pasting)
tabout political_perception year using Table1_freqspoly_outcome2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year using Table1_cispoly_outcome2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

//*************************************************************** Table 1 ***********************************************************************************//

/******************************* Age *******************/ 
*15-24  
tabout political_perception year if agecat1==1 using Table1_freqspoly15_24_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==1 using Table1_cispoly15_24_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==1	//0.000

*25-34 
tabout political_perception year if agecat1==2 using Table1_freqspoly25_34_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==2 using Table1_cispoly25_34_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==2	//0.000

*35-49  
tabout political_perception year if agecat1==3 using Table1_freqspoly35_49_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==3 using Table1_cispoly35_49_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==3	//0.000

*50+  
tabout political_perception year if agecat1==4 using Table1_freqspoly50+_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==4 using Table1_cispoly50+_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==4	//0.000

/******************************* Sex *******************/ 
*Male 
tabout political_perception year if sex1==1 using Table1_freqspolymale_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if sex1==1 using Table1_cispolymale_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if sex1==1	//0.000

*Female 
tabout political_perception year if sex1==2 using Table1_freqspolyfemale_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if sex1==2 using Table1_cispolyfemale_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if sex1==2	//0.000

/******************************* Race *******************/
*Black African 
tabout political_perception year if race1==1 using Table1_freqspolyblack_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==1 using Table1_cispolyblack_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==1	//0.000

*White
tabout political_perception year if race1==2 using Table1_freqspolywhite_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==2 using Table1_cispolywhite_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==2	//0.000

*Coloured
tabout political_perception year if race1==3 using Table1_freqspolycoloured_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==3 using Table1_cispolycoloured_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==3	//0.000

*Indian/Asian
tabout political_perception year if race1==4 using Table1_freqspolyindian_asian_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==4 using Table1_cispolyindian_asian_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==4	//0.024

/*******************************Province*******************/
*Western Cape (1)
tabout political_perception year if province1==1 using Table1_freqspolyWC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==1 using Table1_cispolyWC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==1	//0.000

*Eastern Cape (2)
tabout political_perception year if province1==2 using Table1_freqspolyEC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==2 using Table1_cispolyEC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==2	//0.000

*Northern Cape (3)
tabout political_perception year if province1==3 using Table1_freqspolyNC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==3 using Table1_cispolyNC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==3	//0.000

*Free State (4)
tabout political_perception year if province1==4 using Table1_freqspolyFS_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==4 using Table1_cispolyFS_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==4	//0.000

*KwaZulu–Natal (5)
tabout political_perception year if province1==5 using Table1_freqspolyKZN_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==5 using Table1_cispolyKZN_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==5	//0.000

*North West (6)
tabout political_perception year if province1==6 using Table1_freqspolyNW_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==6 using Table1_cispolyNW_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==6	//0.000

*Gauteng (7)
tabout political_perception year if province1==7 using Table1_freqspolyGP_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==7 using Table1_cispolyGP_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==7	//0.000

*Mpumalanga (8)
tabout political_perception year if province1==8 using Table1_freqspolyMP_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==8 using Table1_cispolyMP_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==8	//0.020

*Limpopo (9)
tabout political_perception year if province1==9 using Table1_freqspolyLP_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==9 using Table1_cispolyLP_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception  year if province1==9	//0.000

/*******************************Locality*******************/
*Urban (1)
tabout political_perception year if geotype==1 using Table1_freqspolyURBAN_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==1 using Table1_cispolyURBAN_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==1	//0.000

*Rural informal (tribal) (2)
tabout political_perception year if geotype==2 using Table1_freqspolyTRIBAL_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==2 using Table1_cispolyTRIBAL_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==2	//0.000

*Rural formal (farms) (3)
tabout political_perception year if geotype==3 using Table1_freqspolyFARMS_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==3 using Table1_cispolyFARMS_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==3	//0.000

/*******************************Marital status*******************/
*Married (1)
tabout political_perception year if marstat1==1 using Table1_freqspolyMARRIED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if marstat1==1 using Table1_cispolyMARRIED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if marstat1==1	//0.000

*Not married (2)
tabout political_perception year if marstat1==2 using Table1_freqspolyUNMARRIED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if marstat1==2 using Table1_cispolyUNMARRIED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if marstat1==2	//0.000

/*******************************Highest education level*******************/
*No schooling/Primary (1)
tabout political_perception year if educat1==1 using Table1_freqspolyPRIMARY_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if educat1==1 using Table1_cispolyPRIMARY_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if educat1==1	//0.000

*Some secondary/Matric (2)
tabout political_perception year if educat1==2 using Table1_freqspolyMATRIC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if educat1==2 using Table1_cispolyMATRIC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if educat1==2	//0.000

*Some tertiary (3)
tabout political_perception year if educat1==3 using Table1_freqspolyTERTIARY_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if educat1==3 using Table1_cispolyTERTIARY_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if educat1==3	//0.001

/*******************************Employment status*******************/
*Employed (1)
tabout political_perception year if employ1==1 using Table1_freqspolyEMPLOYED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==1 using Table1_cispolyEMPLOYED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==1	//0.000

/*******************************Employment status*******************/
*Student (2)
tabout political_perception year if employ1==2 using Table1_freqspolySTUDENT_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==2 using Table1_cispolySTUDENT_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==2	//0.000

/*******************************Employment status*******************/
*Unemployed (3)
tabout political_perception year if employ1==3 using Table1_freqspolyUNEMPLOYED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==3 using Table1_cispolyUNEMPLOYED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==3	//0.000

//*************************************************************** Table 3 ***********************************************************************************//

/*******************************Healthcare access*******************/
*Public healthcare facilities (1)
tabout political_perception year if healthaccs1==1 using Table3_freqspolyPUB_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==1 using Table3_cispolyPUB_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==1	//0.000

*Private healthcare facilities (2)
tabout political_perception year if healthaccs1==2 using Table3_freqspolyPRIV_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==2 using Table3_cispolyPRIV_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==2	//0.000

/*******************************HIV knowledge*******************/
*Correct knowledge (1)
tabout political_perception year if know_myth==1 using Table3_freqspolyCOR_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if know_myth==1 using Table3_cispolyCOR_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if know_myth==1	//0.000

*Incorrect knowledge (0)
tabout political_perception year if know_myth==0 using Table3_freqspolyINCOR_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if know_myth==0 using Table3_cispolyINCOR_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if know_myth==0	//0.000

/*******************************HIV Testing*******************/
*HIV testing (yes) (1)
tabout political_perception year if hivtest==1 using Table3_freqspolyyestest_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if hivtest==1 using Table3_cispolyyestest_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if hivtest==1	//0.000

**HIV testing (no) (2)
tabout political_perception year if hivtest==2 using Table3_freqspolynotest_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if hivtest==2 using Table3_cispolynotest_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if hivtest==2	//0.000

//***************************************************************HIV STATUS***********************************************************************************//
cd "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\PCFA (satisfaction)\Satisfaction 2026 (Final)\Table - HIV +ve only"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*******************************HIV (+ve) by political_perception*******************/
tabout political_perception year if hivstat1==1 using TableHIV_freqspoly_outcomehivstat_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if hivstat1==1 using TableHIV_cispoly_outcomehivstat_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if hivstat1==1	//0.000

/*******************************HIV (+ve) by Age*******************/
*15-24  
tabout political_perception year if agecat1==1 & hivstat1==1 using TableHIV_freqspoly15_24_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==1 & hivstat1==1 using TableHIV_cispoly15_24_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==1 & hivstat1==1	//0.000

*25-34 
tabout political_perception year if agecat1==2 & hivstat1==1 using TableHIV_freqspoly25_34_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==2 & hivstat1==1 using TableHIV_cispoly25_34_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==2 & hivstat1==1	//0.000

*35-49  
tabout political_perception year if agecat1==3 & hivstat1==1 using TableHIV_freqspoly35_49_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==3 & hivstat1==1 using TableHIV_cispoly35_49_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==3 & hivstat1==1	//0.000

*50+  
tabout political_perception year if agecat1==4 & hivstat1==1 using TableHIV_freqspoly50+_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==4 & hivstat1==1 using TableHIV_cispoly50+_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==4 & hivstat1==1	//0.000

/*******************************HIV (+ve) by Sex*******************/
*Male 
tabout political_perception year if sex1==1 & hivstat1==1 using TableHIV_freqspolymale_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if sex1==1 & hivstat1==1 using TableHIV_cispolymale_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if sex1==1 & hivstat1==1	//0.000

*Female 
tabout political_perception year if sex1==2 & hivstat1==1 using TableHIV_freqspolyfemale_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if sex1==2 & hivstat1==1 using TableHIV_cispolyfemale_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if sex1==2 & hivstat1==1	//0.000

/*******************************HIV (+ve) by Race*******************/
*Black African 
tabout political_perception year if race1==1 & hivstat1==1 using TableHIV_freqspolyblack_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if race1==1 & hivstat1==1 using TableHIV_cispolyblack_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if race1==1 & hivstat1==1	//0.000

*White
tabout political_perception year if race1==2 & hivstat1==1 using TableHIV_freqspolywhite_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==2 & hivstat1==1 using TableHIV_cispolywhite_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==2 & hivstat1==1	//0.339

*Coloured
tabout political_perception year if race1==3 & hivstat1==1 using TableHIV_freqspolycoloured_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==3 & hivstat1==1 using TableHIV_cispolycoloured_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svyset [iw=sabssm_weight], strata(province1) psu(sal) singleunit(certainty)	//run to get the p-value that's missing from previous line

svy:logistic political_perception year if race1==3 & hivstat1==1	//0.040

svyset [iw=sabssm_weight], strata(province1) psu(sal)

*Indian/Asian
tabout political_perception year if race1==4 & hivstat1==1 using TableHIV_freqspolyindian_asian_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==4 & hivstat1==1 using TableHIV_cispolyindian_asian_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==4 & hivstat1==1	//0.109

/*******************************HIV (+ve) by Province*******************/
*Western Cape (1)
tabout political_perception year if province1==1 & hivstat1==1 using TableHIV_freqspolyWC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==1 & hivstat1==1 using TableHIV_cispolyWC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==1 & hivstat1==1	//0.230

*Eastern Cape (2)
tabout political_perception year if province1==2 & hivstat1==1 using TableHIV_freqspolyEC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==2 & hivstat1==1 using TableHIV_cispolyEC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==2 & hivstat1==1	//0.000

*Northern Cape (3)
tabout political_perception year if province1==3 & hivstat1==1 using TableHIV_freqspolyNC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==3 & hivstat1==1 using TableHIV_cispolyNC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==3 & hivstat1==1	//0.270

*Free State (4)
tabout political_perception year if province1==4 & hivstat1==1 using TableHIV_freqspolyFS_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==4 & hivstat1==1 using TableHIV_cispolyFS_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==4 & hivstat1==1	//0.000

*KwaZulu–Natal (5)
tabout political_perception year if province1==5 & hivstat1==1 using TableHIV_freqspolyKZN_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==5 & hivstat1==1 using TableHIV_cispolyKZN_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==5 & hivstat1==1	//0.000

*North West (6)
tabout political_perception year if province1==6 & hivstat1==1 using TableHIV_freqspolyNW_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==6 & hivstat1==1 using TableHIV_cispolyNW_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==6 & hivstat1==1	//0.000

*Gauteng (7)
tabout political_perception year if province1==7 & hivstat1==1 using TableHIV_freqspolyGP_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==7 & hivstat1==1 using TableHIV_cispolyGP_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==7 & hivstat1==1	//0.058

*Mpumalanga (8)
tabout political_perception year if province1==8 & hivstat1==1 using TableHIV_freqspolyMP_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==8 & hivstat1==1 using TableHIV_cispolyMP_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==8 & hivstat1==1	//0.014

*Limpopo (9)
tabout political_perception year if province1==9 & hivstat1==1 using TableHIV_freqspolyLP_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==9 & hivstat1==1 using TableHIV_cispolyLP_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception  year if province1==9 & hivstat1==1	//0.000

/*******************************HIV (+ve) by Locality*******************/
*Urban (1)
tabout political_perception year if geotype==1 & hivstat1==1 using TableHIV_freqspolyURBAN_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==1 & hivstat1==1 using TableHIV_cispolyURBAN_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==1 & hivstat1==1	//0.000

*Rural informal (tribal) (2)
tabout political_perception year if geotype==2 & hivstat1==1 using TableHIV_freqspolyTRIBAL_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==2 & hivstat1==1 using TableHIV_cispolyTRIBAL_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svyset [iw=sabssm_weight], strata(province1) psu(sal) singleunit(certainty)

svy:logistic political_perception year if geotype==2 & hivstat1==1	//0.000

svyset [iw=sabssm_weight], strata(province1) psu(sal)

*Rural formal (farms) (3)
tabout political_perception year if geotype==3 & hivstat1==1 using TableHIV_freqspolyFARMS_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==3 & hivstat1==1 using TableHIV_cispolyFARMS_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==3 & hivstat1==1	//0.000

/*******************************HIV (+ve) by Marital status*******************/
*Married (1)
tabout political_perception year if marstat1==1 & hivstat1==1 using TableHIV_freqspolyMARRIED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if marstat1==1 & hivstat1==1 using TableHIV_cispolyMARRIED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if marstat1==1 & hivstat1==1 	//0.000

*Not married (2)
tabout political_perception year if marstat1==2 & hivstat1==1 using TableHIV_freqspolyUNMARRIED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if marstat1==2 & hivstat1==1 using TableHIV_cispolyUNMARRIED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if marstat1==2 & hivstat1==1 	//0.000

/*******************************HIV (+ve) by Highest education level*******************/
*No schooling/Primary (1)
tabout political_perception year if educat1==1 & hivstat1==1 using TableHIV_freqspolyPRIMARY_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if educat1==1 & hivstat1==1 using TableHIV_cispolyPRIMARY_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if educat1==1 & hivstat1==1	//0.000

*Some secondary/Matric (2)
tabout political_perception year if educat1==2 & hivstat1==1 using TableHIV_freqspolyMATRIC_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if educat1==2 & hivstat1==1 using TableHIV_cispolyMATRIC_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if educat1==2 & hivstat1==1	//0.000

*Some tertiary (3)
tabout political_perception year if educat1==3 & hivstat1==1 using TableHIV_freqspolyTERTIARY_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if educat1==3 & hivstat1==1 using TableHIV_cispolyTERTIARY_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if educat1==3 & hivstat1==1	//0.551

/*******************************HIV (+ve) by Employment status*******************/
*Employed (1)
tabout political_perception year if employ1==1 & hivstat1==1 using TableHIV_freqspolyEMPLOYED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==1 & hivstat1==1 using TableHIV_cispolyEMPLOYED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==1 & hivstat1==1	//0.000

*Student (2)
tabout political_perception year if employ1==2 & hivstat1==1 using TableHIV_freqspolySTUDENT_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==2 & hivstat1==1 using TableHIV_cispolySTUDENT_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==2 & hivstat1==1	//0.024

*Unemployed (3)
tabout political_perception year if employ1==3 & hivstat1==1 using TableHIV_freqspolyUNEMPLOYED_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==3 & hivstat1==1 using TableHIV_cispolyUNEMPLOYED_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==3 & hivstat1==1	//0.000

/*******************************HIV (+ve) by Healthcare access*******************/
*Public healthcare facilities (1)
tabout political_perception year if healthaccs1==1 & hivstat1==1 using TableHIV_freqspolyPUB_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==1 & hivstat1==1 using TableHIV_cispolyPUB_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==1 & hivstat1==1	//0.000

*Private healthcare facilities (2)
tabout political_perception year if healthaccs1==2 & hivstat1==1 using TableHIV_freqspolyPRIV_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==2 & hivstat1==1 using TableHIV_cispolyPRIV_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==2 & hivstat1==1	//0.000

/*******************************HIV by HIV knowledge*******************/
*Correct knowledge (1)
tabout political_perception year if know_myth==1 & hivstat1==1 using TableHIV_freqspolyCOR_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if know_myth==1 & hivstat1==1 using TableHIV_cispolyCOR_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if know_myth==1 & hivstat1==1	//0.000

*Incorrect knowledge (0)
tabout political_perception year if know_myth==0 & hivstat1==1 using TableHIV_freqspolyINCOR_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if know_myth==0 & hivstat1==1 using TableHIV_cispolyINCOR_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if know_myth==0 & hivstat1==1	//0.000

/*******************************HIV Testing (+ve)*******************/
*HIV testing (yes) (1)
tabout political_perception year if hivtest==1 & hivstat1==1 using Table3_freqspolyyestest+ve_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if hivtest==1 & hivstat1==1 using Table3_cispolyyestest+ve_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if hivtest==1 & hivstat1==1	//0.000

**HIV testing (no) (2)
tabout political_perception year if hivtest==2 & hivstat1==1 using Table3_freqspolynotest+ve_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if hivtest==2 & hivstat1==1 using Table3_cispolynotest+ve_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if hivtest==2 & hivstat1==1	//0.000

/*******************************HIV: Healthcare access & Race*******************/
*tab political_perception healthaccs1 if hivstat1==1 & race1==1

*Black African; Public
tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==1 using TableHIV_freqspolyblackpub_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==1 using TableHIV_cispolyblackpub_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==1 & hivstat1==1 & race1==1	//0.000

*Black African; Private
tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==1 using TableHIV_freqspolyblackpri_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==1 using TableHIV_cispolyblackpri_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==2 & hivstat1==1 & race1==1	//0.000

*White; Public
tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==2 using TableHIV_freqspolywhitepub_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==2 using TableHIV_cispolywhitepub_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==1 & hivstat1==1 & race1==2	//0.009

*White; Private
tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==2 using TableHIV_freqspolywhitepri_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==2 using TableHIV_cispolywhitepri_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svyset [iw=sabssm_weight], strata(province1) psu(sal) singleunit(certainty)	//run to get the p-value that's missing from previous line

svy:logistic political_perception year if healthaccs1==2 & hivstat1==1 & race1==2	//0.790

svyset [iw=sabssm_weight], strata(province1) psu(sal)

*Coloured; Public
tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==3 using TableHIV_freqspolyclrdpub_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==3 using TableHIV_cispolyclrdpub_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==1 & hivstat1==1 & race1==3	//0.015

*Coloured; Private
tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==3 using TableHIV_freqspolyclrdpri_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==3 using TableHIV_cispolyclrdpri_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==2 & hivstat1==1 & race1==3	//0.436

*Indian/Asian; Public
tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==4 using TableHIV_freqspolyindipub_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==1 & hivstat1==1 & race1==4 using TableHIV_cispolyindipub_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==1 & hivstat1==1 & race1==4	//0.261

*Indian/Asian; Private
tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==4 using TableHIV_freqspolyindipri_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if healthaccs1==2 & hivstat1==1 & race1==4 using TableHIV_cispolyindipri_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if healthaccs1==2 & hivstat1==1 & race1==4	//0.471

//***************************************************************HIV STATUS (-ve) ***********************************************************************************//
cd "C:\Users\kskhosana\OneDrive - hsrc.ac.za\Desktop\Public perception HIV control govt\PCFA (satisfaction)\Satisfaction 2026 (Final)\Tables - HIV -ve only"

svyset [iw=sabssm_weight], strata(province1) psu(sal)

/*******************************HIV (-ve) by political_perception*******************/
tabout political_perception year if hivstat1==2 using TableHIV_freqspoly_outcomehivstatneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if hivstat1==2 using TableHIV_cispoly_outcomehivstatneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if hivstat1==2	//0.000

/*******************************HIV (-ve) by Age*******************/
*15-24  
tabout political_perception year if agecat1==1 & hivstat1==2 using TableHIV_freqspoly15_24neg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==1 & hivstat1==2 using TableHIV_cispoly15_24neg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==1 & hivstat1==2	//0.000

*25-34 
tabout political_perception year if agecat1==2 & hivstat1==2 using TableHIV_freqspoly25_34neg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==2 & hivstat1==2 using TableHIV_cispoly25_34neg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==2 & hivstat1==2	//0.000

*35-49  
tabout political_perception year if agecat1==3 & hivstat1==2 using TableHIV_freqspoly35_49neg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==3 & hivstat1==2 using TableHIV_cispoly35_49neg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==3 & hivstat1==2	//0.000

*50+  
tabout political_perception year if agecat1==4 & hivstat1==2 using TableHIV_freqspoly50+neg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if agecat1==4 & hivstat1==2 using TableHIV_cispoly50+neg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if agecat1==4 & hivstat1==2	//0.000

/*******************************HIV (-ve) by Sex*******************/
*Male 
tabout political_perception year if sex1==1 & hivstat1==2 using TableHIV_freqspolymaleneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if sex1==1 & hivstat1==2 using TableHIV_cispolymaleneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if sex1==1 & hivstat1==2	//0.000

*Female 
tabout political_perception year if sex1==2 & hivstat1==2 using TableHIV_freqspolyfemaleneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if sex1==2 & hivstat1==2 using TableHIV_cispolyfemaleneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if sex1==2 & hivstat1==2	//0.000

/*******************************HIV by Race*******************/
*Black African 
tabout political_perception year if race1==1 & hivstat1==2 using TableHIV_freqspolyblackneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if race1==1 & hivstat1==2 using TableHIV_cispolyblackneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if race1==1 & hivstat1==2	//0.000

*White
tabout political_perception year if race1==2 & hivstat1==2 using TableHIV_freqspolywhiteneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==2 & hivstat1==2 using TableHIV_cispolywhiteneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==2 & hivstat1==2	//0.000

*Coloured
tabout political_perception year if race1==3 & hivstat1==2 using TableHIV_freqspolycolouredneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==3 & hivstat1==2 using TableHIV_cispolycolouredneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==3 & hivstat1==2	//0.000

*Indian/Asian
tabout political_perception year if race1==4 & hivstat1==2 using TableHIV_freqspolyindian_asianneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if race1==4 & hivstat1==2 using TableHIV_cispolyindian_asianneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if race1==4 & hivstat1==2	//0.022

/*******************************HIV by Province*******************/
*Western Cape (1)
tabout political_perception year if province1==1 & hivstat1==2 using TableHIV_freqspolyWCneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==1 & hivstat1==2 using TableHIV_cispolyWCneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==1 & hivstat1==2	//0.000

*Eastern Cape (2)
tabout political_perception year if province1==2 & hivstat1==2 using TableHIV_freqspolyECneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==2 & hivstat1==2 using TableHIV_cispolyECneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==2 & hivstat1==2	//0.000

*Northern Cape (3)
tabout political_perception year if province1==3 & hivstat1==2 using TableHIV_freqspolyNCneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==3 & hivstat1==2 using TableHIV_cispolyNCneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==3 & hivstat1==2	//0.000

*Free State (4)
tabout political_perception year if province1==4 & hivstat1==2 using TableHIV_freqspolyFSneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==4 & hivstat1==2 using TableHIV_cispolyFSneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==4 & hivstat1==2	//0.000

*KwaZulu–Natal (5)
tabout political_perception year if province1==5 & hivstat1==2 using TableHIV_freqspolyKZNneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==5 & hivstat1==2 using TableHIV_cispolyKZNneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==5 & hivstat1==2	//0.000

*North West (6)
tabout political_perception year if province1==6 & hivstat1==2 using TableHIV_freqspolyNWneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==6 & hivstat1==2 using TableHIV_cispolyNWneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==6 & hivstat1==2	//0.000

*Gauteng (7)
tabout political_perception year if province1==7 & hivstat1==2 using TableHIV_freqspolyGPneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==7 & hivstat1==2 using TableHIV_cispolyGPneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==7 & hivstat1==2	//0.000

*Mpumalanga (8)
tabout political_perception year if province1==8 & hivstat1==2 using TableHIV_freqspolyMPneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==8 & hivstat1==2 using TableHIV_cispolyMPneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if province1==8 & hivstat1==2	//0.299

*Limpopo (9)
tabout political_perception year if province1==9 & hivstat1==2 using TableHIV_freqspolyLPneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if province1==9 & hivstat1==2 using TableHIV_cispolyLPneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception  year if province1==9 & hivstat1==2	//0.000

/*******************************HIV (-ve) by Locality*******************/
*Urban (1)
tabout political_perception year if geotype==1 & hivstat1==2 using TableHIV_freqspolyURBANneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==1 & hivstat1==2 using TableHIV_cispolyURBANneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==1 & hivstat1==2	//0.000

*Rural informal (tribal) (2)
tabout political_perception year if geotype==2 & hivstat1==2 using TableHIV_freqspolyTRIBALneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==2 & hivstat1==2 using TableHIV_cispolyTRIBALneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==2 & hivstat1==2	//0.000

*Rural formal (farms) (3)
tabout political_perception year if geotype==3 & hivstat1==2 using TableHIV_freqspolyFARMSneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if geotype==3 & hivstat1==2 using TableHVI_cispolyFARMSneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if geotype==3 & hivstat1==2	//0.000

/*******************************HIV (-ve) by Marital status*******************/
*Married (1)
tabout political_perception year if marstat1==1 & hivstat1==2 using TableHIV_freqspolyMARRIEDneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if marstat1==1 & hivstat1==2 using TableHIV_cispolyMARRIEDneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if marstat1==1 & hivstat1==2 	//0.000

*Not married (2)
tabout political_perception year if marstat1==2 & hivstat1==2 using TableHIV_freqspolyUNMARRIEDneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if marstat1==2 & hivstat1==2 using TableHIV_cispolyUNMARRIEDneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if marstat1==2 & hivstat1==2		//0.000

/*******************************HIV (-ve) by Highest education level*******************/
*No schooling/Primary (1)
tabout political_perception year if educat1==1 & hivstat1==2 using TableHIV_freqspolyPRIMARYneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if educat1==1 & hivstat1==2 using TableHIV_cispolyPRIMARYneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if educat1==1 & hivstat1==2	//0.000

*Some secondary/Matric (2)
tabout political_perception year if educat1==2 & hivstat1==2 using TableHIV_freqspolyMATRICneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if educat1==2 & hivstat1==2 using TableHIV_cispolyMATRICneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if educat1==2 & hivstat1==2	//0.000

*Some tertiary (3)
tabout political_perception year if educat1==3 & hivstat1==2 using TableHIV_freqspolyTERTIARYneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per replace

tabout political_perception year if educat1==3 & hivstat1==2 using TableHIV_cispolyTERTIARYneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) replace

svy:logistic political_perception year if educat1==3 & hivstat1==2	//0.002

/*******************************HIV (-ve) by Employment status*******************/
*Employed (1)
tabout political_perception year if employ1==1 & hivstat1==2 using TableHIV_freqspolyEMPLOYEDneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==1 & hivstat1==2 using TableHIV_cispolyEMPLOYEDneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==1 & hivstat1==2	//0.000

*Student (2)
tabout political_perception year if employ1==2 & hivstat1==2 using TableHIV_freqspolySTUDENTneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==2 & hivstat1==2 using TableHIV_cispolySTUDENTneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==2 & hivstat1==2	//0.000

*Unemployed (3)
tabout political_perception year if employ1==3 & hivstat1==2 using TableHIV_freqspolyUNEMPLOYEDneg_2026.xls,c(freq col) f(1 1) clab(N %) nlab (sample) per append

tabout political_perception year if employ1==3 & hivstat1==2 using TableHIV_cispolyUNEMPLOYEDneg_2026.xls,c(col ci) f(1 1) clab(% 95%_ci) svy nlab(Total) stats(chi2) nnoc per cisep(-) append

svy:logistic political_perception year if employ1==3 & hivstat1==2	//0.000

*******************************************************SENSITIVITY ANALYSIS: RACE*******************************************************

*race1
gen race_sens = race1
replace race_sens = 2 if race1 == 2 | race1 == 4
label define race_sens_lab 1 "Black African" 2 "White/Indian/Asian" 3 "Coloured"
label values race_sens race_sens_lab
tab race1 race_sens

svy: proportion political_perception, over(race_sens year)

*write about this one in the write-up!
svy, subpop(if hivstat1==1): proportion political_perception, over(race_sens year)

*******************************************************Adding "YEAR" as a covariate*******************************************************
svy: logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth i.year if age_q>=15 & age_q!=.

/******************************************************************* Method 1: Use the weights as they are (WHAT I USED IN THE PAPER!!!) ***************************************************/
svyset [iw=sabssm_weight], strata(province1) psu(sal)

*recode educat1 (1=1 "Primary") (2/3=2 "Secondary") (4=3 "Tertiary"), gen(educat2)

/*with province
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.province1 i.employ1 i.geotype i.healthaccs1 i.know_myth if age_q>=15 & age_q!=.
est store method1
*/

*without province; without hivstat1 (all)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth i.year if age_q>=15 & age_q!=.
est store method1

*without province; with hivstat1 (+ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth i.year if age_q>=15 & age_q!=. & hivstat1==1
est store method11

*without province; with hivstat1 (-ve)
svy:logistic political_perception i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth i.year if age_q>=15 & age_q!=. & hivstat1==2
est store method111

/*******************************************************************Model Fit*******************************************************************/
testparm i.agecat1 i.sex1 i.race1 i.marstat1 i.educat1 i.employ1 i.geotype i.healthaccs1 i.hivtest i.know_myth i.year

*Survey-adjusted goodness-of-fit
estat gof, group(10)


