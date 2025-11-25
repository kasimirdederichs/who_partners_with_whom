***********************************
*** RUN CLOGIT MODELS FOR STEP 3***
***********************************
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
****************************************

*Main model underlying Figure 2 (Matrix, with 50 counterfactual partners)

*Iteration with dataset of counterfactual partners 1:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_all_50_01.dta", clear
keep choice agedif agedifsq rexogsym group 
clogit choice agedif agedifsq i.rexogsym, group(group) or iterate(300) 
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_allgroups_endog_50_01.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
eststo clear
matrix drop _all
macro drop _all

*Iteration with dataset of counterfactual partners 2:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_all_50_02.dta", clear
keep choice agedif agedifsq rexogsym group 
clogit choice agedif agedifsq i.rexogsym, group(group) or iterate(300) 
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_allgroups_endog_50_02.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
eststo clear
matrix drop _all
macro drop _all

*Iteration with dataset of counterfactual partners 3:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_all_50_03.dta", clear
keep choice agedif agedifsq rexogsym group 
clogit choice agedif agedifsq i.rexogsym, group(group) or iterate(300) 
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_allgroups_endog_50_03.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
eststo clear
matrix drop _all
macro drop _all

*Iteration with dataset of counterfactual partners 4:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_all_50_04.dta", clear
keep choice agedif agedifsq rexogsym group 
clogit choice agedif agedifsq i.rexogsym, group(group) or iterate(300) 
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_allgroups_endog_50_04.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
eststo clear
matrix drop _all
macro drop _all

*Iteration with dataset of counterfactual partners 5:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_all_50_05.dta", clear
keep choice agedif agedifsq rexogsym group 
clogit choice agedif agedifsq i.rexogsym, group(group) or iterate(300) 
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_allgroups_endog_50_05.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
eststo clear
matrix drop _all
macro drop _all


*** OVER-TIME CHANGES 10cat (For bottom-part of Fig5) ***
*Only among Muslim groups:
*Iteration with dataset of counterfactual partners 1:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_mus_50_01.dta", clear
//across all years:
clogit choice agedif agedifsq i.uniontype_10cat_tur, group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10_50_allyears_01.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
//by year:
foreach k in 1 2 3 4 5 {
	clogit choice agedif agedifsq i.uniontype_10cat_tur if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10tur_50_`k'_01.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_mor if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10mor_50_`k'_01.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_sapi if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10sapi_50_`k'_01.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
}

*Iteration with dataset of counterfactual partners 2:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_mus_50_02.dta", clear
//across all years:
clogit choice agedif agedifsq i.uniontype_10cat_tur, group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10_50_allyears_02.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
//by year:
foreach k in 1 2 3 4 5 {
	clogit choice agedif agedifsq i.uniontype_10cat_tur if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10tur_50_`k'_02.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_mor if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10mor_50_`k'_02.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_sapi if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10sapi_50_`k'_02.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
}

*Iteration with dataset of counterfactual partners 3:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_mus_50_03.dta", clear
//across all years:
clogit choice agedif agedifsq i.uniontype_10cat_tur, group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10_50_allyears_03.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
//by year:
foreach k in 1 2 3 4 5 {
	clogit choice agedif agedifsq i.uniontype_10cat_tur if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10tur_50_`k'_03.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_mor if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10mor_50_`k'_03.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_sapi if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10sapi_50_`k'_03.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
}

*Iteration with dataset of counterfactual partners 4:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_mus_50_04.dta", clear
//across all years:
clogit choice agedif agedifsq i.uniontype_10cat_tur, group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10_50_allyears_04.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
//by year:
foreach k in 1 2 3 4 5 {
	clogit choice agedif agedifsq i.uniontype_10cat_tur if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10tur_50_`k'_04.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_mor if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10mor_50_`k'_04.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_sapi if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10sapi_50_`k'_04.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
}

*Iteration with dataset of counterfactual partners 5:
clear all
cd "H:\Kasimir\Interethnic_Unions\02_Data"
set seed 1234
use "02_Edit\markets\markets_allgroups_50\markets_mus_50_05.dta", clear
//across all years:
clogit choice agedif agedifsq i.uniontype_10cat_tur, group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10_50_allyears_05.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
//by year:
foreach k in 1 2 3 4 5 {
	clogit choice agedif agedifsq i.uniontype_10cat_tur if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10tur_50_`k'_05.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_mor if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10mor_50_`k'_05.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace

clogit choice agedif agedifsq i.uniontype_10cat_sapi if yearvar_f==`k', group(group) or iterate(300)
eststo ortable
esttab ortable using "H:\Kasimir\Interethnic_Unions\02_Data\02_Edit\step3_odds_ratios\pooled_models\or_mus_time10sapi_50_`k'_05.csv", wide se bic scalars(ll) nostar noparentheses nomtitles nonotes label plain replace
}
