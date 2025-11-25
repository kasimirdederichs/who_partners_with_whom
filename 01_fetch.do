*Fetch do-file:

*GBASAMENWONERS2021BUSV1
use "G:\Bevolking\GBASAMENWONERSBUS\geconverteerde data\GBASAMENWONERS2021BUSV1.dta", clear
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\GBASAMENWONERS2021BUSV1.csv", comma

use "G:\Bevolking\GBAVERBINTENISPARTNERBUS\Geconverteerde data\GBAVERBINTENISPARTNER2021BUSV1.dta", clear
keep rinpersoon aanvangverbintenis eindeverbintenis rinpersoonverbintenisp typeverbintenis
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\GBAVERBINTENISPARTNER2021BUSV1.csv", comma


*GBAPERSOON2021BUSV1
use "G:\Bevolking\GBAPERSOONTAB\2021\geconverteerde data\GBAPERSOON2021TABV1.dta", clear
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\GBAPERSOON2021TABV1.csv", comma

*Education: I look at the highest completed (behaald) education, not the currently attained (gevolgd). Here, I only keep the education code of each individuals' highest education at a given year. 

*2021
use "G:\Onderwijs\HOOGSTEOPLTAB\2021\Geconverteerde data\HOOGSTEOPL2021TABV1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2021
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2021.csv", comma replace
*2020
use "G:\Onderwijs\HOOGSTEOPLTAB\2020\Geconverteerde data\HOOGSTEOPL2020TABV2.dta", clear
rename OPLNRHB oplnrhb
rename RINPERSOON rinpersoon
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2020
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2020.csv", comma replace
*2019
use "G:\Onderwijs\HOOGSTEOPLTAB\2019\Geconverteerde data\HOOGSTEOPL2019TABV2.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2019
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2019.csv", comma replace
*2018
use "G:\Onderwijs\HOOGSTEOPLTAB\2018\Geconverteerde data\HOOGSTEOPL2018TABV3.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2018
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2018.csv", comma replace
*2017
use "G:\Onderwijs\HOOGSTEOPLTAB\2017\Geconverteerde data\HOOGSTEOPL2017TABV3.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2017
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2017.csv", comma replace
*2016
use "G:\Onderwijs\HOOGSTEOPLTAB\2016\Geconverteerde data\HOOGSTEOPL2016TABV2.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2016
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2016.csv", comma replace
*2015
use "G:\Onderwijs\HOOGSTEOPLTAB\2015\Geconverteerde data\HOOGSTEOPL2015TABV3.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2015
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2015.csv", comma replace
*2014
use "G:\Onderwijs\HOOGSTEOPLTAB\2014\geconverteerde data\HOOGSTEOPL2014TABV3.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2014
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2014.csv", comma replace
*2013
use "G:\Onderwijs\HOOGSTEOPLTAB\2013\geconverteerde data\HOOGSTEOPL2013TABV3.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2013
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2013.csv", comma replace
*2012
use "G:\Onderwijs\HOOGSTEOPLTAB\2012\geconverteerde data\141020 HOOGSTEOPLTAB 2012V1.dta", clear
rename RINPERSOON rinpersoon
rename OPLNRHB oplnrhb_2012
keep rinpersoon oplnrhb_2012
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2012.csv", comma replace
*2011
use "G:\Onderwijs\HOOGSTEOPLTAB\2011\geconverteerde data\130924 HOOGSTEOPLTAB 2011V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2011
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2011.csv", comma replace
*2010
use "G:\Onderwijs\HOOGSTEOPLTAB\2010\geconverteerde data\120918 HOOGSTEOPLTAB 2010V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2010
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2010.csv", comma replace
*2009
use "G:\Onderwijs\HOOGSTEOPLTAB\2009\geconverteerde data\120619 HOOGSTEOPLTAB 2009V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2009
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2009.csv", comma replace
*2008
use "G:\Onderwijs\HOOGSTEOPLTAB\2008\geconverteerde data\120619 HOOGSTEOPLTAB 2008V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2008
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2008.csv", comma replace
*2007
use "G:\Onderwijs\HOOGSTEOPLTAB\2007\geconverteerde data\120619 HOOGSTEOPLTAB 2007V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2007
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2007.csv", comma replace
*2006
use "G:\Onderwijs\HOOGSTEOPLTAB\2006\geconverteerde data\120619 HOOGSTEOPLTAB 2006V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2006
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2006.csv", comma replace
*2005
use "G:\Onderwijs\HOOGSTEOPLTAB\2005\geconverteerde data\120726 HOOGSTEOPLTAB 2005V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2005
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2005.csv", comma replace
*2004
use "G:\Onderwijs\HOOGSTEOPLTAB\2004\geconverteerde data\120726 HOOGSTEOPLTAB 2004V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2004
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2004.csv", comma replace
*2003
use "G:\Onderwijs\HOOGSTEOPLTAB\2003\geconverteerde data\120726 HOOGSTEOPLTAB 2003V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2003
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2003.csv", comma replace
*2002
use "G:\Onderwijs\HOOGSTEOPLTAB\2002\geconverteerde data\120726 HOOGSTEOPLTAB 2002V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2002
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2002.csv", comma replace
*2001
use "G:\Onderwijs\HOOGSTEOPLTAB\2001\geconverteerde data\120726 HOOGSTEOPLTAB 2001V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2001
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2001.csv", comma replace
*2000
use "G:\Onderwijs\HOOGSTEOPLTAB\2000\geconverteerde data\120726 HOOGSTEOPLTAB 2000V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_2000
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc2000.csv", comma replace
*1999
use "G:\Onderwijs\HOOGSTEOPLTAB\1999\geconverteerde data\120726 HOOGSTEOPLTAB 1999V1.dta", clear
keep rinpersoon oplnrhb
rename oplnrhb oplnrhb_1999
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\highesteduc1999.csv", comma replace

*MIGRATIEBUS
use "G:\Bevolking\GBAMIGRATIEBUS\2021\geconverteerde data\GBAMIGRATIE2021BUSV1.dta", clear
keep rinpersoon aanvangmigratiedatum eindemigratiedatum gbamigratietype
outsheet using "H:\Romantic_Unions_Base\Data\Raw_csv_files\GBAMIGRATIE2021BUSV1.csv", comma replace


