clear all
 
*** Setting globals ***
gl root "C:\Users\31870\OneDrive - Indian School of Business\Anushka"
cd "$root"

gl raw "$root\Raw"
gl clean "$root\Clean"

*** Sorting the individual file ***
use "$raw\Ind", clear

sort STATEID DISTID PSUID HHID HHSPLITID SURVEY IDHH
save "$clean\Ind", replace

*** Sorting the HH file ***
use "$raw\HH", clear
sort STATEID DISTID PSUID HHID HHSPLITID SURVEY IDHH 

*** Merging the files ***
ren IDHH IDHHstr
destring IDHH, gen(IDHHnum)
ren IDHHnum IDHH

// Dropping duplicates
bys  IDHH (STATEID DISTID PSUID HHID HHSPLITID): gen dup = cond(_N==1, 0, _n)
drop if dup > 1
drop dup 

merge 1:m IDHH using "$raw\Ind"
keep if _merge == 3
drop _merge

save "$clean\IHDS_merged", replace
export delim "$clean\IHDS_merged", replace
