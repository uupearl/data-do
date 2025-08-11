





*** 
xtset  id year

***

sum    did eco   invest open goven urban strup  pop human lnen_re property 

sum    qtiq did eco   invest open goven urban strup  pop human lnen_re property didkapaca didbcp didscdz  location  kepc 

sum2docx      qtiq did eco   invest open goven urban strup  pop human en_re property   using   sum.docx ,replace stats(N mean  sd min max)  

*** 

corr2docx     qtiq did eco   invest open goven urban strup  pop human lnen_re property     using corr.docx,replace pearson(pw) spearman(ignore) star(* 0.1 ** 0.05 *** 0.01)


*** 


 
reg qtiq did eco   invest open goven urban strup  pop

vif
*** 





xtreg  qtiq did eco   invest open goven urban strup  pop, fe
estimates store fe
xtreg  qtiq did eco   invest open goven urban strup  pop, re
estimates store re
hausman fe re



order  province year city id     qtiq did eco   invest open goven urban strup  pop human lnen_re property  



*** 
reghdfe qtiq did ,     keepsingleton

est sto a1

reghdfe qtiq did eco   invest open goven urban strup  pop ,    keepsingleton

est sto a2

reghdfe qtiq did  ,absorb(city year)    keepsingleton

est sto a3

reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a4

outreg2 [a1 a2 a3 a4  ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did eco   invest open goven urban strup  pop) tstat 

*** 
cap erase "simulations.dta"
	
permute did beta = _b[did]  se = _se[did]  df = e(df_r), reps(500) rseed(123) saving("simulations.dta"): reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   keepsingleton

use "simulations.dta", clear

gen t_value = beta / se

gen p_value = 2 * ttail(df, abs(beta/se))

dpplot beta, xline( .1136559 , lc(black*0.5) lp(dash)) xline(0, lc(black*0.5) lp(solid))xtitle("Estimator", size(*0.8)) ytitle("Density", size(*0.8))

dpplot t_value, xtitle("T-value", size(*0.8)) ytitle("Density", size(*0.8))

twoway (scatter p_value beta)(kdensity beta,yaxis(2)),xline( .1136559) yline(0.1,lpattern(dash))	



*** 
gen event_year = year - double_time 

*** 
tab event_year

replace event_year = -4 if event_year < -4
replace event_year = 2 if event_year >2

forvalues i=4(-1)1{
  gen pre`i'=(event_year==-`i'& double_trial==1)
}

gen current=(event_year==0 & double_trial==1)

forvalues i=1(1)2{
  gen post`i'=(event_year==`i'& double_trial==1)
}
drop pre1



reghdfe qtiq   pre4  pre3   pre2 current post1 post2         eco   invest open goven urban  strup  pop,absorb(city year )     keepsingleton


 
coefplot,baselevels keep(pre* current post*)vertical yline(0,lcolor(black))ytitle("Policy Effects​")xtitle("​​Pre-Policy vs. Post-Policy Periods​")addplot(line @b @at)ciopts(recast(rcap) color(black))scheme(s1mono)levels(95)coeflabels( pre10=-9  pre9=-8  pre8=-7   pre6=-5 pre5=-4 pre4=-3 pre3=-2 pre2=-1 current=0 post1=1 post2=2 post3=3 post4=4 post5=5 )xline(4,lp(shortdash) lcolor(black))color(black)  
 






*** 



*** 



reghdfe qtiq did  didbcp eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a1


reghdfe qtiq did didlccp eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a2


reghdfe qtiq did  didkapaca eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a3


reghdfe qtiq did  didscdz eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a4


outreg2 [a1 a2 a3 a4    ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did  didbcp didlccp  didkapaca didscdz  eco   invest open goven urban strup  pop) tstat 



*** 



reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if year>=2011&year<=2019,keepsingleton
est sto a1

*** 


reghdfe f.qtiq did eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a2




reghdfe f2.qtiq did eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a3

outreg2 [a1 a2 a3  ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did eco   invest open goven urban strup  pop) tstat 
*** 

reghdfe human did eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton

est sto a1


reghdfe en_re did eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton
est sto a2

reghdfe property did eco   invest open goven urban strup  pop ,absorb(city year)    keepsingleton
est sto a3




outreg2 [a1 a2 a3  ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did eco   invest open goven urban strup  pop) tstat 



*** 


reghdfe qtiq did  ,absorb(city year)   ,if bigdate_only==1 | smart_only==1 | double_trial==1,keepsingleton

est sto a1



reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if bigdate_only==1 | smart_only==1 | double_trial==1,keepsingleton

est sto a2




*** 
reghdfe qtiq did  ,absorb(city year)   ,if smart_only==1 | double_trial==1,keepsingleton

est sto a3



reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if smart_only==1 | double_trial==1,keepsingleton

est sto a4



*** 



reghdfe qtiq did  ,absorb(city year)   ,if bigdate_only==1 | double_trial==1,keepsingleton
est sto a5


reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if bigdate_only==1 | double_trial==1,keepsingleton
est sto a6






outreg2 [a1 a2 a3 a4 a5 a6   ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did    eco   invest open goven urban strup  pop) tstat 



*** 






reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if location=="东部",keepsingleton
est sto a1


reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if location=="中部",keepsingleton

est sto a2

reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if location=="西部",keepsingleton

est sto a3



reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if ecobase!=4,keepsingleton

est sto a4



reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if ecobase==4,keepsingleton

est sto a5




outreg2 [a1 a2 a3  a4 a5   ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did    eco   invest open goven urban strup  pop) tstat 





*** 

reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if kepc==1,keepsingleton
est sto a1


reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if kepc==0,keepsingleton

est sto a2



reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if Oibc==1,keepsingleton

est sto a3
reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if Oibc==0,keepsingleton
est sto a4




reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if Rbc==1,keepsingleton
est sto a5


reghdfe qtiq did eco   invest open goven urban strup  pop ,absorb(city year)   ,if Rbc==0,keepsingleton


est sto a6



outreg2 [a1 a2 a3 a4 a5 a6   ] using "xxxx.doc", replace addtext(Year FE,YES,City FE,YES) bdec(3) sdec(3) keep(did    eco   invest open goven urban strup  pop) tstat 




