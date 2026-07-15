cd "F:\BaiduSyncdisk\论文\社会信用与ESG表现\"
set more off

use "data.dta", clear
global y "ESG"
global x "DID"
global cv "Size Age Lev Tang Loss Growth State Top1 Inst lnBoard Indep MHold"
tsset stkcd year
xtreg ESG DID
**描述性统计
tabstat $y $x $cv, s(N mean sd min p25 median p75 max) f(%6.3f) c(s)
sum2docx $y $x $cv using "Table\表2.docx", replace stats(N mean(%9.3f) sd(%9.3f) min(%9.3f) p25(%9.3f) median(%9.3f) p75(%9.3f) max(%9.3f)) title("Table2:描述性统计")

pwcorr_a $y $x $cv, star1(0.01) star5(0.05) star10(0.1) bonferroni
corr2docx $y $x $cv using "Table\表3.docx", replace star pearson(pw) spearman(ignore) title("Table3:相关性分析")

*基准回归结果
reghdfe ESG DID, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
reghdfe ESG DID Size Age Lev Tang Loss Growth, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m2
reghdfe ESG DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m3
local model "m1 m2 m3"
local mtitle "ESG ESG ESG"
local order "DID $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')
**表4
esttab `model' using "Table\表4.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')

*平行趋势及动态效应
forvalues i=7(-1)1{
	gen pre_`i'=(policy==-`i'& treat==1)
}
gen current=(policy==0 & treat==1)
forvalues i=1(1)7{
	gen post_`i'=(policy==`i'& treat==1)
}
*drop pre_1

reghdfe ESG pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 current post_* pre_1 $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons

*画图
coefplot, ///
	baselevels omitted ///
	keep(pre_* current post_*)                      ///
	vertical                    ///转置图形
	recast(connect)             ///增加点之间的连接线
	yline(0, lwidth(medthin) lpattern(solid) lcolor(gs0)) ///加入y=0
	xline(8, lwidth(medthin) lpattern(dash) lcolor(gs0)) ///加入x=current
	ylabel(, labsize(*0.75))                   ///
	xlabel(, labsize(*0.75))                   ///
	ytitle("政策动态效应", size(small))              ///
	xtitle("政策时点", size(small))              ///
	addplot(line @b @at, lcolor(gs1) lwidth(medthick))        ///增加点之间的连接线
	ciopts(recast(rcap) lpattern(dash) lwidth(medthick)) ///rcap\rline CI虚线上下封口
	msymbol(oh) mcolor(gs1) ///plot空心格式
	order(pre_* current post_*) ///
	scheme(s1mono)
*图1
graph export "Table\平行趋势及动态效应.png", width(1000) replace

*平行趋势敏感性检验
reghdfe ESG pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 current post_* $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
//许文立和孙磊（2023）
//图4 Rambachan和Roth（2022）的平行趋势假设敏感性检验
////附录图 1 政策实施年平行趋势敏感性检验图
//处理当期的系数
matrix list e(b)
honestdid, pre(1/6) post(7/14) mvec(0(0.0033)0.033) alpha(0.05)

local plotopts ylabel(0(0.050)0.150, format(%4.3f) labsize(small)) xtitle("平行趋势不成立的相对程度Mbar", size(*0.8)) ytitle("95%稳健置信区间", size(*0.8)) title("相对偏离程度限制", size(*0.8)) graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) scheme(tufte)
honestdid, cached coefplot `plotopts'
*图2（a）
graph export "Table\政策实施后第一年相对偏离程度限制.png", width(1000) replace

local plotopts ylabel(0(0.050)0.150, format(%4.3f) labsize(small)) xtitle("平行趋势不成立的相对程度Mbar", size(*0.8)) ytitle("95%稳健置信区间", size(*0.8)) title("平滑限制", size(*0.8)) graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) scheme(tufte)
honestdid, pre(1/6) post(7/14) mvec(0(0.0033)0.033) delta(sd) alpha(0.05) coefplot `plotopts'
*图2（b）
graph export "Table\政策实施后第一年平滑限制.png", width(1000) replace

/*
reghdfe ESG pre_7 pre_6 pre_5 pre_4 pre_3 pre_2 current post_* $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
//处理后第5期d5
matrix l_vec = 0 \ 0 \ 0 \ 0 \ 1 \ 0 \ 0 \ 0
honestdid, l_vec(l_vec) pre(1/6) post(7/14) mvec(0(0.003)0.03) alpha(0.05)
local plotopts xtitle("平行趋势不成立的相对程度Mbar") ytitle("95%稳健置信区间") title("相对偏离程度限制_post5") graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) scheme(s1mono)
honestdid, cached coefplot `plotopts'
*图3（a）
graph export "Table\政策实施后第五年相对偏离程度限制.png", width(1000) replace

local plotopts xtitle("平行趋势不成立的相对程度Mbar") ytitle("95%稳健置信区间") title("平滑限制_post5") graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) scheme(s1mono)
matrix l_vec = 0 \ 0 \ 0 \ 0 \ 1 \ 0 \ 0 \ 0
honestdid, l_vec(l_vec) pre(1/6) post(7/14) mvec(0(0.003)0.03) delta(sd) alpha(0.05) coefplot `plotopts'
*图3（b）
graph export "Table\政策实施后第五年平滑限制.png", width(1000) replace
*/

use "data.dta", clear
*安慰剂检验
local enddate=1000
mat b = J(`enddate',1,0) 
mat se = J(`enddate',1,0)
mat p = J(`enddate',1,0)
//随机选取42个城市
local startdate=1
local totaldate = `enddate'-`startdate'+1
forvalues currentdate=`startdate'/`enddate'{
	*dis `i'
	use "data.dta", clear
	qui keep cityid
	qui duplicates drop *, force
	sort cityid
	set seed `currentdate'
	qui sample 42, count
	qui save "match_city.dta", replace
	qui merge 1:n cityid using "data.dta"
	qui gen treatnew = (_merge == 3) 
	qui gen period = (year >= 2016)
	qui gen did = treatnew*period
	qui reghdfe ESG did $cv, absorb(stkcd year) vce(cluster cityid)

	mat b[`currentdate',1] = _b[did]
	mat se[`currentdate',1] = _se[did]
	mat p[`currentdate',1] = 2*ttail(e(df_r), abs(_b[did]/_se[did]))
	if mod((`currentdate'-`startdate'+1), `totaldate'/10)<1 {
		noi di %2.0f (`currentdate'-`startdate'+1)/`totaldate'*100 "%" _continue
	}
	else if mod((`currentdate'-`startdate'+1), `totaldate'/50)<1 {
		noi di "." _continue
	}
}

svmat b, names(coef)
svmat se, names(se)
svmat p, names(pvalue)
drop if pvalue1 == .
label var pvalue1 p值
label var coef1 估计系数
keep coef1 se1 pvalue1
save "simulations1.dta", replace

use "simulations1.dta", clear
/*
twoway (kdensity coef1, lc(black) lp(solid)), ///
	xline(0.182, lc(black) lp(dash))  ///
	xline(0, lc(black) lp(dash))  ///
	xtitle("Estimator", size(*0.8))   ///
	xlabel(-0.150(0.030)0.150, format(%4.3f) labsize(small))  ///
	ytitle("Density", size(*0.8))   ///
	ylabel(, nogrid format(%4.1f) labsize(small))   ///
	note("") caption("")   ///
	graphregion(fcolor(white))  ///
	scheme(tufte)
*/
dpplot coef1, mcolor(black) msize(0.5) xlabel(-0.25(0.05)0.25) ylabel(,angle(0) nogrid) xline(0,lwidth(vthin) lc(black*0.5)) xline(0.133, lwidth(medthick) lp(shortdash) lc(black*1)) xtitle("系数") ytitle("概率密度") plotregion(style(none)) graphregion(color(white)) 
*图3
graph export "Table\安慰剂检验1.png", width(1000) replace

*安慰剂检验
use "data.dta", clear
cap erase "simulations.dta"
permute DID coef1 = _b[DID] se1 = _se[DID],  ///
	reps(1000) rseed(1010101010) saving("simulations.dta"):  ///
	reghdfe ESGEnd DID $cv, absorb(stkcd year)
	
use "simulations.dta", clear
dpplot coef1, mcolor(black) msize(0.5) xlabel(-0.15(0.05)0.15) ylabel(,angle(0) nogrid) xline(0,lwidth(vthin) lc(black*0.5)) xline(0.133, lwidth(medthick) lp(shortdash) lc(black*1)) xtitle("系数") ytitle("概率密度") plotregion(style(none)) graphregion(color(white)) 
*图3
graph export "Table\安慰剂检验.png", width(1000) replace

use "data.dta", clear
*稳健性检验
//替换Y
reghdfe ESGEnd DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
//双重聚类
reghdfe ESG DID $cv, absorb(stkcd year) vce(cluster cityid year) keepsingletons
est store m2
//省份年份固定
reghdfe ESG DID $cv, absorb(stkcd year provid#year) vce(cluster cityid) keepsingletons
est store m3
//行业年份固定
reghdfe ESG DID $cv, absorb(stkcd year indid#year) vce(cluster cityid) keepsingletons
est store m4
local model "m1 m2 m3 m4"
local mtitle "ESGEnd ESG ESG ESG"
local order "DID $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) t(%6.3f) obslast scalars(r2_a F) order(`order')
**表5
esttab `model' using "Table\表5.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')

//改变样本期2019发生新冠疫情
reghdfe ESG DID $cv if year>=2012 & year<=2019, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
//删除直辖市
reghdfe ESG DID $cv if Municipality==., absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m2
*PSM+DID
set seed 1010101
g tmp = runiform()
sort tmp
psmatch2 DID $cv, outcome(ESG) n(4) ate ties logit common
pstest $cv, both graph
drop tmp
reghdfe ESG DID $cv if _support!=0 & _weight!=0, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m3
local model "m1 m2 m3"
local mtitle "ESG ESG ESG"
local order "DID $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) t(%6.3f) obslast scalars(r2_a F) order(`order')
**表6
esttab `model' using "Table\表6.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')

*异质性检验
//产权性质
reghdfe ESG DID $cv if State==1, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
reghdfe ESG DID $cv if State==0, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m2
*污染行业
*《上市公司环保核查行业分类管理名录》
reghdfe ESG DID $cv if Poll==1, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m3
reghdfe ESG DID $cv if Poll==0, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m4
local model "m1 m2 m3 m4"
local mtitle "SOE NSOE POLL NPOLL"
local order "DID $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) t(%6.3f) obslast scalars(r2_a F) order(`order')
**表7
esttab `model' using "Table\表7.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')

*bdiff, group(State) model(reghdfe ESG DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons) reps(1000)

*bdiff, group(Poll) model(reghdfe ESG DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons) reps(1000)

*正面媒体关注
reghdfe ESG DID $cv if MediaAPosD==1, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
reghdfe ESG DID $cv if MediaAPosD==0, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m2
*负面媒体关注
reghdfe ESG DID $cv if MediaANegD==1, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m3
reghdfe ESG DID $cv if MediaANegD==0, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m4
local model "m1 m2 m3 m4"
local mtitle "MediaPos NMediaPos MediaNeg NMediaNeg"
local order "DID $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) t(%6.3f) obslast scalars(r2_a F) order(`order')
**表8
esttab `model' using "Table\表8.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')

*bdiff, group(MediaAPosD) model(reghdfe ESG DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons) reps(1000)

*bdiff, group(MediaANegD) model(reghdfe ESG DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons) reps(1000)

*作用机制
//钱雪松等（2024），缓解融资约束，融资效应
//银行借款、债券发行三个维度
reghdfe Loan DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
reghdfe Bond DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m2

//钱雪松等（2024），降低代理成本，治理效应
//管理费用率、内部控制
reghdfe Managefee DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m3
reghdfe lnIC DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m4

//参考冯永琦和胡玥（2024），胡妍等（2024），缓解信息不对称，信息效应
//信息透明度：盈余管理
//信息披露质量：考评等级
reghdfe DA DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m5
reghdfe Rank DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m6
local model "m1 m2 m3 m4 m5 m6"
local mtitle "Loan Bond Managefee lnIC DA Rank"
local order "DID $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) t(%6.3f) obslast scalars(r2_a F) order(`order')
**表9
esttab `model' using "Table\表9.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')

*相关经济后果：基于绿色转型的视角
*TFP
reghdfe TFP_LP DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m1
reghdfe TFP_LP DID ESG $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m2
*Green
reghdfe lnGreenApply DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m3
reghdfe lnGreenApply DID ESG $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m4

reghdfe lnGreenGrant DID $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m5
reghdfe lnGreenGrant DID ESG $cv, absorb(stkcd year) vce(cluster cityid) keepsingletons
est store m6
local model "m1 m2 m3 m4 m5 m6"
local mtitle "TFP_LP TFP_LP lnGreenApply lnGreenApply lnGreenGrant lnGreenGrant"
local order "DID ESG $cv"
esttab `model', mtitle(`mtitle') compress nogap star(* 0.1 ** 0.05 *** 0.01) ///
b(%6.3f) t(%6.3f) obslast scalars(r2_a F) order(`order')
**表10
esttab `model' using "Table\表10.rtf", mtitle(`mtitle') compress nogap ///
star(* 0.1 ** 0.05 *** 0.01) replace ///
b(%6.3f) se(%6.3f) obslast scalars(r2_a F) order(`order')