# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# labour_cost: seasonal labour cost (CNY/ha); checked labour, weeding_labour_cost.
# mulch_cost: plastic mulching film cost (CNY/ha); checked mulch, mulch_type.
# growth_regulator_cost: growth regulator cost (CNY/ha); checked biocide_cost, pesticide_cost.
# land_rent_cost: land rental cost (CNY/ha); checked land_prep_cost, variable_cost.
# spray_target: purpose of chemical spray in long; checked pest_species, disease.
# pest_species values not in terminag: mirid bug, Spodoptera litura.

carob_script <- function(path) {

"
Cotton farms and practices of insecticide sprays in Hebei, China, 15 years after Bt cotton commercial release

Data on a sample of cotton farms in Hebei province, out of which a sub-sample was followed about farmers' practices in chemical sprays to control cotton pests
"

	issues <- "
	Maximum seedcotton yield is 5250 kg/ha, above the cotton check; kept as reported.
	Two farms (312, 313) report own_mu > total_mu; kept as reported.
	Six farms report cotton variety area exceeding total_mu; kept as reported.
	One spray record (farm 617) lacks a spraying date; kept with NA date in long.
	labour_mu_cost is 10 RMB/mu (150 CNY/ha) for all 264 farms; kept as reported.
	16 villages could not be geocoded; coordinates fall back to GADM adm3 centroids.
	"

	notes <- "
	264 cotton farms in Hebei, China (2011); 93 tracked for chemical sprays (long).
	Units converted from List_variables: 1 Chinese pound = 0.5 kg, 1 mu = 1/15 ha.
	Chinese admin, village, variety, education, and spray target strings translated to English.
	County names mapped to GADM 4.1 adm3 (Jizhou=Ji, Shenzhou=Shen, Xinji=Shulu, etc.).
	Multiple cotton varieties per farm (32 farms) joined with \"; \"; rates area-weighted.
	Not processed: Farmers_opinions_evol.xlsx (except disease_important?) and Opinions_pest_change.xlsx: qualitative opinions.
	Not processed: Farm_families.xlsx member-level off-farm work and residency columns.
	Not processed: Cot_var_used.xlsx seed quality and price satisfaction opinion columns.
	"

	uri <- "doi:10.18167/DVN1/LWJOZQ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.cropro.2017.06.007",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;crop_price;fertilizer_cost;insecticide_cost;herbicide_cost;fungicide_cost;irrigation_cost;planting_cost;land_prep_cost;labour_cost;mulch_cost;growth_regulator_cost;land_rent_cost;disease_severity",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 80,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "ProductionCost_UnitArea.xlsx"]
	f2 <- ff[basename(ff) == "Farm_Land.xlsx"]
	f3 <- ff[basename(ff) == "Farm_families.xlsx"]
	f4 <- ff[basename(ff) == "Cot_var_used.xlsx"]
	f5 <- ff[basename(ff) == "Farmers_opinions_evol.xlsx"]
	f6 <- ff[basename(ff) == "Sub_Spray_Date_WhatControlled.xlsx"]

	# r1: farm-level cotton yield, selling price, and per-mu production costs (col_types="text" for decimal comma in ferti_mu_cost)
	r1 <- carobiner::read.excel(f1, sheet="ProductionCost_UnitArea", col_types="text")
	# r2: farm total and owned land area in mu
	r2 <- carobiner::read.excel(f2, sheet="Farm_Land")
	# r3: household member roster (gender, age, education)
	r3 <- carobiner::read.excel(f3, sheet="Farm_families")
	# r4: cotton varieties, sown area, seed rate, seed price, Bt and hybrid status
	r4 <- carobiner::read.excel(f4, sheet="Cot_var_used")
	# r5: farmer perceptions including disease importance rating
	r5 <- carobiner::read.excel(f5, sheet="Farmers_opinions_evol")
	# r6: chemical spray dates and controlled targets for 93 tracked farms
	r6 <- carobiner::read.excel(f6, sheet="Sub_Spray_Date_WhatControlled")

	# Admin and village translations to GADM 4.1 (Hebei, China) and pinyin
	adm2_map <- c(
		"保定" = "Baoding", "沧州" = "Cangzhou", "邯郸" = "Handan",
		"衡水" = "Hengshui", "石家庄" = "Shijiazhuang", "邢台" = "Xingtai"
	)
	# GADM 4.1 adm3 names: Jizhou="Ji", Shenzhou="Shen", Jingxian="Jing", Weixian="Wei", Xinji="Shulu"
	adm3_map <- c(
		"东光" = "Dongguang", "高阳" = "Gaoyang", "故城" = "Gucheng",
		"冀州" = "Ji", "景县" = "Jing", "南宫" = "Nangong",
		"曲周" = "Quzhou", "深州" = "Shen", "辛集" = "Shulu", "威县" = "Wei"
	)
	loc_map <- c(
		"北马庄" = "Beimazhuang", "北王庄" = "Beiwangzhuang", "大尚" = "Dashang",
		"大屯" = "Datun", "东河洼" = "Donghewa", "刘集" = "Liuji",
		"刘连城" = "Liuliancheng", "刘庄" = "Liuzhuang", "锚营" = "Maoying",
		"南大庄" = "Nandazhuang", "前刘邱" = "Qianliuqiu", "孙村" = "Suncun",
		"王谦寺" = "Wangqiansi", "张连城" = "Zhangliancheng", "张邱" = "Zhangqiu",
		"郑古庄" = "Zhengguzhuang"
	)

	# 1 mu = 1/15 ha (per_ha = 15); 1 Chinese pound (jin) = 0.5 kg -> yield * 7.5 kg/ha
	# One ferti_mu_cost value ("197,5") uses a decimal comma
	d1 <- data.frame(
		trial_id = trimws(as.character(r1$Farm_ID)),
		hhid = trimws(as.character(r1$Farm_ID)),
		country = "China",
		adm1 = "Hebei",
		adm2 = unname(adm2_map[trimws(as.character(r1$district))]),
		adm3 = unname(adm3_map[trimws(as.character(r1$county))]),
		location = unname(loc_map[trimws(as.character(r1$village))]),
		crop = "cotton",
		yield = as.numeric(trimws(r1$yield_lbpermu)) * 7.5,
		yield_part = "seed",
		crop_price = as.numeric(trimws(r1$seedcot_price_RMB_lb)) / 0.5,
		currency = "CNY",
		fertilizer_cost = as.numeric(gsub(",", ".", trimws(r1$ferti_mu_cost), fixed=TRUE)) * 15,
		insecticide_cost = as.numeric(trimws(r1$pestcontrol_mu_cost)) * 15,
		herbicide_cost = as.numeric(trimws(r1$herbicide_mu_cost)) * 15,
		fungicide_cost = as.numeric(trimws(r1$disease_mu_cost)) * 15,
		irrigation_cost = as.numeric(trimws(r1$irri_mu_cost)) * 15,
		planting_cost = as.numeric(trimws(r1$sowing_mu_cost)) * 15,
		land_prep_cost = as.numeric(trimws(r1$soil_prepa_mu_cost)) * 15,
		labour_cost = as.numeric(trimws(r1$labour_mu_cost)) * 15,
		mulch_cost = as.numeric(trimws(r1$plastic_mu_cost)) * 15,
		growth_regulator_cost = as.numeric(trimws(r1[["growth-regula_mu_cost"]])) * 15,
		land_rent_cost = as.numeric(trimws(r1$rent_mu)) * 15,
		mulch_type = ifelse(as.numeric(trimws(r1$plastic_mu_cost)) > 0, "plastic", "none"),
		date = trimws(as.character(r1$Nian)),
		survey_year = as.integer(trimws(r1$Nian)),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	# d2: farm total and owned land in ha
	d2 <- data.frame(
		hhid = trimws(as.character(r2$Farm_ID)),
		farmland = as.numeric(r2$total_mu) / 15,
		farmland_owned = as.numeric(r2$own_mu) / 15
	)

	# d3: household demographics and household head attributes from roster
	edu_map <- c(
		"文盲" = "none", "幼儿园" = "preschool", "幼儿园园" = "preschool",
		"小学" = "primary", "初中" = "lower secondary", "高中" = "upper secondary",
		"中专" = "vocational secondary", "大专" = "college",
		"大学" = "university", "大本" = "university", "硕士" = "master"
	)
	sex_map <- c("男" = "male", "女" = "female")
	d3m <- data.frame(
		hhid = trimws(as.character(r3$Farm_ID)),
		member = trimws(as.character(r3$Member_ID)),
		sex = unname(sex_map[trimws(as.character(r3$gender))]),
		age = as.numeric(r3$age),
		education = unname(edu_map[trimws(as.character(r3$education))])
	)
	d3 <- data.frame(
		hhid = sort(unique(d3m$hhid))
	)
	spl <- split(d3m, d3m$hhid)[d3$hhid]
	d3$hh_size <- vapply(spl, nrow, integer(1))
	d3$hh_adult_women <- vapply(spl, function(x) sum(x$sex == "female" & x$age >= 18, na.rm=TRUE), integer(1))
	d3$hh_adult_men <- vapply(spl, function(x) sum(x$sex == "male" & x$age >= 18, na.rm=TRUE), integer(1))
	d3$hh_child_5 <- vapply(spl, function(x) sum(x$age < 5, na.rm=TRUE), integer(1))
	d3$hh_child_18 <- vapply(spl, function(x) sum(x$age < 18, na.rm=TRUE), integer(1))
	d3$hh_elders <- vapply(spl, function(x) sum(x$age > 65, na.rm=TRUE), integer(1))
	d3$hh_elder_women <- vapply(spl, function(x) sum(x$sex == "female" & x$age > 65, na.rm=TRUE), integer(1))
	d3$hh_elder_men <- vapply(spl, function(x) sum(x$sex == "male" & x$age > 65, na.rm=TRUE), integer(1))
	d3h <- d3m[d3m$member == "户主", c("hhid", "sex", "age", "education")]
	d3 <- merge(d3, d3h, by="hhid", all.x=TRUE)

	# d4: cotton varieties, cotton area, seed rate, and seed price aggregated per farm
	var_map <- c(
		"08克" = "08 Ke", "17—6" = "17-6", "284" = "284", "29" = "29", "298" = "298",
		"2998" = "2998", "3+1" = "3+1", "616" = "616", "668" = "668", "6683" = "6683",
		"688" = "688", "6883" = "6883", "698" = "698", "71—3" = "71-3", "7668" = "7668",
		"7886" = "7886", "7特" = "7 Te", "958" = "958", "GK—30" = "GK-30", "GK164" = "GK164",
		"七特" = "Qite", "不知道" = NA_character_, "乐土001" = "Letu 001", "冀丰196" = "Jifeng 196",
		"冀丰197" = "Jifeng 197", "冀丰554" = "Jifeng 554", "冀丰88" = "Jifeng 88",
		"冀友768" = "Jiyou 768", "冀杂999" = "Jiza 999", "冀棉" = "Jimian",
		"冀棉169" = "Jimian 169", "冀棉598" = "Jimian 598", "冀棉66" = "Jimian 66",
		"冀棉69" = "Jimian 69", "冀棉8" = "Jimian 8", "冀棉958" = "Jimian 958",
		"冀科" = "Jike", "千斤棉" = "Qianjinmian", "国欣" = "Guoxin", "国欣2" = "Guoxin 2",
		"国欣3" = "Guoxin 3", "国欣35" = "Guoxin 35", "国欣4" = "Guoxin 4",
		"国欣棉" = "Guoxinmian", "大铃棉" = "Dalingmian", "大高花" = "Dagaohua",
		"宏瑞" = "Hongrui", "希普" = "Xipu", "希普1" = "Xipu 1", "希普4" = "Xipu 4",
		"希普5" = "Xipu 5", "希普6" = "Xipu 6", "抗虫189" = "Kangchong 189",
		"抗虫8" = "Kangchong 8", "散种" = "bulk seed", "无信息" = NA_character_,
		"春秋18" = "Chunqiu 18", "晋棉38" = "Jinmian 38", "欣抗4" = "Xinkang 4",
		"狂风6" = "Kuangfeng 6", "生棉1" = "Shengmian 1", "神牛" = "Shenniu",
		"自留种" = "farm-saved", "邯郸103" = "Handan 103", "邯郸33" = "Handan 33",
		"邯郸34" = "Handan 34", "邯郸4" = "Handan 4", "银瑞" = "Yinrui",
		"银硕116" = "Yinshuo 116", "长青6" = "Changqing 6", "顺心" = "Shunxin",
		"鲁棉28" = "Lumian 28", "鲁棉29" = "Lumian 29", "鲁棉3" = "Lumian 3"
	)
	bt_map <- c("是" = "Bt", "否" = "non-Bt", "不知道" = NA_character_, "没判断" = NA_character_)
	d4v <- data.frame(
		hhid = trimws(as.character(r4$Farm_ID)),
		variety = unname(var_map[trimws(as.character(r4$var_name))]),
		area = as.numeric(r4$var_area) / 15,
		seed_rate = as.numeric(r4$Seed_lb_mu) * 7.5,
		seed_price = as.numeric(r4$seedprice_rmb_lb) / 0.5,
		variety_traits = unname(bt_map[trimws(as.character(r4[["Bt?"]]))]),
		variety_type = ifelse(trimws(as.character(r4[["hybrid?"]])) == "是", "hybrid", NA_character_)
	)
	wmean <- function(v, w) {
		ok <- !is.na(v)
		if (!any(ok)) return(NA_real_)
		if (all(!is.na(w[ok])) && sum(w[ok]) > 0) stats::weighted.mean(v[ok], w[ok]) else mean(v[ok])
	}
	vsp <- split(d4v, d4v$hhid)
	d4 <- data.frame(
		hhid = names(vsp),
		field_size = vapply(vsp, function(x) if (all(is.na(x$area))) NA_real_ else sum(x$area, na.rm=TRUE), numeric(1)),
		variety = vapply(vsp, function(x) {
			u <- unique(stats::na.omit(x$variety))
			if (length(u)) paste(u, collapse="; ") else NA_character_
		}, character(1)),
		variety_type = vapply(vsp, function(x) {
			u <- unique(stats::na.omit(x$variety_type))
			if (length(u)) paste(u, collapse="; ") else NA_character_
		}, character(1)),
		variety_traits = vapply(vsp, function(x) {
			u <- unique(stats::na.omit(x$variety_traits))
			if (length(u)) paste(u, collapse="; ") else NA_character_
		}, character(1)),
		seed_rate = vapply(vsp, function(x) wmean(x$seed_rate, x$area), numeric(1)),
		seed_price = vapply(vsp, function(x) wmean(x$seed_price, x$area), numeric(1)),
		row.names = NULL
	)

	# d5: disease severity perception
	dis_map <- c(
		"不严重" = "mild", "严重" = "severe", "非常严重" = "very severe",
		"不知道" = NA_character_, "没回答" = NA_character_
	)
	d5 <- data.frame(
		hhid = trimws(as.character(r5$Farm_ID)),
		disease_severity = unname(dis_map[trimws(as.character(r5[["disease_important?"]]))])
	)

	# d6 & dlong: chemical spray dates and targets (93 tracked farms)
	target_map <- c(
		"蚜虫" = "aphid", "棉铃虫" = "Helicoverpa armigera", "盲蝽蟓" = "mirid bug",
		"红蜘蛛" = "spider mite", "斜纹夜蛾" = "Spodoptera litura",
		"病害" = "disease", "草害" = "weeds", "叶面肥" = "foliar fertilizer",
		"缩节胺" = "mepiquat chloride", "其他" = "other"
	)
	pests <- c("aphid", "Helicoverpa armigera", "mirid bug", "spider mite", "Spodoptera litura")
	tgt <- unname(target_map[trimws(as.character(r6$pest_controlled))])
	dlong <- data.frame(
		hhid = trimws(as.character(r6$Farm_ID)),
		date = as.character(as.Date(r6$Date_spraying, tz="UTC")),
		pest_species = ifelse(tgt %in% pests, tgt, NA_character_),
		spray_target = tgt
	)
	dlong$order <- as.integer(stats::ave(seq_len(nrow(dlong)), dlong$hhid, dlong$date, FUN=seq_along))

	ssp <- split(dlong, dlong$hhid)
	d6 <- data.frame(
		hhid = names(ssp),
		insecticide_times = vapply(ssp, function(x) length(unique(x$date[!is.na(x$pest_species) & !is.na(x$date)])), integer(1)),
		fungicide_times = vapply(ssp, function(x) length(unique(x$date[x$spray_target == "disease" & !is.na(x$date)])), integer(1)),
		herbicide_times = vapply(ssp, function(x) length(unique(x$date[x$spray_target == "weeds" & !is.na(x$date)])), integer(1)),
		foliar_fertilizer_used = vapply(ssp, function(x) any(x$spray_target == "foliar fertilizer", na.rm=TRUE), logical(1)),
		row.names = NULL
	)

	# Coordinates: GADM 4.1 adm3 centroids and max boundary radii (m)
	geo <- data.frame(
		adm2 = c("Hengshui", "Handan", "Hengshui", "Hengshui", "Baoding", "Hengshui", "Xingtai", "Xingtai", "Shijiazhuang", "Cangzhou"),
		adm3 = c("Gucheng", "Quzhou", "Ji", "Shen", "Gaoyang", "Jing", "Wei", "Nangong", "Shulu", "Dongguang"),
		longitude = c(115.8750, 114.9993, 115.5151, 115.6205, 115.8496, 116.1782, 115.4097, 115.5455, 115.2561, 116.6821),
		latitude = c(37.2989, 36.7695, 37.5209, 37.9508, 38.6463, 37.6673, 37.0773, 37.2697, 37.8837, 37.8902),
		geo_uncertainty = c(37586, 26992, 31083, 33186, 21062, 30599, 29434, 39642, 29468, 22159),
		geo_source = "GADM 4.1, adm3"
	)

	# Assemble final d
	d <- merge(d1, d2, by="hhid", all.x=TRUE)
	d <- merge(d, d3, by="hhid", all.x=TRUE)
	d <- merge(d, d4, by="hhid", all.x=TRUE)
	d <- merge(d, d5, by="hhid", all.x=TRUE)
	d <- merge(d, d6, by="hhid", all.x=TRUE)
	d <- merge(d, geo, by=c("adm2", "adm3"), all.x=TRUE)

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
