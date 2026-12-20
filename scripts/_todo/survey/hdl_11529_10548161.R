# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# green_cob_yield: fresh green-cob maize yield (kg/ha); terminag yield_part has no cob value for dual harvests.
# land_prep_implement: "traditional plough" not in terminag values_implement.

carob_script <- function(path) {

"
Livelihood Impacts of Commercial Maize Production in the Plateau Ecology of Odisha, India.

Large tracts of land in the upland plateau ecology of Odisha are not suitable for rice production and are largely left fallow. In Mayurbhanj district of the plateau area, nearly half of the total cultivable area (43%) falls into the upland category that is not very suitable for growing rice. The tribal farming population either leave this land fallow or grow short duration rice during rainy season with very low productivity. Some farmers also grow traditional maize varieties with low yields and mostly for household consumption.
Since 2013, CSISA has been engaged in efforts to sustainably intensify maize production in Mayurbhanj district, working towards enhancing farmers' access to modern inputs (especially hybrid seed and machinery services for line-sowing), providing training on best agronomic practices, and linking them with output markets, especially poultry feed mills located in the coastal area of Odisha.
While there is evidence that the number of farmers engaged in commercial maize production is rapidly growing, there has been no systematic and representative assessment of farmers' maize growing practices and the impacts that commercial maize production has had on farmers' livelihoods.
The objectives of this study are: (1) current maize growing practices, (2) marketing practices and profitability of maize production, and (3) livelihood impacts of commercial maize production in a remote tribal area of Odisha.
"

	issues <- "
	Rows with land unit Mana lack area and per-ha rates because Mana varies locally in Odisha.
	On dual-harvest plots (dry grain and green cobs), yield covers only dry grain; green_cob_yield holds cobs.
	Nine plots applied NPK of unspecified grade; elemental N, P, and K are set to NA for those plots.
	Three plots applied zinc sulfate of unspecified hydrate form; Zn_fertilizer is NA for those plots.
	Five corrupt GPS altitudes (<50 m in Mayurbhanj plateau) and one Andhra Pradesh GPS point were set to NA.
	"

	notes <- "
	Household and focal-plot maize survey in Mayurbhanj, Odisha, India (Kharif 2015-2017, CSISA).
	WheatPlot.dta stores the Kharif 2017 focal maize plot module (recycled wheat questionnaire template).
	Acre = 0.4046863 ha, decimal = 1/100 acre, guntha = 1/40 acre; Mana is unconverted (undefined locally).
	Labour hours are converted to person-days assuming 8 hours per person-day.
	Household GPS coordinates are used where valid, falling back to source village GPS for 18 missing/corrupt rows.
	Not processed: WheatPlot.dta organic manure amounts recorded in bullock/tractor carts (no weight conversion) and shelling/drying details.
	Not processed: Non-maize plot modules, maize marketing transactions, food/fuel consumption, non-farm income, credit, assets, and ZT opinions.
	Not processed: Comments.dta, InfoSources.dta, SocialCap.dta, ServiceAvailable.dta, Machinery.dta, Things.dta, ImprovedWheat.dta, ZTW_Use.dta, ZT_SP_Details.dta, MaizeMkt.dta, Ag_Income_Source.dta, First_NonFarm_Income.dta, Second_NonFarm_Income.dta, Credit.dta, Durable_Cons.dta, *_FoodFuel_Cons.dta, Non_HH_Family - Blurred.dta.
	"

	uri <- "hdl:11529/10548161"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "CSISA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;green_cob_yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "MaizeAgronomy.dta"]
	f2 <- ff[basename(ff) == "WheatPlot.dta"]
	f3 <- ff[basename(ff) == "HH_Plots - Blurred.dta"]
	f4 <- ff[basename(ff) == "MaizeAdopt, shared - Blurred.dta"]
	f5 <- ff[basename(ff) == "LandInfo.dta"]
	f6 <- ff[basename(ff) == "HH_Member - Blurred.dta"]
	f7 <- ff[basename(ff) == "Sampling_Frame.dta"]

	# r1: household x season x system maize cultivation (Kharif 2015-2017)
	r1 <- carobiner::read.dta(f1, unlabel=FALSE)
	# r2: Kharif 2017 focal maize plot agronomy (recycled wheat template)
	r2 <- carobiner::read.dta(f2, unlabel=FALSE)
	# r3: household plots (soil texture, landscape, irrigation, tenure)
	r3 <- carobiner::read.dta(f3, unlabel=FALSE)
	# r4: household adoption, utilities, interview date, village names
	r4 <- carobiner::read.dta(f4, unlabel=FALSE)
	# r5: household landholdings and irrigated land
	r5 <- carobiner::read.dta(f5, unlabel=FALSE)
	# r6: household roster (head demographics)
	r6 <- carobiner::read.dta(f6, unlabel=FALSE)
	# r7: sampling frame with household and village GPS coordinates
	r7 <- carobiner::read.dta(f7, unlabel=FALSE)

	# Helper to convert Odisha land units to ha; Mana is left NA (undefined local unit)
	to_ha <- function(area, unit) {
		u <- as.character(haven::as_factor(unit))
		u[is.na(u)] <- ""
		a <- as.numeric(haven::zap_labels(area))
		ha <- rep(NA_real_, length(a))
		ha[u == "Acre"] <- a[u == "Acre"] * 0.4046863
		ha[u == "Decimal"] <- a[u == "Decimal"] * 0.4046863 / 100
		ha[u == "Guntha"] <- a[u == "Guntha"] * 0.4046863 / 40
		ha
	}

	# d1: household x season x system maize records from r1 (2015-2017 Kharif)
	extract_sys <- function(pfx, vtype, pmethod) {
		yn <- as.character(haven::as_factor(r1[[paste0(pfx, "_MzCultYN")]]))
		ha <- to_ha(r1[[paste0(pfx, "_TotalMzArea")]], r1[[paste0(pfx, "_LandUnit")]])
		keep <- (!is.na(yn) & yn == "Yes") | (!is.na(ha) & ha > 0)
		sold_dg <- as.numeric(haven::zap_labels(r1[[paste0(pfx, "_DryGrainSoldQty")]]))
		cons_dg <- as.numeric(haven::zap_labels(r1[[paste0(pfx, "_DryGrainConsQty")]]))
		amt_dg <- as.numeric(haven::zap_labels(r1[[paste0(pfx, "_DryGrainSoldAmt")]]))
		sold_gc <- as.numeric(haven::zap_labels(r1[[paste0(pfx, "_GrnCobSoldQty")]]))
		cons_gc <- as.numeric(haven::zap_labels(r1[[paste0(pfx, "_GrnCobConsQty")]]))
		# Quantities are in quintals (1 quintal = 100 kg)
		dg_kg <- ifelse(is.na(sold_dg) & is.na(cons_dg), NA_real_,
			(ifelse(is.na(sold_dg), 0, sold_dg) + ifelse(is.na(cons_dg), 0, cons_dg)) * 100)
		gc_kg <- ifelse(is.na(sold_gc) & is.na(cons_gc), NA_real_,
			(ifelse(is.na(sold_gc), 0, sold_gc) + ifelse(is.na(cons_gc), 0, cons_gc)) * 100)
		# Only compute grain yield when dry grain > 0 (or both dry and cob are 0); green-cob-only harvests have NA grain yield
		yld_dg <- ifelse(!is.na(ha) & ha > 0 & !is.na(dg_kg) & (dg_kg > 0 | is.na(gc_kg) | gc_kg == 0), dg_kg / ha, NA_real_)
		yld_gc <- ifelse(!is.na(ha) & ha > 0 & !is.na(gc_kg) & gc_kg > 0, gc_kg / ha, NA_real_)
		price <- ifelse(!is.na(sold_dg) & sold_dg > 0 & !is.na(amt_dg), amt_dg / (sold_dg * 100), NA_real_)
		seas_raw <- as.character(haven::as_factor(r1$MaizeAgronomyID))
		yr <- sub("^Kharif ", "", seas_raw)
		out <- data.frame(
			hhid = as.character(haven::zap_labels(r1$Respondent_ID)),
			year = yr,
			season = "kharif",
			variety_type = vtype,
			pm_key = pmethod,
			planting_method = pmethod,
			field_size = ha,
			yield = yld_dg,
			green_cob_yield = yld_gc,
			crop_amount_sold = ifelse(!is.na(sold_dg), sold_dg * 100, NA_real_),
			crop_price = price,
			stringsAsFactors = FALSE
		)
		out[keep, ]
	}

	d1 <- rbind(
		extract_sys("ManLocal", "local", "manual"),
		extract_sys("ManHyb", "hybrid", "manual"),
		extract_sys("LSLocal", "local", "mechanized line sowing"),
		extract_sys("LSHybrid", "hybrid", "mechanized line sowing")
	)

	# d2: Kharif 2017 focal maize plot agronomy from r2
	ha2 <- to_ha(r2$WheatArea, r2$WheatPlot_LandUnit)
	v2_raw <- as.character(haven::as_factor(r2$WheatVariety))
	v2_oth <- trimws(as.character(r2$WheatVariety_other))
	v2 <- ifelse(v2_raw == "Other (specify)" & nzchar(v2_oth), v2_oth, v2_raw)
	v2[v2 == "Desi maka (local variety)"] <- "Desi maka"
	vt2 <- ifelse(v2_raw == "Desi maka (local variety)", "local", ifelse(!is.na(v2_raw), "hybrid", NA_character_))

	sow2_raw <- as.character(haven::as_factor(r2$WheatSowMethod))
	sow2_raw[is.na(sow2_raw)] <- ""
	pm2 <- rep(NA_character_, nrow(r2))
	pm2[sow2_raw == "Traditional manual sowing"] <- "manual"
	pm2[sow2_raw == "Manual line-sowing using rope marker"] <- "line sowing"
	pm2[sow2_raw == "Line-sowing using seed drill"] <- "mechanized line sowing"
	# In r1, manual line-sowing with rope marker is grouped under Man* (manual), while seed drill is LS*
	pm2_key <- ifelse(pm2 == "mechanized line sowing", "mechanized line sowing", ifelse(!is.na(pm2), "manual", NA_character_))

	# Planting and harvest dates in Kharif 2017
	mon_map <- c(June="06", July="07", August="08", October="10", November="11", December="12")
	pmon <- mon_map[as.character(haven::as_factor(r2$WheatMonth))]
	pday <- as.integer(haven::zap_labels(r2$WheatDay))
	pdate2 <- ifelse(!is.na(pmon) & !is.na(pday), sprintf("2017-%s-%02d", pmon, pday), NA_character_)
	hmon <- mon_map[as.character(haven::as_factor(r2$WheatHarvMonth))]
	hday <- as.integer(haven::zap_labels(r2$WheatHarvDay))
	hdate2 <- ifelse(!is.na(hmon) & !is.na(hday), sprintf("2017-%s-%02d", hmon, hday), NA_character_)

	# Harvest quantities (cleaned *compl columns move 2 mis-coded green-cob entries out of dry grain)
	du2 <- as.character(haven::as_factor(r2$WheatHarvUnit_drycompl))
	du2[is.na(du2)] <- ""
	dq2 <- as.numeric(haven::zap_labels(r2$WheatGrainQuant_drycompl))
	dg2_kg <- rep(NA_real_, nrow(r2))
	dg2_kg[du2 == "kg dry grains"] <- dq2[du2 == "kg dry grains"]
	dg2_kg[du2 == "quintals dry grains"] <- dq2[du2 == "quintals dry grains"] * 100
	cu2 <- as.character(haven::as_factor(r2$WheatHarvUnit_cobcompl))
	cu2[is.na(cu2)] <- ""
	cq2 <- as.numeric(haven::zap_labels(r2$WheatGrainQuant_cobcompl))
	gc2_kg <- rep(NA_real_, nrow(r2))
	gc2_kg[cu2 == "kg green cobs"] <- cq2[cu2 == "kg green cobs"]
	gc2_kg[cu2 == "quintals green cobs"] <- cq2[cu2 == "quintals green cobs"] * 100
	yld2_dg <- ifelse(!is.na(ha2) & ha2 > 0 & !is.na(dg2_kg) & dg2_kg > 0, dg2_kg / ha2, NA_real_)
	yld2_gc <- ifelse(!is.na(ha2) & ha2 > 0 & !is.na(gc2_kg) & gc2_kg > 0, gc2_kg / ha2, NA_real_)

	# Mineral fertilizers (kg/plot -> elemental kg/ha; NPK grade and ZnSO4 hydrate are unspecified)
	u_yn <- as.character(haven::as_factor(r2$WhtUreaYN)) == "Yes"
	d_yn <- as.character(haven::as_factor(r2$WhtDAPYN)) == "Yes"
	npk_yn <- as.character(haven::as_factor(r2$WhtNPKYN)) == "Yes"
	m_yn <- as.character(haven::as_factor(r2$WhtMOPYN)) == "Yes"
	z_yn <- as.character(haven::as_factor(r2$WhtZincYN)) == "Yes"
	u_kg <- ifelse(is.na(u_yn) | !u_yn, 0, as.numeric(haven::zap_labels(r2$WhtUreaQuant)))
	d_kg <- ifelse(is.na(d_yn) | !d_yn, 0, as.numeric(haven::zap_labels(r2$WhtDAPQuant)))
	m_kg <- ifelse(is.na(m_yn) | !m_yn, 0, as.numeric(haven::zap_labels(r2$WhtMOPQuant)))
	fert_used2 <- ifelse(is.na(u_yn), NA, u_yn | d_yn | npk_yn | m_yn | z_yn)
	fert_type2 <- vapply(seq_len(nrow(r2)), function(i) {
		if (is.na(fert_used2[i])) return(NA_character_)
		ft <- c(if (isTRUE(u_yn[i])) "urea", if (isTRUE(d_yn[i])) "DAP",
			if (isTRUE(npk_yn[i])) "NPK", if (isTRUE(m_yn[i])) "KCl", if (isTRUE(z_yn[i])) "ZnSO4")
		if (length(ft) == 0) "none" else paste(ft, collapse="; ")
	}, character(1))
	N2 <- ifelse(!is.na(ha2) & ha2 > 0 & !isTRUE(FALSE) & !is.na(npk_yn) & !npk_yn, (u_kg * 0.46 + d_kg * 0.18) / ha2, NA_real_)
	P2 <- ifelse(!is.na(ha2) & ha2 > 0 & !is.na(npk_yn) & !npk_yn, (d_kg * 0.201) / ha2, NA_real_)
	K2 <- ifelse(!is.na(ha2) & ha2 > 0 & !is.na(npk_yn) & !npk_yn, (m_kg * 0.498) / ha2, NA_real_)
	Zn2 <- ifelse(!is.na(ha2) & ha2 > 0 & !is.na(z_yn) & !z_yn, 0, NA_real_)

	# Organic amendments (9999 is sentinel missing code; bullock/tractor carts lack kg conversion)
	gm_yn <- as.character(haven::as_factor(r2$WhtGreenYN)) == "Yes"
	fym_yn <- as.character(haven::as_factor(r2$WhtManureYN)) == "Yes"
	pl_yn <- as.character(haven::as_factor(r2$WhtPoultryYN)) == "Yes"
	vc_yn <- as.character(haven::as_factor(r2$WhtCompostYN)) == "Yes"
	om_used2 <- ifelse(is.na(gm_yn), NA, gm_yn | fym_yn | pl_yn | vc_yn)
	om_type2 <- vapply(seq_len(nrow(r2)), function(i) {
		if (is.na(om_used2[i])) return(NA_character_)
		ot <- c(if (isTRUE(gm_yn[i])) "green manure", if (isTRUE(fym_yn[i])) "farmyard manure",
			if (isTRUE(pl_yn[i])) "poultry manure", if (isTRUE(vc_yn[i])) "vermicompost")
		if (length(ot) == 0) "none" else paste(ot, collapse="; ")
	}, character(1))

	# Land preparation traction & implement
	tp_raw <- as.character(haven::as_factor(r2$WheatTillPower))
	traction2 <- c("2-wheel tractor"="2 wheel tractor", "4-wheel tractor"="4 wheel tractor",
		"Animal traction"="animal", "Manual labor (using hand hoe)"="manual")[tp_raw]
	ti_raw <- as.character(haven::as_factor(r2$WheatTillimplementcompl))
	impl2 <- c("Cultivator"="cultivator", "Handhoe"="hoe", "Rotavator"="rotovator",
		"Traditional plough"="traditional plough")[ti_raw]

	# Previous crop (Rabi 2016/17; fallback to Kharif 2016 if Rabi fallow) and crop rotation
	crop_map <- c("Fallow"="none", "Paddy"="rice", "Pulses"="pulse", "Vegetables"="vegetable", "Maize"="maize")
	pr_r17 <- crop_map[as.character(haven::as_factor(r2$PrecedRabi16_17))]
	pr_k16 <- crop_map[as.character(haven::as_factor(r2$PrecedKharif16))]
	pr_r16 <- crop_map[as.character(haven::as_factor(r2$PrecedRabi15_16))]
	pr_k15 <- crop_map[as.character(haven::as_factor(r2$PrecedKharif15))]
	prev_crop2 <- ifelse(pr_r17 == "none" & !is.na(pr_k16), pr_k16, pr_r17)
	prev_res_raw <- ifelse(pr_r17 == "none", as.character(haven::as_factor(r2$PrecedResKharif16)),
		as.character(haven::as_factor(r2$PrecedResRabi16_17)))
	prev_burnt2 <- ifelse(is.na(prev_res_raw), NA, prev_res_raw == "Burned them on the plot")
	rot2 <- ifelse(!is.na(pr_k15) & !is.na(pr_k16), paste(pr_k15, pr_r16, pr_k16, pr_r17, "maize", sep=";"), NA_character_)
	rot2 <- gsub("(none;)+", "", rot2)

	# Weeding and crop protection
	wnum2 <- as.integer(haven::zap_labels(r2$WheatWeedingNum))
	w1_raw <- as.character(haven::as_factor(r2$WheatWeeding1))
	wmeth2 <- c("Herbicides"="herbicide", "Manual weeding"="manual", "Mechanical weeding (power weeder)"="mechanical")[w1_raw]
	herb_used2 <- ifelse(is.na(wnum2), NA, !is.na(w1_raw) & w1_raw == "Herbicides")
	fung_used2 <- ifelse(is.na(r2$WheatPesticideYN), NA, as.character(haven::as_factor(r2$WheatPesticideYN)) == "Yes")
	insec_used2 <- ifelse(is.na(r2$WheatInsecticideYN), NA, as.character(haven::as_factor(r2$WheatInsecticideYN)) == "Yes")

	# Costs (INR/ha)
	z0 <- function(x) { v <- as.numeric(haven::zap_labels(x)); ifelse(is.na(v), 0, v) }
	lp_exp <- z0(r2$WheatTillExpense) + z0(r2$WheatTillFuelExp) + z0(r2$WhtHiredSoilExpense)
	pl_exp <- z0(r2$WheatSowExpense) + z0(r2$WhtHireSowExpense)
	# Labour hours -> person-days/ha assuming 8 hours per person-day
	fam_hrs <- z0(r2$WhtSoilPrepManHours) + z0(r2$WhtSowManHours) + z0(r2$WhtFertManHours) +
		z0(r2$WhtWeedManHours) + z0(r2$WhtPestManHours) + z0(r2$WhtHarvManHours)
	hir_hrs <- z0(r2$WhtHiredSoilLabor) + z0(r2$WhtHireSowHours) + z0(r2$WhtFertHireHours) +
		z0(r2$WhtWeedHireHours) + z0(r2$WhtPestHireHours) + z0(r2$WhtHarvHireHours)
	weed_hrs <- z0(r2$WhtWeedManHours) + z0(r2$WhtWeedHireHours)
	fert_hrs <- z0(r2$WhtFertManHours) + z0(r2$WhtFertHireHours)

	# Stress / crop damage ("Pani jyada ho gaya" = Hindi for excess water / waterlogging)
	dc_raw <- as.character(haven::as_factor(r2$DamageCause))
	dc_raw[is.na(dc_raw)] <- ""
	dc_oth <- tolower(trimws(as.character(r2$DamageCause_other)))
	dc_oth[is.na(dc_oth)] <- ""
	stress2 <- rep(NA_character_, nrow(r2))
	stress2[dc_raw == "Birds"] <- "birds"
	stress2[dc_raw == "Rats/other rodents"] <- "rodents"
	stress2[dc_raw == "Storm"] <- "wind"
	stress2[dc_raw == "Other pest"] <- "pests"
	stress2[grepl("water|pani", dc_oth)] <- "excess water"
	stress2[grepl("rain|dry", dc_oth)] <- "drought"
	stress2[grepl("birds.*animal", dc_oth)] <- "birds; wild animals"
	stress2[grepl("rats.*parrot", dc_oth)] <- "rodents; birds"
	drought2 <- ifelse(is.na(r2$WheatDamageYN), NA, !is.na(stress2) & grepl("drought", stress2))
	wlog2 <- ifelse(is.na(r2$WheatDamageYN), NA, !is.na(stress2) & grepl("excess water", stress2))

	d2 <- data.frame(
		hhid = as.character(haven::zap_labels(r2$Respondent_ID)),
		year = "2017",
		field_id = as.character(haven::zap_labels(r2$WhtPlot)),
		variety_type = vt2,
		pm_key = pm2_key,
		planting_method_plot = pm2,
		variety = v2,
		planting_date = pdate2,
		harvest_date = hdate2,
		field_size_plot = ha2,
		yield_plot = yld2_dg,
		green_cob_yield_plot = yld2_gc,
		seed_rate = ifelse(!is.na(ha2) & ha2 > 0, as.numeric(haven::zap_labels(r2$WheatSeedAmount)) / ha2, NA_real_),
		seed_price = as.numeric(haven::zap_labels(r2$WheatSeedPrice)),
		fertilizer_used = fert_used2,
		fertilizer_type = fert_type2,
		N_fertilizer = N2,
		P_fertilizer = P2,
		K_fertilizer = K2,
		Zn_fertilizer = Zn2,
		N_splits = ifelse(is.na(u_yn), NA_integer_, ifelse(u_yn, as.integer(haven::zap_labels(r2$WhtUreaNumber)), 0L)),
		lime_used = ifelse(is.na(r2$WhtLimeYN), NA, as.character(haven::as_factor(r2$WhtLimeYN)) == "Yes"),
		lime = ifelse(is.na(r2$WhtLimeYN), NA_real_, 0),
		OM_used = om_used2,
		OM_type = om_type2,
		OM_transp_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WhtOrgTranspExp),
			as.numeric(haven::zap_labels(r2$WhtOrgTranspExp)) / ha2, NA_real_),
		land_prep_traction = unname(traction2),
		land_prep_implement = unname(impl2),
		land_prep_cost = ifelse(!is.na(ha2) & ha2 > 0 & lp_exp > 0, lp_exp / ha2, NA_real_),
		planting_cost = ifelse(!is.na(ha2) & ha2 > 0 & pl_exp > 0, pl_exp / ha2, NA_real_),
		previous_crop = unname(prev_crop2),
		previous_crop_residue_management = tolower(prev_res_raw),
		previous_crop_burnt = prev_burnt2,
		crop_rotation = rot2,
		weeding_done = ifelse(is.na(wnum2), NA, wnum2 > 0L),
		weeding_times = wnum2,
		weeding_method = unname(wmeth2),
		weeding_labour = ifelse(!is.na(ha2) & ha2 > 0, (weed_hrs / 8) / ha2, NA_real_),
		weeding_labour_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WhtWeedHireExpense),
			as.numeric(haven::zap_labels(r2$WhtWeedHireExpense)) / ha2, NA_real_),
		fertilizer_labour = ifelse(!is.na(ha2) & ha2 > 0, (fert_hrs / 8) / ha2, NA_real_),
		labour = ifelse(!is.na(ha2) & ha2 > 0, ((fam_hrs + hir_hrs) / 8) / ha2, NA_real_),
		plot_labour_hh = fam_hrs / 8,
		plot_labour_hired = hir_hrs / 8,
		herbicide_used = herb_used2,
		herbicide_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WheatHerbicideExp),
			as.numeric(haven::zap_labels(r2$WheatHerbicideExp)) / ha2, NA_real_),
		herbicide_app_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WheatHerbExpense),
			as.numeric(haven::zap_labels(r2$WheatHerbExpense)) / ha2, NA_real_),
		fungicide_used = fung_used2,
		fungicide_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WheatPesticideExp),
			as.numeric(haven::zap_labels(r2$WheatPesticideExp)) / ha2, NA_real_),
		fungicide_app_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WheatPestExpense),
			as.numeric(haven::zap_labels(r2$WheatPestExpense)) / ha2, NA_real_),
		insecticide_used = insec_used2,
		insecticide_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WheatInsecticideExp),
			as.numeric(haven::zap_labels(r2$WheatInsecticideExp)) / ha2, NA_real_),
		harvest_cost = ifelse(!is.na(ha2) & ha2 > 0 & !is.na(r2$WhtHarvHireExpense),
			as.numeric(haven::zap_labels(r2$WhtHarvHireExpense)) / ha2, NA_real_),
		stress = stress2,
		drought = drought2,
		waterlogging = wlog2,
		stringsAsFactors = FALSE
	)
	d2 <- d2[!is.na(r2$WheatArea), ]

	# d3: plot soil, landscape, irrigation, tenure from r3
	stex3 <- tolower(as.character(haven::as_factor(r3$HH_PlotSoil)))
	stex3[stex3 == "sandy"] <- "sand"
	irsrc_raw <- as.character(haven::as_factor(r3$HH_PlotIrrigation))
	irsrc_raw[is.na(irsrc_raw)] <- ""
	irsrc_oth <- tolower(trimws(as.character(r3$HH_PlotIrrigation_other)))
	irsrc_oth[is.na(irsrc_oth)] <- ""
	irsrc3 <- c("Borewell (electric)"="groundwater", "Canal"="canal", "Pond"="pond",
		"River lift irrigation (diesel)"="river", "River lift irrigation (electric)"="river")[irsrc_raw]
	irsrc3[irsrc_raw == "Other (specify)" & grepl("well", irsrc_oth)] <- "groundwater"
	d3 <- data.frame(
		hhid = as.character(haven::zap_labels(r3$Respondent_ID)),
		field_id = as.character(haven::zap_labels(r3$HH_PlotsID)),
		soil_texture = stex3,
		landscape_position = tolower(as.character(haven::as_factor(r3$HH_PlotType))),
		land_tenure = tolower(as.character(haven::as_factor(r3$HH_PlotTenureStatus))),
		irrigated = ifelse(is.na(r3$HH_PlotIrrigateYN), NA, as.character(haven::as_factor(r3$HH_PlotIrrigateYN)) == "Yes"),
		irrigation_source = unname(irsrc3),
		stringsAsFactors = FALSE
	)
	d2 <- merge(d2, d3, by=c("hhid", "field_id"), all.x=TRUE)

	# d4: household adoption, utilities, interview date, village names from r4
	sdate <- substr(trimws(as.character(r4$SurveyStart)), 1, 10)
	idate <- as.character(as.Date(sdate, format="%d/%m/%Y"))
	d4 <- data.frame(
		hhid = as.character(haven::zap_labels(r4$Respondent_ID)),
		location = carobiner::fix_name(as.character(haven::as_factor(r4$Village)), "title"),
		interview_date = idate,
		hh_size = as.numeric(haven::zap_labels(r4$totalhhmem)),
		electricity = ifelse(is.na(r4$HH_electricity), NA, as.character(haven::as_factor(r4$HH_electricity)) == "Yes"),
		water_source = tolower(as.character(haven::as_factor(r4$HH_water))),
		sanitation = ifelse(is.na(r4$HH_toilet), NA_character_,
			ifelse(as.character(haven::as_factor(r4$HH_toilet)) == "Yes", "toilet inside home", "no toilet inside home")),
		stringsAsFactors = FALSE
	)

	# d5: household landholdings from r5
	d5 <- data.frame(
		hhid = as.character(haven::zap_labels(r5$Respondent_ID)),
		farmland_owned = to_ha(r5$HH_TotalOwned, r5$LandUnit),
		cropland = to_ha(r5$HH_CultivatedArea, r5$LandUnit),
		farmland_rentedin = to_ha(r5$HH_CultivatedRented, r5$LandUnit),
		land_irrigated = to_ha(r5$HH_IrrigatedArea, r5$LandUnit),
		stringsAsFactors = FALSE
	)

	# d6: household head demographics from r6
	r6_head <- r6[as.character(haven::as_factor(r6$member_relation)) == "Household head", ]
	d6 <- data.frame(
		hhid = as.character(haven::zap_labels(r6_head$Respondent_ID)),
		sex = tolower(as.character(haven::as_factor(r6_head$gender_code))),
		age = as.numeric(haven::zap_labels(r6_head$member_age)),
		education = tolower(as.character(haven::as_factor(r6_head$HHMem_Education))),
		civil_status = tolower(as.character(haven::as_factor(r6_head$member_marital))),
		stringsAsFactors = FALSE
	)

	# d7: household GPS coordinates (with fallback to source village GPS) from r7
	lat_s <- trimws(as.character(r7$SF__GPS_location_latitude))
	lon_s <- trimws(as.character(r7$SF__GPS_location_longitude))
	alt_s <- trimws(as.character(r7$SF__GPS_location_altitude))
	lat_s[!nzchar(lat_s)] <- NA_character_
	lon_s[!nzchar(lon_s)] <- NA_character_
	alt_s[!nzchar(alt_s)] <- NA_character_
	lat7 <- as.numeric(lat_s)
	lon7 <- as.numeric(lon_s)
	alt7 <- as.numeric(alt_s)
	# One corrupt household GPS reading (Respondent 2308) falls in Andhra Pradesh (16.53, 81.76)
	bad_gps <- !is.na(lat7) & (lat7 < 21 | lat7 > 23 | lon7 < 85 | lon7 > 87)
	lat7[bad_gps] <- NA_real_
	lon7[bad_gps] <- NA_real_
	# Five corrupt GPS altitudes (<50 m in Mayurbhanj plateau, valid range 104-1005 m)
	alt7[!is.na(alt7) & alt7 < 50] <- NA_real_
	use_v <- is.na(lat7) | is.na(lon7)
	lat7[use_v] <- as.numeric(haven::zap_labels(r7$SF_gpslatitude_surveybe))[use_v]
	lon7[use_v] <- as.numeric(haven::zap_labels(r7$SF_gpslongitude_surveybe))[use_v]
	prec7 <- as.numeric(haven::zap_labels(r7$SF__GPS_location_precision_num))
	prec7[use_v] <- 2000
	d7 <- data.frame(
		hhid = as.character(haven::zap_labels(r7$Respondent_ID)),
		adm2 = carobiner::fix_name(as.character(r7$SF_district_surveybe), "title"),
		latitude = lat7,
		longitude = lon7,
		elevation = alt7,
		geo_uncertainty = prec7,
		geo_from_source = TRUE,
		stringsAsFactors = FALSE
	)
	d7 <- d7[!duplicated(d7$hhid), ]

	# Assemble final d: merge 2015-2017 maize records with Kharif 2017 focal plot agronomy and household tables
	d <- merge(d1, d2, by=c("hhid", "year", "variety_type", "pm_key"), all=TRUE)
	# Prefer focal plot measurements where present in 2017, falling back to household-level season totals
	has_p <- !is.na(d$field_id)
	d$planting_method[has_p & !is.na(d$planting_method_plot)] <- d$planting_method_plot[has_p & !is.na(d$planting_method_plot)]
	d$field_size[has_p & !is.na(d$field_size_plot)] <- d$field_size_plot[has_p & !is.na(d$field_size_plot)]
	d$yield[has_p] <- d$yield_plot[has_p]
	d$green_cob_yield[has_p] <- d$green_cob_yield_plot[has_p]
	d$planting_date[is.na(d$planting_date)] <- d$year[is.na(d$planting_date)]
	d$pm_key <- NULL
	d$planting_method_plot <- NULL
	d$field_size_plot <- NULL
	d$yield_plot <- NULL
	d$green_cob_yield_plot <- NULL

	d <- merge(d, d4, by="hhid", all.x=TRUE)
	d <- merge(d, d5, by="hhid", all.x=TRUE)
	d <- merge(d, d6, by="hhid", all.x=TRUE)
	d <- merge(d, d7, by="hhid", all.x=TRUE)

	d$country <- "India"
	d$adm1 <- "Odisha"
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "INR"
	d$trial_id <- paste(d$hhid, d$year, d$variety_type, d$planting_method, sep="_")
	d$year <- NULL
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
