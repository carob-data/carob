# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# none

carob_script <- function(path) {

"
From farms to carbon markets: Farmers’ awareness, motivation, determinants, and impact of participating in carbon farming in India

This dataset was collected using two questionnaires developed by CIMMYT: the \"Household Survey Questionnaire\" and the \"Lead Farmer Survey Questionnaire\". The dataset includes comprehensive household-level, farm-level, plot-level, and village-level information related to carbon farming in India.
"

	issues <- "
	Fertilizer and yield on the main/fert sheets refer to one primary plot per season; attached by hhid+season+crop.
	Nano urea, Zyme, Gromor, Sagarika, Micro Raja, Zinc, and Sulphur lack usable nutrient fractions; omitted from NPK.
	Unlabelled NPK blend rows contribute fertilizer_type only (N/P/K left 0 for those products).
	One household reports altitude 0 m; treated as missing GPS altitude.
	Sugarcane yields up to ~185 t/ha kept as reported fresh cane; chili/vegetable highs also kept.
	Two livestock-only households (Other / Oth_vegetables crops) omitted from long.
	Some computed yields and N rates exceed terminag bounds (small areas or entry errors); kept as reported.
	One household reports hh_size 63 (above terminag max 50); kept as reported.
	"

	notes <- "
	2023 carbon-farming household survey in Haryana and Madhya Pradesh, India (841 households, 983 plots).
	Plot area converted to ha: local units / Land_unit_convertion * 0.4046863 (1 acre = 0.4046863 ha).
	Acre rows have missing Land_unit_convertion; treated as 1 (already in acres).
	Production in quintals (100 kg); crop_price from Rs/quintal / 100 (INR/kg).
	NPK from urea, DAP, SSP, Potash (KCl), NPK 19:19:19, MKP 00:52:34, and NOP 13:00:45 using terminag fractions.
	Livestock heads in long (hhid, animal, heads); buffalo/cattle age classes collapsed by species.
	Publication: doi:10.1080/14693062.2024.2416497.
	Not processed: Herbicide, pesticide, lime, machinery, planting-material, climate-change, agri-tech, assets, and income sheets.
	Not processed: Carbon Farming Lead Farmer 2023 CIMMYT Survey Data.xlsx (village-level lead-farmer questionnaire).
	Not processed: Carbon-credit awareness and participation opinion columns on the main sheet.
	Not processed: Grouped Other / Oth_vegetables / oth_Pulses / Oth_oil-crops / Fallow plot crops.
	"

	uri <- "doi:10.71682/10549340"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = "doi:10.1080/14693062.2024.2416497",
		project = "TAFSSA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;field_size;crop_price;N_fertilizer;P_fertilizer;K_fertilizer",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Carbon Farming HH 2023 CIMMYT Survey Data_1.xlsx"]

	# r1: plot-level crop, area, soil, tenure, irrigation, residue burning
	r1 <- carobiner::read.excel(f1, sheet="Plot_inf_details", col_types="text")
	# r2: household GPS, demographics, primary-plot production and manure use
	r2 <- carobiner::read.excel(f1, sheet="Carbon_farming_Main_sheet", col_types="text")
	# r3: kharif chemical fertilizer products and quantities
	r3 <- carobiner::read.excel(f1, sheet="Chem_fert_kh_details", col_types="text")
	# r4: rabi chemical fertilizer products and quantities
	r4 <- carobiner::read.excel(f1, sheet="Chem_fert_rb_details", col_types="text")
	# r5: livestock ownership by species class
	r5 <- carobiner::read.excel(f1, sheet="Amenities_livestock_details", col_types="text")

	# local units / units-per-acre * 0.4046863 ha/acre (Variable_description)
	to_ha <- function(area, conv, unit) {
		a <- as.numeric(trimws(area))
		c <- as.numeric(trimws(conv))
		u <- trimws(as.character(unit))
		c[is.na(c) & u == "Acre"] <- 1
		a / c * 0.4046863
	}

	cmap <- c(
		Cotton = "cotton", Soybean = "soybean", Maize = "maize", Wheat = "wheat",
		Groundnut = "groundnut", Sorghum = "sorghum", Basmati_Rice = "rice",
		Course_Rice = "rice", Sugarcane = "sugarcane", Chillies = "chili pepper",
		Bengal_gram = "chickpea", "Mustard/Rapeseed" = "mustard", Pearl_millet = "pearl millet"
	)
	stn <- c(MP = "Madhya Pradesh", HR = "Haryana")
	tenure_map <- c(owned = "owned", leased_in = "leased", shared_in = "sharecropped", others = "other")
	sq_map <- c(high_fertile = "high", medium_fertile = "medium", low_fertile = "low")

	# d1: one row per plot x season
	one <- function(cropcol, areacol, season, irr_n_col, burn_col) {
		raw <- trimws(as.character(r1[[cropcol]]))
		crop <- unname(cmap[raw])
		ha <- to_ha(r1[[areacol]], r1$Land_unit_convertion, r1$Land_unit)
		ok <- !is.na(crop) & !is.na(ha) & ha > 0
		hh <- trimws(as.character(r1$HH_ID))
		st <- trimws(as.character(r1$State))
		adm1 <- unname(stn[st])
		adm1[is.na(adm1)] <- st[is.na(adm1)]
		variety <- rep(NA_character_, length(raw))
		variety[raw == "Basmati_Rice"] <- "Basmati"
		variety_type <- ifelse(raw == "Basmati_Rice", "basmati",
			ifelse(raw == "Course_Rice", "coarse", NA_character_))
		irr_n <- as.integer(trimws(r1[[irr_n_col]]))
		irr_src <- ifelse(trimws(as.character(r1$Plot_irr_canal)) == "Yes", "canal",
			ifelse(trimws(as.character(r1$Plot_irr_source_tw_gw)) == "Yes", "groundwater",
			ifelse(trimws(as.character(r1$Plot_irr_source_other)) == "Yes", "other", NA_character_)))
		burnv <- tolower(trimws(as.character(r1[[burn_col]])))
		burnt <- ifelse(burnv %in% c("yes-fully", "yes-partly"), TRUE,
			ifelse(burnv == "no", FALSE, NA))
		data.frame(
			country = "India",
			adm1 = carobiner::fix_name(adm1[ok], "title"),
			adm2 = carobiner::fix_name(trimws(as.character(r1$District))[ok], "title"),
			adm3 = carobiner::fix_name(trimws(as.character(r1$Block))[ok], "title"),
			location = carobiner::fix_name(trimws(as.character(r1$Village))[ok], "title"),
			hhid = hh[ok],
			field_id = trimws(as.character(r1$Index))[ok],
			trial_id = paste(hh[ok], trimws(as.character(r1$Index))[ok], season),
			crop = crop[ok],
			variety = variety[ok],
			variety_type = variety_type[ok],
			field_size = ha[ok],
			season = season,
			soil_type = tolower(trimws(as.character(r1$Soil_type)))[ok],
			soil_quality = unname(sq_map[trimws(as.character(r1$Soil_fert))])[ok],
			land_tenure = unname(tenure_map[trimws(as.character(r1$Plot_tenure))])[ok],
			irrigated = trimws(as.character(r1$Plot_irr))[ok] %in% c("always", "sometimes"),
			irrigation_number = irr_n[ok],
			irrigation_source = irr_src[ok],
			previous_crop_burnt = burnt[ok],
			farmland = to_ha(r1$Total_cultvtd_land, r1$Land_unit_convertion, r1$Land_unit)[ok],
			on_farm = TRUE,
			is_survey = TRUE,
			geo_from_source = TRUE,
			date = "2023",
			survey_year = 2023L
		)
	}

	d1 <- rbind(
		one("Plot_crop_kh", "Plot_area_kh", "kharif", "Plot_irr_nr_kh", "Plot_crp_res_burn_kh"),
		one("Plot_crop_rb", "Plot_area_rb", "rabi", "Plot_irr_nr__rb", "Plot_crp_res_burn_rb")
	)

	# d2: household GPS and demographics
	alt <- as.numeric(trimws(r2$Altitude))
	alt[!is.na(alt) & alt <= 0] <- NA_real_	# one altitude = 0 treated as missing
	edu <- as.numeric(trimws(r2$Education))
	edu[!is.na(edu) & edu == 99] <- NA_real_
	d2 <- data.frame(
		hhid = trimws(as.character(r2$HH_ID)),
		latitude = as.numeric(trimws(r2$Latitude)),
		longitude = as.numeric(trimws(r2$Longitude)),
		elevation = alt,
		geo_uncertainty = as.numeric(trimws(r2$Precision)),
		sex = tolower(trimws(as.character(r2$HHd_gender))),
		age = as.numeric(trimws(r2$Age)),
		education_years = edu,
		hh_size = as.numeric(trimws(r2$HH_size)),
		credit_access = tolower(trimws(as.character(r2$Acc_agri_credit))) == "yes",
		interview_date = as.character(as.Date(as.numeric(trimws(r2$Interview_date)), origin="1899-12-30"))
	)
	d2 <- d2[!is.na(d2$hhid) & !duplicated(d2$hhid), ]

	# d2y: primary-plot yield and price (quintals; Rs/quintal -> kg/ha and INR/kg)
	yield_block <- function(cropcol, areacol, prodcol, pricecol, omcol, seedcol, season) {
		raw <- trimws(as.character(r2[[cropcol]]))
		crop <- unname(cmap[raw])
		ha <- to_ha(r2[[areacol]], r2$Land_unit_convertion, r2$Land_unit)
		ql <- as.numeric(trimws(r2[[prodcol]]))
		price_ql <- as.numeric(trimws(r2[[pricecol]]))
		om <- tolower(trimws(as.character(r2[[omcol]])))
		ok <- !is.na(crop) & !is.na(ha) & ha > 0 & !is.na(ql)
		seed <- if (is.null(seedcol)) {
			rep(NA_character_, sum(ok))
		} else {
			s <- tolower(gsub("_", " ", trimws(as.character(r2[[seedcol]])), fixed=TRUE))
			s[s == "agro-input dealer"] <- "agro-dealer"
			s[s == "farm-saved"] <- "own"
			s[s == "friends-neighbors"] <- "neighbor"
			s[s == "gov agency"] <- "government"
			s[s == "local market"] <- "market"
			s[s == "contract growers"] <- "contract"
			s[ok]
		}
		# sugarcane = fresh cane stems; cotton = seedcotton; chili = fruit; others = grain
		yp <- ifelse(crop[ok] == "sugarcane", "stems",
			ifelse(crop[ok] == "cotton", "seed",
			ifelse(crop[ok] == "chili pepper", "fruit", "grain")))
		yisf <- ifelse(crop[ok] == "sugarcane", TRUE, NA)
		data.frame(
			hhid = trimws(as.character(r2$HH_ID))[ok],
			season = season,
			crop = crop[ok],
			yield = ql[ok] * 100 / ha[ok],
			yield_part = yp,
			yield_isfresh = yisf,
			crop_price = price_ql[ok] / 100,
			currency = "INR",
			OM_used = ifelse(om[ok] == "used", TRUE, ifelse(om[ok] == "not_used", FALSE, NA)),
			seed_source = seed
		)
	}

	d2y <- rbind(
		yield_block("Plot_kh_crp_2022", "Plot_area_kh", "Crp_prdtn_ql_2022_kh", "Price_kh_rs_ql", "Ani_mnr_kh", "Plot_seed_source_kh", "kharif"),
		yield_block("Plot_crp_rb", "Plot_area_rb", "Crp_prdtn_ql_rb", "Price_rb_rs_ql", "Ani_mnr_rb", NULL, "rabi")
	)

	# Fertilizer NPK: product kg/ha * terminag elemental fractions (P and K already elemental)
	# 1 Indian quintal = 100 kg
	agg_fert <- function(r, nm, unit, qty, area, cropcol, season) {
		name <- trimws(as.character(r[[nm]]))
		u <- tolower(trimws(as.character(r[[unit]])))
		q <- as.numeric(trimws(r[[qty]]))
		q[u == "quintal"] <- q[u == "quintal"] * 100
		ha <- to_ha(r[[area]], r$Land_unit_convertion, r$Land_unit)
		rate <- q / ha
		N <- P <- K <- rep(0, length(rate))
		ftype <- rep(NA_character_, length(rate))
		i <- name == "Urea"; N[i] <- rate[i] * 0.46; ftype[i] <- "urea"
		i <- name == "DAP"; N[i] <- rate[i] * 0.18; P[i] <- rate[i] * 0.201; ftype[i] <- "DAP"
		i <- name == "SSP"; P[i] <- rate[i] * 0.0874; ftype[i] <- "SSP"
		i <- name == "Potash"; K[i] <- rate[i] * 0.498; ftype[i] <- "KCl"
		i <- name == "NPK (19:19:19)"
		N[i] <- rate[i] * 0.19; P[i] <- rate[i] * (0.19 / 2.29); K[i] <- rate[i] * (0.19 / 1.2051); ftype[i] <- "NPK"
		i <- name == "MKP (00:52:34)"
		P[i] <- rate[i] * (0.52 / 2.29); K[i] <- rate[i] * (0.34 / 1.2051); ftype[i] <- "NPK"
		i <- name == "NOP (13:00:45)"
		N[i] <- rate[i] * 0.13; K[i] <- rate[i] * (0.45 / 1.2051); ftype[i] <- "NPK"
		i <- name == "NPK"; ftype[i] <- "NPK"
		crop <- unname(cmap[trimws(as.character(r[[cropcol]]))])
		ok <- !is.na(ha) & ha > 0 & !is.na(rate) & is.finite(rate) & !is.na(ftype)
		df <- data.frame(
			hhid = trimws(as.character(r$HH_ID))[ok],
			season = season,
			crop = crop[ok],
			N = N[ok], P = P[ok], K = K[ok],
			fertilizer_type = ftype[ok]
		)
		if (nrow(df) == 0) return(df)
		spl <- split(df, paste(df$hhid, df$season, df$crop, sep="|"))
		do.call(rbind, lapply(spl, function(x) {
			data.frame(
				hhid = x$hhid[1],
				season = x$season[1],
				crop = x$crop[1],
				N_fertilizer = sum(x$N, na.rm=TRUE),
				P_fertilizer = sum(x$P, na.rm=TRUE),
				K_fertilizer = sum(x$K, na.rm=TRUE),
				fertilizer_type = paste(unique(x$fertilizer_type), collapse="; "),
				fertilizer_used = TRUE
			)
		}))
	}

	d3 <- agg_fert(r3, "Chem_fert_nm_kh", "Chem_fert_inp_unit_kh", "Qty_inp_season_chem_fert_kh", "Plot_area_kh", "Plot_kh_crp", "kharif")
	d4 <- agg_fert(r4, "Inp_chem_fert_nm_rb", "Inp_chem_fert_rb_unit", "Qty_inp_season_chem_fert_rb", "Plot_area_rb", "Plot_rb_crp", "rabi")
	dfert <- rbind(d3, d4)

	# long: livestock heads by species
	animap <- c(
		Buffalo_above_2_yr = "buffalo", Buffalo_below_2_yr = "buffalo",
		Desi_dairy_cattle_above_2_yr = "cattle", Desi_dairy_cattle_below_2_yr = "cattle",
		Exotic_dairy_cattle_over_2_yr = "cattle", Exotic_dairy_cattle_below_2_yr = "cattle",
		Goats_sheeps = "goat", Chicken_Ducks = "poultry", Pigs = "pig"
	)
	an <- trimws(as.character(r5$Livestock_nm))
	heads <- as.numeric(trimws(r5$Nr_livestock_owned))
	ok <- !is.na(an) & an %in% names(animap) & !is.na(heads) & heads > 0
	dlong <- data.frame(
		hhid = trimws(as.character(r5$HH_ID))[ok],
		animal = unname(animap[an[ok]]),
		heads = heads[ok]
	)
	dlong <- aggregate(heads ~ hhid + animal, data=dlong, FUN=sum)

	# Assemble final d
	d <- merge(d1, d2, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, d2y, by=c("hhid", "season", "crop"), all.x=TRUE, sort=FALSE)
	d <- merge(d, dfert, by=c("hhid", "season", "crop"), all.x=TRUE, sort=FALSE)
	d$geo_source <- ifelse(is.na(d$longitude), NA_character_, "survey GPS")
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
