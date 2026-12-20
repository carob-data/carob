# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Gender Intentional Wheat Seed Delivery Pathways

Household survey of wheat plots in Ethiopia, meher season 2020/21, with grain quantity recorded in kilograms per plot and plot area in local units convertible to hectares.
"

	issues <- "
	Two household GPS records are invalid (lon 27.87 should be ~37.87; lat/lon as UTM-like integers) and were set to NA.
	Plot_GrainYield_Qnt mixes harvested and expected yield with no flag; stored as yield.
	Some seed_rate and fertilizer rates are high when plot area in LU is small; kept as reported.
	Previous-crop codes 0 (fallow), 97, and 99 left as NA.
	"

	notes <- "
	Gender-intentional wheat seed delivery pathways household survey in Ethiopia, meher 2020/21.
	Plot area converted from local units (LU) to ha with household LU_Convrsn_Rate (1 ha = X LU).
	Grain and seed quantities are kg per plot; chemical fertilizer Input3 quantities are kg per plot.
	DAP = 18 percent N and 20.1 percent P; NPS = 19 percent N and 16.6 percent P; urea = 46 percent N.
	Household GPS used when valid; adm2 names title-cased and matched to Oromia/Amhara/SNNPR.
	Previous-season crop from Code 14; seed source from Code 21; soil texture and tenure from Codes 16 and 18.
	Not processed: Gender decision-making modules (F*/M* sheets), social networks, constraints Likert items, and prices.
	Not processed: Organic/herbicide/pesticide input blocks with mixed or unclear units beyond chemical fertilizer.
	Not processed: CHIRPS rainfall distance workbook (not a station series) and questionnaire PDF.
	"

	uri <- "hdl:11529/10549168"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "AGG",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "AGG_HH_Wheat_Survey_2021_Ethiopia.xlsx"]

	# Household demographics and GPS
	r0 <- carobiner::read.excel(f, sheet="1", col_types="text")
	# Land unit conversion (1 ha = LU_Convrsn_Rate local units)
	r13 <- carobiner::read.excel(f, sheet="1.3", col_types="text")
	# Plot characteristics (tenure, soil, irrigation)
	r21 <- carobiner::read.excel(f, sheet="2.1b", col_types="text")
	# Wheat plot management and harvest
	r <- carobiner::read.excel(f, sheet="2.2.a", col_types="text")

	prev_map <- c(
		"1"="rice", "2"="wheat", "3"="maize", "4"="sorghum",
		"5"="pulse", "6"="millet", "7"="mustard", "8"="soybean", "9"="groundnut",
		"12"="vegetable", "14"="forage crop", "15"="potato", "19"="teff"
	)
	seed_map <- c(
		"1"="own saved seed", "2"="friends/neighbors/relatives", "3"="local market",
		"4"="agro-input dealer/cooperative", "5"="community-based seed group",
		"6"="government agency", "7"="ngo", "8"="contract grower", "9"="other"
	)
	tenure_map <- c("1"="owned", "2"="shared in", "3"="leased in", "4"="other")
	soil_map <- c("1"="clay", "2"="loam", "3"="sand")
	irri_src <- c("1"="river", "2"="pond", "3"="groundwater", "4"="canal", "5"="dam", "6"="unknown")
	sex_map <- c("0"="female", "1"="male", "2"="other")
	edu_map <- c(
		"None/Illiterate"="0", "Adult education or 1 year of education"="1", "DEGREE"="16"
	)

	# Nutrient contents for named fertilizers (elemental P; NPS grades from terminag)
	N_of <- c(DAP=0.18, NPS=0.23, UREA=0.46, URIA=0.46, URA=0.46, URAY=0.46, URYA=0.46, URIYA=0.46, DUP=0.18, ADP=0.18)
	P_of <- c(DAP=0.201, NPS=0.21, DUP=0.201, ADP=0.201, "NPS ZINK"=0.21)

	conv <- as.numeric(r13$LU_Convrsn_Rate)
	names(conv) <- as.character(r13$HH_Id)
	ha <- as.numeric(r$Plot_Area) / conv[as.character(r$HH_Id)]

	# Fertilizer N and P from up to three named products (kg/plot -> kg/ha)
	fert_np <- function(name, qnt) {
		nm <- toupper(trimws(as.character(name)))
		nm[nm %in% c("", "NA")] <- NA_character_
		kg <- as.numeric(qnt)
		N <- ifelse(nm %in% names(N_of), kg * unname(N_of[nm]), 0)
		P <- ifelse(nm %in% names(P_of), kg * unname(P_of[nm]), 0)
		N[is.na(N)] <- 0
		P[is.na(P)] <- 0
		list(N=N, P=P, name=nm, kg=kg)
	}
	f1 <- fert_np(r$Input3_Name_1, r$Input3_Qnt_1)
	f2 <- fert_np(r$Input3_Name_2, r$Input3_Qnt_2)
	f3 <- fert_np(r$Input3_Name_3, r$Input3_Qnt_3)
	N_ha <- (f1$N + f2$N + f3$N) / ha
	P_ha <- (f1$P + f2$P + f3$P) / ha
	# Build fertilizer_type from unique recognized names
	ftype <- character(nrow(r))
	for (i in seq_len(nrow(r))) {
		nms <- unique(c(f1$name[i], f2$name[i], f3$name[i]))
		nms <- nms[!is.na(nms)]
		nms[nms %in% c("URIA", "URA", "URAY", "URYA", "URIYA")] <- "UREA"
		nms[nms %in% c("DUP", "ADP")] <- "DAP"
		nms[nms == "NPS ZINK"] <- "NPS"
		nms <- unique(nms[nms %in% c("DAP", "NPS", "UREA")])
		nms[nms == "UREA"] <- "urea"
		ftype[i] <- if (length(nms) == 0) NA_character_ else paste(nms, collapse="; ")
	}

	edu <- trimws(as.character(r0$HHH_Edcn))
	edu[edu %in% names(edu_map)] <- unname(edu_map[edu[edu %in% names(edu_map)]])
	edu_num <- as.numeric(edu)

	dh <- data.frame(
		hhid = as.character(r0$HH_Id),
		country = "Ethiopia",
		adm1 = carobiner::fix_name(tolower(r0$Region), "title"),
		adm2 = carobiner::fix_name(tolower(gsub("\\s+", " ", r0$Zone)), "title"),
		adm3 = carobiner::fix_name(tolower(r0$District), "title"),
		location = carobiner::fix_name(tolower(r0$Village), "title"),
		latitude = as.numeric(r0$GPS_Lat),
		longitude = as.numeric(r0$GPS_Long),
		hh_size = as.numeric(r0$Num_HH_Memb),
		sex = unname(sex_map[as.character(r0$HHH_Sex)]),
		age = as.numeric(r0$HHH_Age),
		education_years = edu_num,
		farmland = as.numeric(r13$Total_Cult_Area[match(r0$HH_Id, r13$HH_Id)]) /
			as.numeric(r13$LU_Convrsn_Rate[match(r0$HH_Id, r13$HH_Id)]),
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)
	dh$adm1[dh$adm1 == "Oromiia"] <- "Oromia"
	dh$adm1[dh$adm1 == "Snnp"] <- "SNNPR"
	# Invalid GPS (out of Ethiopia bounding box)
	bad <- is.na(dh$latitude) | is.na(dh$longitude) |
		dh$latitude < 3 | dh$latitude > 15 | dh$longitude < 32 | dh$longitude > 48
	dh$latitude[bad] <- NA_real_
	dh$longitude[bad] <- NA_real_
	dh$geo_from_source[bad] <- FALSE

	# Plot-level attributes from 2.1b
	key21 <- paste(r21$HH_Id, r21$Plot_Id, sep="_")
	key <- paste(r$HH_Id, r$Plot_Id, sep="_")
	i21 <- match(key, key21)

	variety <- trimws(as.character(r$Plot_Wheat_Var))
	variety[!nzchar(variety)] <- NA_character_
	variety <- carobiner::fix_name(variety, "title")
	hm <- as.integer(r$Harvest_Month)
	harvest_date <- ifelse(!is.na(hm) & hm >= 1 & hm <= 12, sprintf("2021-%02d", hm), NA_character_)

	dp <- data.frame(
		hhid = as.character(r$HH_Id),
		trial_id = paste(r$HH_Id, r$Plot_Id, sep="_"),
		plot_id = as.character(r$Plot_Id),
		crop = "wheat",
		variety = variety,
		previous_crop = unname(prev_map[as.character(r$Plot_MainCrop_PrevSeason)]),
		seed_source = unname(seed_map[as.character(r$Main_Seed_Src)]),
		seed_rate = as.numeric(r$Plot_Seed_Use) / ha,
		field_size = ha,
		yield_part = "grain",
		yield = as.numeric(r$Plot_GrainYield_Qnt) / ha,
		fertilizer_type = ftype,
		N_fertilizer = N_ha,
		P_fertilizer = P_ha,
		land_tenure = unname(tenure_map[as.character(r21$Plot_Tenure_Stat[i21])]),
		soil_type = unname(soil_map[as.character(r21$Plot_Soil_Type[i21])]),
		irrigated = as.character(r21$Plot_Irrgn_Yn[i21]) == "1",
		irrigation_source = unname(irri_src[as.character(r21$Plot_Irrgn_Src[i21])]),
		harvest_date = harvest_date
	)
	irr_raw <- as.character(r21$Plot_Irrgn_Yn[i21])
	dp$irrigated[is.na(irr_raw) | !irr_raw %in% c("0", "1")] <- NA

	d <- merge(dh, dp, by="hhid")
	d <- d[!is.na(d$field_size) & d$field_size > 0, ]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
