# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# disease: "maize lethal necrosis" not in terminag values_disease.

carob_script <- function(path) {

"
TAMASA Agronomy Panel Survey (APS) 2016: Household and maize crop-cut data from Nigeria

This dataset contains household survey and maize crop-cut data collected in Kaduna, Kano, and Katsina States, Nigeria, during 2016, as part of the Taking Maize Agronomy to Scale in Africa (TAMASA) project.
The data were collected through the Agronomy Panel Survey (APS) and include information on farming households, agricultural practices, community characteristics, and maize yield measurements.
The dataset can be used to study maize production, farming practices, and agricultural productivity in northern Nigeria.
"

	issues <- "
	GPS coordinates are blurred in both files and LGA/ward/village are codes, so georeferencing is only state-level (adm1).
	Two crop-cut rows (KT03010105, KD01010206) have likely q2 stand-count typos (2275, 3100) giving extreme plant_density; kept as reported.
	Eighteen crop-cut hhids are duplicated in the household file and could not be linked to household management records.
	One crop-cut plant_spacing value (230 cm) exceeds terminag max (100 cm); kept as reported.
	"

	notes <- "
	TAMASA Nigeria Agronomy Panel Survey 2016 (Kaduna, Kano, Katsina): crop-cut and household focal-plot workbooks.
	Dry grain yield (dry_yield(kg/ha)) is stored with yield_moisture = 0 (25 m2 quadrats); plant_density and cob_density = count * 400.
	GPS coordinates are blurred (empty) and LGA/ward/village are anonymized codes; GADM 4.1 adm1 centroids are assigned.
	In NG_APS_HH_main_2016, 40 hhids are shared across 83 distinct households; those rows are disambiguated with make.unique() and not joined to crop cuts.
	All 390 non-crop-cut household focal-plot records are retained for management, intercrop, and Striga data (yield = NA).
	Not processed: Focal-plot input amount (amnd4) and seed amount (mseed3): partial single-input records with mixed Naira-cost/quantity entry errors.
	Not processed: Crop-cut raw cob weights, 12%-moisture yield (dry yield used), raw grain moisture (avgmc), and unnamed quadrat intercrop weights.
	Not processed: Household choice-experiment, asset, livestock, food-security, social-capital, and 2014-2015 plot-history modules.
	"

	uri <- "hdl:11529/10548306"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT; KUL",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;plant_density;cob_density",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "NG_APS_CC_Yield_2016 (blurred).xlsx"]
	f2 <- ff[basename(ff) == "NG_APS_HH_main_2016 (blurred).xlsx"]

	# r1: maize crop-cut yields, quadrat stand/cob counts, spacing, GPS field area (414 plots)
	r1 <- carobiner::read.excel(f1, sheet="Data", fix_names=TRUE)
	# r2: household main survey including Section 19 focal-plot management (779 households)
	r2 <- carobiner::read.excel(f2, sheet="data", fix_names=TRUE)

	state_map <- c(KD="Kaduna", KN="Kano", KT="Katsina")

	# d1: crop-cut measurements from r1
	rs1 <- as.numeric(r1$rowdist.cm)
	rs1[!is.na(rs1) & rs1 == 0] <- NA_real_
	ps1 <- as.numeric(r1$plantdis.cm)
	ps1[!is.na(ps1) & ps1 == 0] <- NA_real_
	ed1 <- substr(as.character(r1$enum_date), 1, 10)
	d1 <- data.frame(
		hhid = trimws(as.character(r1$hhid)),
		adm1_cc = unname(state_map[trimws(as.character(r1$state))]),
		interview_date_cc = ed1,
		plot_id = as.character(r1$hhindex),
		crop_cc = "maize",
		field_size = as.numeric(r1$area_gps),
		plot_area = 25,
		row_spacing = rs1,
		plant_spacing = ps1,
		# 25 m2 quadrats -> multiply mean count by 400 for per-ha density
		plant_density = as.numeric(r1$Ave_stand.16) * 400,
		cob_density = as.numeric(r1$Ave.cob_no.20) * 400,
		yield = as.numeric(r1$dry_yield.kg.ha),
		yield_moisture = 0,
		crop_cut = TRUE,
		stringsAsFactors = FALSE
	)
	d1 <- d1[!is.na(d1$hhid) & nzchar(d1$hhid), ]

	# d2: household and Section 19 focal-plot management from r2
	crop_map <- c(
		maize = "maize", sorghum = "sorghum", soyabeans = "soybean", chilies = "chili pepper",
		beans = "common bean", cowpeas = "cowpea", bulrush_millet = "pearl millet",
		pearl_millet = "pearl millet", groundnut = "groundnut", paddy = "rice",
		cocoyams = "taro", onions = "onion", sugarcane = "sugarcane", okra = "okra",
		sweet_potatoes = "sweetpotato", tomatoes = "tomato", cassava = "cassava", yams = "yam"
	)
	mon_map <- c(mar="03", apr="04", may="05", jun="06", jul="07", sep="09", nov="11")
	pdate2 <- ifelse(!is.na(r2$mc_pmo) & r2$mc_pmo %in% names(mon_map),
		paste0("2016-", mon_map[as.character(r2$mc_pmo)]), "2016")

	# Combine up to 4 intercrop columns into ";"-separated terminag crop names
	ic_cols <- list(
		unname(crop_map[as.character(r2$i1_crop)]),
		unname(crop_map[as.character(r2$i2_crop)]),
		unname(crop_map[as.character(r2$i3_crop)]),
		unname(crop_map[as.character(r2$i4_crop)])
	)
	mc2 <- unname(crop_map[as.character(r2$mc_crop)])
	ic2 <- vapply(seq_len(nrow(r2)), function(i) {
		vals <- unique(na.omit(c(ic_cols[[1]][i], ic_cols[[2]][i], ic_cols[[3]][i], ic_cols[[4]][i])))
		vals <- vals[vals != mc2[i]]
		if (length(vals) == 0) NA_character_ else paste(vals, collapse=";")
	}, character(1))

	# Land preparation methods (space-separated multi-select in till_1)
	lp_map <- c(handhoe="hoeing", basins="basins", zerotill="none", ploughing="ploughing",
		ripping="ripping", ridging="ridge tillage", mounding="hilling")
	lp2 <- vapply(as.character(r2$till_1), function(s) {
		if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
		toks <- unique(na.omit(unname(lp_map[strsplit(trimws(s), "\\s+")[[1]]])))
		if (length(toks) == 0) NA_character_ else paste(toks, collapse="; ")
	}, character(1))

	# Primary input type on focal plot (mineral fertilizer vs organic amendment)
	inp_raw <- as.character(r2$inptype)
	ft_map <- c(npk="NPK", npk_15_15_15="NPK", npk_20_10_10="NPK", urea="urea", ssp="SSP")
	om_map <- c(cowmanure="cattle dung", chickenmanure="poultry manure", othermanure="farmyard manure",
		composta="compost", compostp="compost")
	ft2 <- unname(ft_map[inp_raw])
	om2 <- unname(om_map[inp_raw])

	# Seed type and source
	vt2 <- ifelse(grepl("^improved", r2$mseed2), "improved",
		ifelse(grepl("^local", r2$mseed2), "local", NA_character_))
	ss_map <- c(ownproduction="own production", otherfarmer="other farmer", smalltrader="trader",
		extensionagent="extension", stockist_agent="agro-dealer", cooperative="cooperative",
		otherfarmergroup="farmer group", largecompany="seed company", NGOCBO="NGO", other="other")
	pos_map <- c(high="upland", med="midland", low="lowland")
	slp_map <- c(flat="flat", moderateslope="moderate slope", moderateterraced="terraced", steepslope="steep slope")
	fert_map <- c(infertile="infertile", moderate="moderate", fertile="fertile", veryfertile="very fertile")
	dis2 <- ifelse(r2$disease_choice == "mln", "maize lethal necrosis", NA_character_)
	hhsz2 <- as.numeric(r2$hhsize)
	hhsz2[!is.na(hhsz2) & hhsz2 == 0] <- NA_real_

	d2 <- data.frame(
		hhid = trimws(as.character(r2$hhid)),
		adm1_hh = unname(state_map[trimws(as.character(r2$state))]),
		interview_date_hh = substr(as.character(r2$enumdate), 1, 10),
		field_id = as.character(r2$focalid),
		crop_hh = mc2,
		planting_date = pdate2,
		intercropped = ifelse(r2$i1_bin == "yes", TRUE, ifelse(r2$i1_bin == "no", FALSE, NA)),
		intercrops = ic2,
		variety_type = vt2,
		seed_source = unname(ss_map[as.character(r2$mseed6)]),
		fertilizer_used = ifelse(r2$fertilizer_bin == "yes", TRUE, ifelse(r2$fertilizer_bin == "no", FALSE, NA)),
		fertilizer_type = ft2,
		OM_used = ifelse(!is.na(om2), TRUE, NA),
		OM_type = om2,
		land_prep_method = lp2,
		weeding_times = as.integer(r2$weedings),
		weeding_done = ifelse(!is.na(r2$weedings), as.integer(r2$weedings) > 0L, NA),
		irrigated = ifelse(r2$irrig_bin == "yes", TRUE, ifelse(r2$irrig_bin == "no", FALSE, NA)),
		landscape_position = unname(pos_map[as.character(r2$position)]),
		land_form = unname(slp_map[as.character(r2$slpe)]),
		soil_quality = unname(fert_map[as.character(r2$fertility)]),
		striga_infected = ifelse(r2$striga_bin == "yes", TRUE, ifelse(r2$striga_bin == "no", FALSE, NA)),
		disease = dis2,
		hh_size = hhsz2,
		electricity = ifelse(r2$mpi3 == "yes", TRUE, ifelse(r2$mpi3 == "no", FALSE, NA)),
		market_distance = as.numeric(r2$distown),
		stringsAsFactors = FALSE
	)

	# Disambiguate 40 hhids reused across 83 distinct households in r2; only uniquely keyed r2 rows merge with r1
	dup_ids <- unique(d2$hhid[duplicated(d2$hhid)])
	d2_uniq <- d2[!d2$hhid %in% dup_ids, ]
	d2_dups <- d2[d2$hhid %in% dup_ids, ]
	d2_dups$hhid <- make.unique(d2_dups$hhid, sep="_")

	d <- merge(d1, d2_uniq, by="hhid", all=TRUE)
	d <- carobiner::bindr(d, d2_dups)

	d$adm1 <- ifelse(!is.na(d$adm1_cc), d$adm1_cc, d$adm1_hh)
	d$interview_date <- ifelse(!is.na(d$interview_date_cc), d$interview_date_cc, d$interview_date_hh)
	d$crop <- ifelse(!is.na(d$crop_cc), d$crop_cc, d$crop_hh)
	d$planting_date[is.na(d$planting_date)] <- "2016"
	d$adm1_cc <- NULL
	d$adm1_hh <- NULL
	d$interview_date_cc <- NULL
	d$interview_date_hh <- NULL
	d$crop_cc <- NULL
	d$crop_hh <- NULL

	yp_map <- c(maize="grain", sorghum="grain", soybean="seed", "chili pepper"="fruit")
	d$yield_part <- unname(yp_map[d$crop])
	d$country <- "Nigeria"
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# GADM 4.1 adm1 point-radius centroids (GPS coordinates blurred in source; LGA/ward/village are codes)
	geo <- data.frame(
		adm1 = c("Kaduna", "Kano", "Katsina"),
		longitude = c(7.7062, 8.5133, 7.6308),
		latitude = c(10.3555, 11.7361, 12.3726),
		geo_uncertainty = c(179843, 133819, 154933),
		geo_source = "GADM 4.1, adm1",
		geo_from_source = FALSE,
		stringsAsFactors = FALSE
	)
	d <- merge(d, geo, by="adm1", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
