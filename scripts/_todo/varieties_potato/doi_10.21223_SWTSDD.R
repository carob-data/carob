# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_vigor: plant vigor score (CIP CO_330:0000276, 1 = very weak to 9 = very vigorous).
# plant_uniformity: plant uniformity score (CIP CO_330:0000272, 1 = very heterogeneous to 9 = very uniform).
# senescence_score: plant senescence score (CIP CO_330:0000280, 1 = very late to 9 = very early).
# flowering_score: flowering intensity score in San Ramon (3, 5, 7 scale).
# stolon_length_score: stolon length score (CIP CO_330:0000344, 1 = very short to 9 = very long).
# stolon_number_score: stolon number score (CIP CO_330:0000340, 1 = very few to 9 = very high).
# tuber_appearance: tuber appearance score (CIP CO_330:0000348, 1 = very poor to 9 = very good).
# tuber_uniformity: tuber uniformity score (CIP CO_330:0000352, 1 = very heterogeneous to 9 = very uniform).
# tuber_size_score: tuber size score (CIP CO_330:0000356, 1 = very small to 9 = very large).
# defoliation_score: defoliation score in Santa Rita de Siguas (3, 5, 7 scale from Original / txt export).
# plant_wilting: repeated plant wilting score in long table (CIP CO_330:0000773, 1 = no wilting to 9 = very severe).

carob_script <- function(path) {

"
Dataset for: Evaluation of yield in advance potatoes clones of the Intermediate LTLB population under normal irrigation in Majes, Oxapampa and San Ramon - Peru

Evaluation of potato yield in advance potato clones of the Intermediate LTLB population under normal irrigation in different locations in Peru. Field trials were conducted in Majes, Oxapampa, and San Ramon. In Majes, a total of 36 potato genotypes, including 35 Intermediate LTLB population clones and 1 check, were planted using an Unreplicated Design with No Randomization (UNDR). In Oxapampa, 128 potato genotypes, comprising 121 Intermediate LTLB population clones and 7 checks, were planted using a Randomized Complete Block (RCB) design. In San Ramon, 146 potato genotypes, consisting of 143 Intermediate LTLB population clones and 3 checks, were planted using an Alpha(0,1) Design (A01D) with replication
"

	issues <- "
	In Oxapampa, Crop_management shifts LB1-LB6 dates by one week (repeating 14/12/2016) and stores LB4 as Excel serial 42711, causing the workbook AUDPC to apply interval weights of (+7, +7, -141, +155, 0) days and produce rAUDPC up to 2.25; AUDPC (fraction-days) and rAUDPC are recomputed from LB1-LB6 using the actual weekly dates (2016-11-09 to 2016-12-14) recorded in Fieldbook-Select Cones Int-Popu.
	Oxapampa planting date is 2016-09-23 in Minimal and Crop_management, but the Fieldbook-Select Cones Int-Popu header notes \"Fs.3/10/2016\"; 2016-09-23 is used.
	Oxapampa has no yield or emergence data (late blight evaluation only), and Installation reports 6 plants/plot in 2.7 m2 whereas Fieldbook records NTP = 3 or 5.
	In Santa Rita de Siguas, 5 plots have NPE or NPH greater than recorded NTP (e.g. NTP = 5, NPE = 8), and 15 planted plots had NTP < 10 while workbook yields use 2.7 m2 for all plots.
	In San Ramon, Material List swaps the names and codes of check varieties CIP380389.1 (Canchan-INIA) and CIP374080.5 (Perricholi) relative to Fieldbook BREEDER CODE and Oxapampa Material_List; corrected to match Fieldbook and Oxapampa.
	No fertilizer data for Santa Rita de Siguas or Oxapampa, and no soil or weather data for Oxapampa or San Ramon.
	In Santa Rita de Siguas Weather_data, Excel swapped day and month on numeric serial dates for days 1-12 of Jan-Apr 2017; corrected to restore the continuous hourly series (2016-12-21 06:00 to 2017-04-04 16:00, GMT-05:00).
	"

	notes <- "
	Missing: yield, yield_moisture: not measured in Oxapampa (late blight trial); yield_moisture not measured in San Ramon.
	Missing: N_fertilizer, P_fertilizer, K_fertilizer: not reported for Santa Rita de Siguas or Oxapampa.
	The three Excel workbooks (PTDrought122016_STRITA_LTLB.xlsx, PTLate blight092016_OXAPMP_LTLB.xlsx, PTYL201608_CIPSRM_LTLB.xls) are used as primary sources because the 01-06 .txt files are exports of their Fieldbook and Material_List sheets without soil, weather, crop management, or fertilization sheets.
	In Santa Rita de Siguas, 5 unplanted plots (NTP = 0, all observations NA, noted as no seed tubers) are dropped.
	In Santa Rita de Siguas Soil_analysis, cations labeled \"Soluble\" (meq/100g) sum exactly to ECEC (11.2 cmol/kg) and are mapped to exchangeable cations (soil_Ca_exch, soil_Mg_exch, soil_Na_exch, soil_K_exch).
	In Oxapampa, 4 plots already at 100% late blight on LB5 have NA for LB6 and thus NA for AUDPC and rAUDPC; CIP SAUDPC (0-9 scale relative to Yungay = 6) is omitted because it differs from terminag sAUDPC (0-1).
	In San Ramon, block_id is taken from Original1 (blocks 1-34, matching all 340 Fieldbook plots and accessions); Fertilizacion uses 180 kg N, 180 kg P2O5, and 160 kg K2O/ha split between planting and hilling.
	Santa Rita de Siguas Color Chips are taken from Fieldbook (rounded integers matching 01_Fieldbook.txt; Original has 0.5 increments).
	Not processed: 01-06 .txt exports and 07_Data_dictionary.txt: duplicate Excel Fieldbook and Material_List sheets (except DEFO from 01_Fieldbook / Original, which is included) and codebook.
	Not processed: Santa Rita de Siguas Fieldbook: AP (1-9 score, undefined in Var_List and Data_dictionary), OBS (free-text plot notes), intermediate/derived yield and subsample columns (NPH, NNoMTP, NoMTWP, TNTPL, MTWPL, TTWPL, MTYNA, MTYA, TTYNA, TTYA, ATW, ATMW, FWTS1, DWTS1, TAFW, TADW, DMC).
	Not processed: San Ramon Tasting and Resultados sheets: genotype-level cooking sensory panel (57 genotypes x 5-7 panelists on 5-40/0-20/2.5-10 scales, including Yungay not grown in San Ramon and not linked to field plots).
	Not processed: San Ramon Fieldbook and Original_Cosecha: observ GW (asterisk selection marks), NPH, PPH, TNTPL, TTWPL, TTYNA, TTYA, ATW, rotten tuber count (podridas, mostly NA); Summary, croquis, ORD-WG, Etiquetas de Corbata sheets.
	"

	uri <- "doi:10.21223/SWTSDD"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato",
		design = "UNDR;RCBD;alpha(0,1)",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;yield_dry;yield_moisture;fwy_residue;dmy_residue;harvest_index;tuber_density;tuber_density_marketable;plant_density;chipping_color;AUDPC;rAUDPC;disease_severity;plant_wilting;plant_vigor;plant_uniformity;senescence_score;flowering_score;stolon_length_score;stolon_number_score;tuber_appearance;tuber_uniformity;tuber_size_score;defoliation_score",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 3.1 Pro",
		carob_completion = 90,
		carob_effort = 0
	)

	na_vals <- c("", "NA", ".", "-")
	clean_chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x %in% c("NA", "-")] <- NA_character_
		x
	}
	make_ped <- function(fem, mal) {
		ifelse(!is.na(fem) & !is.na(mal), paste(fem, mal, sep=" x "), NA_character_)
	}

	# --- Trial 1: Santa Rita de Siguas (Majes), Arequipa ---
	f1 <- ff[basename(ff) == "PTDrought122016_STRITA_LTLB.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Fieldbook", na=na_vals, col_types="text")
	r1_orig <- carobiner::read.excel(f1, sheet="Original", skip=1, na=na_vals, col_types="text")
	r1_orig <- r1_orig[!is.na(r1_orig$PLOT), ]
	r1_ml <- carobiner::read.excel(f1, sheet="Material_List", na=na_vals, col_types="text")
	r1_soil <- carobiner::read.excel(f1, sheet="Soil_analysis", na=na_vals, col_types="text")

	# drop 5 unplanted plots (NTP = 0, no seed tubers, all traits NA)
	keep1 <- as.numeric(r1$NTP) > 0
	r1 <- r1[keep1, ]
	r1_orig <- r1_orig[match(r1$PLOT, r1_orig$PLOT), ]

	m1 <- match(clean_chr(r1$INSTN), clean_chr(r1_ml$Accession_Number))
	if (any(is.na(m1))) stop("unmatched STRITA accessions")
	vcode1 <- clean_chr(r1$INSTN)
	vname1 <- clean_chr(r1_ml$Accession_Name[m1])
	vbreeder1 <- clean_chr(r1_ml$Accession_Code[m1])
	vname1[is.na(vname1)] <- vbreeder1[is.na(vname1)]
	vname1[is.na(vname1)] <- vcode1[is.na(vname1)]
	fem1 <- ifelse(!is.na(clean_chr(r1_ml[["Parent Female"]][m1])), clean_chr(r1_ml[["Parent Female"]][m1]), clean_chr(r1_ml[["Parent Female (Accenumb)"]][m1]))
	mal1 <- ifelse(!is.na(clean_chr(r1_ml[["Parent Male"]][m1])), clean_chr(r1_ml[["Parent Male"]][m1]), clean_chr(r1_ml[["Parent Male (Accenumb)"]][m1]))
	pop1 <- gsub("\\s+", " ", clean_chr(r1_ml$Population[m1]))
	pop1 <- sub(" population$", "", pop1)
	is_ctrl1 <- tolower(clean_chr(r1_ml$Is_control[m1])) == "check"

	sget1 <- function(nm) {
		hit <- r1_soil$Data1[trimws(as.character(r1_soil$Abbreviture)) == nm]
		if (length(hit) == 0) return(NA_real_)
		as.numeric(hit[1])
	}

	plot_area1 <- 2.7
	plot_adj1 <- 10000 / plot_area1
	d1 <- data.frame(
		trial_id = "PTDrought122016_STRITA",
		plot_id = clean_chr(r1$PLOT),
		rep = as.integer(r1$REP),
		variety = vname1,
		variety_code = vcode1,
		variety_type = ifelse(!is.na(is_ctrl1) & is_ctrl1, "check", "breeding clone"),
		variety_population = pop1,
		selection_cycle = clean_chr(r1_ml$Cycle[m1]),
		female_parent = fem1,
		male_parent = mal1,
		variety_pedigree = make_ped(fem1, mal1),
		treatment = vname1,
		crop = "potato",
		country = "Peru",
		adm1 = "Arequipa",
		adm2 = "Arequipa",
		adm3 = "Santa Rita de Siguas",
		location = "Santa Rita de Siguas",
		elevation = 1270,
		latitude = -16.4937,
		longitude = -72.0952,
		geo_from_source = TRUE,
		planting_date = "2016-12-24",
		harvest_date = "2017-03-28",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = TRUE,
		plot_area = plot_area1,
		row_spacing = 90,
		plant_spacing = 30,
		seed_density = as.numeric(r1$NTP) * plot_adj1,
		plant_density = as.numeric(r1$NPE) * plot_adj1,
		tuber_density = as.numeric(r1$TNTP) * plot_adj1,
		tuber_density_marketable = as.numeric(r1$NMTP) * plot_adj1,
		yield_part = "tubers",
		yield = as.numeric(r1$TTWP) * plot_adj1,
		yield_marketable = as.numeric(r1$MTWP) * plot_adj1,
		yield_dry = (as.numeric(r1$TTWDW) / 1000) * plot_adj1,
		yield_moisture = 100 - as.numeric(r1$DM1),
		yield_isfresh = TRUE,
		# TBFW and TBDW are per-plot fresh and dry aboveground biomass (stems + leaves) in g
		fwy_residue = (as.numeric(r1$TBFW) / 1000) * plot_adj1,
		dmy_residue = (as.numeric(r1$TBDW) / 1000) * plot_adj1,
		harvest_index = as.numeric(r1$HI_DW) * 100,
		chipping_color = as.numeric(r1[["Color Chips"]]),
		plant_vigor = as.numeric(r1$Plant_Vigor),
		tuber_appearance = as.numeric(r1$Tuber_Apper),
		tuber_uniformity = as.numeric(r1$Tub_Unif),
		tuber_size_score = as.numeric(r1$Tub_Size),
		defoliation_score = as.numeric(r1_orig$defo),
		soil_sample_date = "2017-01-11",
		soil_sand = sget1("Sand"),
		soil_silt = sget1("Silt"),
		soil_clay = sget1("Clay"),
		soil_texture = "sandy loam",
		soil_CaCO3 = sget1("CaCO3") * 10,
		soil_EC = sget1("Soil Electrical conductivity"),
		soil_pH = sget1("Soil PH"),
		soil_P = sget1("Phosphorus"),
		soil_SOM = sget1("Organic matter"),
		soil_K = sget1("Potassium"),
		soil_ECEC = sget1("Efective Cation Exchange Capacity"),
		# labeled "Soluble" in template but in meq/100g and sum identically to ECEC (11.2)
		soil_Ca_exch = sget1("Soluble Calcium"),
		soil_Mg_exch = sget1("Soluble Magnesium"),
		soil_Na_exch = sget1("Soluble Sodium"),
		soil_K_exch = sget1("Soluble Potasium"),
		soil_ex_acidity = sget1("Aluminium + hidrogenum"),
		soil_BS = 100
	)

	# --- Trial 2: Oxapampa, Pasco (Late blight) ---
	f2 <- ff[basename(ff) == "PTLate blight092016_OXAPMP_LTLB.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet="Fieldbook", na=na_vals, col_types="text")
	r2_ml <- carobiner::read.excel(f2, sheet="Material_List", na=na_vals, col_types="text")

	m2 <- match(clean_chr(r2$INSTN), clean_chr(r2_ml$Accession_Number))
	if (any(is.na(m2))) stop("unmatched OXAPMP accessions")
	vcode2 <- clean_chr(r2$INSTN)
	vname2 <- clean_chr(r2_ml$Accesion_Name[m2])
	vbreeder2 <- clean_chr(r2_ml$Accesion_Code[m2])
	vname2[is.na(vname2)] <- vbreeder2[is.na(vname2)]
	vname2[is.na(vname2)] <- vcode2[is.na(vname2)]
	fem2 <- ifelse(!is.na(clean_chr(r2_ml$Female_codename[m2])), clean_chr(r2_ml$Female_codename[m2]), clean_chr(r2_ml$Female_AcceNumb[m2]))
	mal2 <- ifelse(!is.na(clean_chr(r2_ml$Male_codename[m2])), clean_chr(r2_ml$Male_codename[m2]), clean_chr(r2_ml$Male_AcceNumb[m2]))
	pop2 <- gsub("\\s+", " ", clean_chr(r2_ml$Population[m2]))
	pop2 <- sub(" population$", "", pop2)
	is_ctrl2 <- tolower(clean_chr(r2_ml$Is_control[m2])) == "check"

	# recompute AUDPC (fraction-days) and rAUDPC from LB1-LB6 at actual 7-day intervals (2016-11-09 to 2016-12-14, 35 days)
	lb_mat <- sapply(1:6, function(k) as.numeric(r2[[paste0("LB", k)]]))
	audpc2 <- rowSums((lb_mat[, 1:5] + lb_mat[, 2:6]) / 2 * 7) / 100
	raudpc2 <- audpc2 / 35

	d2 <- data.frame(
		trial_id = "PTLate_blight092016_OXAPMP_LTLB",
		plot_id = clean_chr(r2$PLOT),
		block_id = clean_chr(r2$REP),
		plot_row = as.integer(r2$ROW),
		plot_columns = as.integer(r2$COL),
		rep = as.integer(r2$REP),
		variety = vname2,
		variety_code = vcode2,
		variety_type = ifelse(!is.na(is_ctrl2) & is_ctrl2, "check", "breeding clone"),
		variety_population = pop2,
		selection_cycle = clean_chr(r2_ml$Cycle[m2]),
		female_parent = fem2,
		male_parent = mal2,
		variety_pedigree = make_ped(fem2, mal2),
		treatment = vname2,
		crop = "potato",
		country = "Peru",
		adm1 = "Pasco",
		adm2 = "Oxapampa",
		adm3 = "Oxapampa",
		location = "Oxapampa",
		elevation = 1810,
		latitude = -10.57745,
		longitude = -75.4043,
		geo_from_source = TRUE,
		planting_date = "2016-09-23",
		harvest_date = "2016-12-14",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		row_spacing = 90,
		plant_spacing = 30,
		seed_density = 10000 / (0.3 * 0.9),
		yield_part = "tubers",
		yield_isfresh = NA,
		stress = "disease",
		pathogen = "Phytophthora infestans",
		AUDPC = audpc2,
		rAUDPC = raudpc2
	)

	# --- Trial 3: San Ramon, Junin ---
	f3 <- ff[basename(ff) == "PTYL201608_CIPSRM_LTLB.xls"]
	r3 <- carobiner::read.excel(f3, sheet="Fieldbook", na=na_vals, col_types="text")
	r3_ml <- carobiner::read.excel(f3, sheet="Material List", na=na_vals, col_types="text")
	r3_orig <- carobiner::read.excel(f3, sheet="Original1", skip=2, na=na_vals, col_types="text")

	m3 <- match(clean_chr(r3$INSTN), clean_chr(r3_ml[["Institutional number"]]))
	if (any(is.na(m3))) stop("unmatched CIPSRM accessions")
	vcode3 <- clean_chr(r3$INSTN)
	vname3 <- clean_chr(r3_ml[["Clone or variety name"]][m3])
	vbreeder3 <- clean_chr(r3_ml[["Code of clone"]][m3])
	# Material List swapped names between CIP380389.1 (Canchan-INIA) and CIP374080.5 (Perricholi)
	vname3[vcode3 == "CIP380389.1"] <- "Canchan-INIA"
	vname3[vcode3 == "CIP374080.5"] <- "Perricholi"
	vname3[is.na(vname3)] <- vbreeder3[is.na(vname3)]
	vname3[is.na(vname3)] <- vcode3[is.na(vname3)]
	fem3 <- ifelse(!is.na(clean_chr(r3_ml[["Female code"]][m3])), clean_chr(r3_ml[["Female code"]][m3]), clean_chr(r3_ml$Female_AcceNumb[m3]))
	mal3 <- ifelse(!is.na(clean_chr(r3_ml[["Male code"]][m3])), clean_chr(r3_ml[["Male code"]][m3]), clean_chr(r3_ml$Male_AcceNumb[m3]))
	pop3 <- gsub("\\s+", " ", clean_chr(r3_ml[["Name Population"]][m3]))
	pop3 <- sub(" population$", "", pop3)
	is_ctrl3 <- vcode3 %in% c("CIP392797.22", "CIP380389.1", "CIP374080.5")
	pop3[pop3 == "Testigos"] <- NA_character_

	mo3 <- match(clean_chr(r3$PLOT), clean_chr(r3_orig$PLOT))
	if (any(is.na(mo3)) || any(clean_chr(r3$INSTN) != clean_chr(r3_orig$CIPNUMBER[mo3]))) {
		stop("CIPSRM Original1 plot/accession mismatch")
	}

	plot_area3 <- 2.7
	plot_adj3 <- 10000 / plot_area3
	d3 <- data.frame(
		trial_id = "PTYL201608_CIPSRM_LTLB",
		plot_id = clean_chr(r3$PLOT),
		block_id = clean_chr(r3_orig$BLOCK[mo3]),
		plot_row = as.integer(r3$ROW),
		plot_columns = as.integer(r3$COL),
		rep = as.integer(r3$REP),
		variety = vname3,
		variety_code = vcode3,
		variety_type = ifelse(is_ctrl3, "check", "breeding clone"),
		variety_population = pop3,
		selection_cycle = clean_chr(r3_ml$Cycle[m3]),
		female_parent = fem3,
		male_parent = mal3,
		variety_pedigree = make_ped(fem3, mal3),
		treatment = vname3,
		crop = "potato",
		country = "Peru",
		adm1 = "Junín",
		adm2 = "Chanchamayo",
		adm3 = "San Ramon",
		location = "San Ramon",
		elevation = 964,
		latitude = -11.16116,
		longitude = -75.34171,
		geo_from_source = TRUE,
		planting_date = "2016-08-16",
		harvest_date = "2016-11-03",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = TRUE,
		# Fertilizacion sheet: 180 kg N, 180 kg P2O5, 160 kg K2O/ha using DAP, KCl, ammonium nitrate (split at planting & hilling)
		fertilizer_used = TRUE,
		fertilizer_type = "DAP;KCl;AN",
		fertilizer_amount = round(391.3043 + 266.6667 + 59.2885 + 272.7273, 1),
		N_fertilizer = 180,
		P_fertilizer = round(180 / 2.29, 2),
		K_fertilizer = round(160 / 1.2051, 2),
		N_splits = 2L,
		# Furadan and Dithane listed on Fertilizacion sheet (doses and dates not reported)
		insecticide_used = TRUE,
		insecticide_product = "carbofuran",
		fungicide_used = TRUE,
		fungicide_product = "mancozeb",
		plot_area = plot_area3,
		row_spacing = 90,
		plant_spacing = 30,
		seed_density = as.numeric(r3$NTP) * plot_adj3,
		plant_density = as.numeric(r3$NPE) * plot_adj3,
		tuber_density = as.numeric(r3$TNTP) * plot_adj3,
		yield_part = "tubers",
		yield = as.numeric(r3$TTWP) * plot_adj3,
		yield_isfresh = TRUE,
		plant_uniformity = as.numeric(r3$Plant_Unif),
		plant_vigor = as.numeric(r3$Plant_Vigor),
		flowering_score = as.numeric(r3$Flowering),
		senescence_score = as.numeric(r3$SE),
		stolon_length_score = as.numeric(r3$Leng_Stolon),
		stolon_number_score = as.numeric(r3$Num_Stolon),
		tuber_appearance = as.numeric(r3$Tuber_Apper),
		tuber_uniformity = as.numeric(r3$Tub_Unif),
		tuber_size_score = as.numeric(r3$Tub_Size)
	)

	d <- carobiner::bindr(d1, d2, d3)
	d$record_id <- seq_len(nrow(d))
	if (anyDuplicated(paste(d$trial_id, d$plot_id))) stop("duplicate trial_id + plot_id")

	# --- Long table: repeated wilting in Santa Rita de Siguas and late blight in Oxapampa ---
	id1 <- d$record_id[d$trial_id == "PTDrought122016_STRITA"]
	wilt_dates <- c("2017-03-02", "2017-03-11")
	wilt_daps <- as.integer(as.Date(wilt_dates) - as.Date("2016-12-24"))
	wilt_cols <- c("PW, %_1", "PW, %_2")
	dl1 <- do.call(rbind, lapply(1:2, function(k) {
		data.frame(
			record_id = id1,
			order = as.integer(k),
			date = wilt_dates[k],
			DAP = wilt_daps[k],
			plant_wilting = as.numeric(r1[[wilt_cols[k]]])
		)
	}))
	dl1 <- dl1[!is.na(dl1$plant_wilting), ]

	id2 <- d$record_id[d$trial_id == "PTLate_blight092016_OXAPMP_LTLB"]
	lb_dates <- c("2016-11-09", "2016-11-16", "2016-11-23", "2016-11-30", "2016-12-07", "2016-12-14")
	lb_daps <- as.integer(as.Date(lb_dates) - as.Date("2016-09-23"))
	dl2 <- do.call(rbind, lapply(1:6, function(k) {
		data.frame(
			record_id = id2,
			order = as.integer(k),
			date = lb_dates[k],
			DAP = lb_daps[k],
			disease = "potato late blight",
			disease_severity = clean_chr(r2[[paste0("LB", k)]]),
			severity_scale = "0-100"
		)
	}))
	dl2 <- dl2[!is.na(dl2$disease_severity), ]

	dlong <- carobiner::bindr(dl1, dl2)
	rownames(dlong) <- NULL
	if (anyDuplicated(paste(dlong$record_id, dlong$order))) stop("duplicate long key")

	# --- Weather: hourly HOBO logger in Santa Rita de Siguas (GMT-05:00) ---
	rw <- carobiner::read.excel(f1, sheet="Weather_data", skip=1, na=na_vals, col_types="text")
	temp_w <- as.numeric(rw[[3]])
	rhum_w <- as.numeric(rw[[4]])
	ok_w <- !is.na(temp_w) | !is.na(rhum_w)
	dt_raw <- clean_chr(rw[[2]][ok_w])
	pdt <- rep(as.POSIXct(NA, tz="UTC"), length(dt_raw))
	is_ser <- grepl("^[0-9]+(\\.[0-9]+)?$", dt_raw)
	if (any(!is_ser)) {
		pdt[!is_ser] <- as.POSIXct(dt_raw[!is_ser], format="%m/%d/%y %I:%M:%S %p", tz="UTC")
	}
	if (any(is_ser)) {
		# Excel parsed MM/DD/YY as DD/MM/YY for days 1-12; swap month and day back
		raw_p <- as.POSIXct(as.numeric(dt_raw[is_ser]) * 86400, origin="1899-12-30", tz="UTC")
		raw_p <- as.POSIXct(round(as.numeric(raw_p) / 60) * 60, origin="1970-01-01", tz="UTC")
		pdt[is_ser] <- as.POSIXct(
			paste0(format(raw_p, "%Y-%d-%m"), " ", format(raw_p, "%H:%M:%S")),
			tz="UTC"
		)
	}
	if (any(is.na(pdt)) || anyDuplicated(pdt)) stop("weather timestamp parsing error")

	wth <- data.frame(
		country = "Peru",
		location = "Santa Rita de Siguas",
		latitude = -16.4937,
		longitude = -72.0952,
		elevation = 1270,
		date = format(pdt, "%Y-%m-%d"),
		time = format(pdt, "%H:%M"),
		temp = round(temp_w[ok_w], 3),
		rhum = round(rhum_w[ok_w], 3)
	)

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues = issues, notes = notes)
}
