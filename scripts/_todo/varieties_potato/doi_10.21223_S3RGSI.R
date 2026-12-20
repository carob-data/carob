# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_vigor_: plant vigor score (1 = very weak to 9 = very vigorous, CIP scale).
# plant_uniformity_: plant uniformity score (1 = very poor to 9 = very uniform, CIP scale).
# flowering_score_: flowering degree score (0 = no buds to 7 = profuse, CIP scale).
# flower_color_: predominant flower color (pink, white).
# growth_habit_: plant growth habit code (PGH, 1-7 scale).
# senescence_score_: foliage senescence score (1 = very late/green to 9 = very early/senescent, CIP scale; in long table).
# stolon_length_: stolon length score (1 = very short to 9 = very long, CIP scale).
# tuber_appearance_: visual tuber appearance score (1 = very poor to 9 = excellent, CIP scale).
# tuber_uniformity_: visual tuber uniformity score (1 = very poor to 9 = very uniform, CIP scale).
# tuber_size_: visual tuber size score (1 = very small to 9 = very large, CIP scale).
# tuber_cracking_: percentage of tubers with cracking (%).
# secondary_growth_: percentage of tubers with secondary growth (%).
# tuber_sprouting_: percentage of tubers with sprouting at harvest (%).
# tuber_knobbiness_: percentage of tubers with knobbiness/malformation (%).
# tuber_lenticels_: percentage of tubers with enlarged lenticels (%).
# nematicide_used_: whether a nematicide was applied (logical).
# nematicide_product_: nematicide active ingredient applied (cadusafos).
# Unmatched vocabulary terms: fungicide_product ("propineb").

carob_script <- function(path) {

"
Dataset for: Asian table potato early maturing. Intermediate trials

Evaluation of abiotic stress tolerance in advance potato clones of the lowland tropic virus resistant population (LTVR - Cycle 7) under heat conditions.
1) San Ramon - 2021. A field trial of 744 potato genotypes, among 689 VHW C7 genotypes, 42 parentals, and 13  checks, were planted using a row and column design at San Ramon during the months of August 2021 to November 2021 under heat conditions in a field experiment. 
2) Arequipa - 2022. A field trial of 676  potato genotypes, among 522 LVTR C7 genotypes, 13 LTVR C5 genotypes; 67 LTVR C6 genotypes; 31 LDM genotypes; 26 LTLB genotypes and 17 varieties, were planted using a row and column design at Arequipa Majes during the months of December 2022 to February 2023. Two irrigation treatments were applied: normal irrigation (NI) and deficit Irrigation (DI)).
3) Huancayo -2022. 3) Huancayo -2022. A field trial of 643 potato genotypes, among 480 LVTR C7 genotypes, 13 LTVR C5 genotypes; 70 LTVR C6 genotypes; 50 LDM genotypes; 20 LTLB genotypes, and 10 varieties, were planted using a row an column design at Huancayo during the months of November 2022 to March 2023.
"

	issues <- "
	San Ramon 2021 fertilizer rates contradict between sheets: Fertilizacion specifies 180-180-160 kg/ha N-P2O5-K2O (DAP, KCl, AN), whereas Crop_management lists two applications of 4 g/plant ammonium nitrate (33% N, 3% P2O5, ~98 kg/ha N); N_fertilizer, P_fertilizer, and K_fertilizer are left NA for San Ramon 2021.
	San Ramon 2021 Weather_data appears to map soil temperature into TMAX (lags air temp by 1 h, warmer by ~5.7 C at night, TMIN > TMAX on 844 midday rows) and air temperature into TMIN, with TMEAN = (TMAX + TMIN)/2; TMIN is mapped to temp/tmin/tmax.
	San Ramon 2021 Weather_data RHMEAN is stuck at 1.0% on 246 readings between 2021-08-27 and 2021-09-04 (sensor startup fault); these 246 readings are set to NA.
	Huancayo 2022 Minimal sheet gives Elevation = 3.304 (km) and Admin3/Admin4 = \"UNALM\"/\"earth.google.com\"; corrected to elevation = 3304 m and official GADM units (Junín / Jauja / San Lorenzo).
	Huancayo 2022 sheep manure (guano de ovino) rate is reported as 125 sacks/ha without kg/sack weight (OM_amount omitted).
	Huancayo 2022 Original sheet has AVDM = 0 on 2 plots with no dry-matter samples (PLOT 450, 453) and CHIP_COLOR = 12 on PLOT 928 (OBS: \"1y42y3 ,2da fritura\", garbled multi-chip score on 1-5 scale); these invalid values are set to NA.
	Unstandardized pesticide active ingredient kept in fungicide_product: propineb (Huancayo 2022).
	Out-of-bounds values kept as recorded: plant_density = 0 and stem_density = 0 on plots with zero emergence, and 1 plot with yield_moisture = 90.003% (9.997% dry matter).
	"

	notes <- "
	Missing: San Ramon 2021: unambiguous NPK fertilizer rates (see ISSUES) and irrigation method.
	Missing: Huancayo 2022: weather data (Weather_data sheet is empty) and organic manure mass in kg/ha.
	01_LTVR_Majes_2022_Cycle 7.xlsx (md5 a74f5c6d247280c282d1d47d1ec0430d) is byte-for-byte identical to the workbook in doi:10.21223/PNCHJP and is skipped here to avoid duplicating records in Carob; see doi_10.21223_PNCHJP.R.
	Plot areas are computed as plants_per_plot x 0.3 m x 0.9 m: 1.62 m2 (6 plants) in San Ramon 2021 (matches Installation and TTYNA) and 1.35 m2 (5 plants) in Huancayo 2022 (corrects the 1.08 m2 = (5-1)*0.3*0.9 fencepost error in Installation/TTYNA so yield matches TTYA when all 5 plants are harvested).
	Both trials read the Original sheet: repeated/timed emergence counts (plant_density) and senescence scores (senescence_score_) are stored in long (San Ramon: 2 senescence evals + 1 emergence count; Huancayo: 2 emergence counts NPE 1ra/2da + 1 senescence eval) to avoid duplicating variables across wide and long tables; Huancayo Original avoids 9 spurious 0 values in Fieldbook where NPH = 0.
	San Ramon 2021 15-min HOBO weather (WINDS SPEED and GUSTS already in m/s; RAIN in mm) is aggregated to hourly via aggregate_hourly().
	Soil_analysis uses per-rep samples (DATA 1/2 in San Ramon; Data1/Data2 in Huancayo, excluding Data3 sheep guano analysis); Potassium in San Ramon is in ppm (mislabeled %) and CICE in mEq/100g (mislabeled %); CaCO3 (< 0.01% in all samples) is omitted.
	Not processed: 01_LTVR_Majes_2022_Cycle 7.xlsx: exact duplicate of file in doi:10.21223/PNCHJP (processed in doi_10.21223_PNCHJP.R).
	Not processed: San Ramon 2021: Fieldbook (subset of Original), Croquis/Area/Lista Insumos/Almacen/Sheet1/Cronograma/LTVR_GS/Nueva Lista sheets, HOBO PAR (constant 1.2) and WCONT1 (undocumented depth, negative values), soluble soil ions (mEq/L), Hunter plant-extract nematicide, selection/lab flags (Selecto SR, Laboratorio Glico, OBS2), per-plant/derived/intermediate columns.
	Not processed: Huancayo 2022: Fieldbook (corrupted zeros on 9 empty plots, missing NPE 1ra), Seleccion para eva organoleptic, Lista de clones Eva Organ, empty Weather_data and Organoleptica sheets, Data3 sheep guano analysis and soluble soil ions (mEq/L) in Soil_analysis, Hunter plant-extract nematicide, Cronograma/Randomizacion/Croquis/Area/Seed Store_Stock/Scale sheets, selection/observation columns, per-plant/derived/intermediate columns.
	"

	uri <- "doi:10.21223/S3RGSI"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato",
		design = "row-column",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;yield_moisture;plant_density;stem_density;tuber_density;tuber_density_marketable;chipping_color",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 3.1 Pro",
		carob_completion = 85,
		carob_effort = 0
	)

	chr <- function(x) {
		x <- trimws(gsub("\u00a0", " ", as.character(x), fixed=TRUE))
		x[!nzchar(x) | x %in% c("NA", ".", "-")] <- NA_character_
		x
	}
	num <- function(x) {
		as.numeric(chr(x))
	}
	soil_num <- function(x) {
		z <- chr(x)
		z[grepl("^<", z)] <- NA_character_
		as.numeric(z)
	}
	soil_tex <- function(x) {
		z <- tolower(chr(x))
		map <- c(
			"franco arcillo arenosa" = "sandy clay loam",
			"franco arcillo arenoso" = "sandy clay loam",
			"franco arenoso" = "sandy loam",
			"franco" = "loam"
		)
		unname(map[z])
	}
	read_soil_block <- function(s, cols) {
		ab <- tolower(chr(s$Abbreviture))
		getv <- function(pat) {
			i <- which(grepl(pat, ab))
			if (length(i) == 0) return(rep(NA_real_, length(cols)))
			soil_num(unlist(s[i[1], cols]))
		}
		gettex <- function() {
			i <- which(ab == "soil texture")
			if (length(i) == 0) return(rep(NA_character_, length(cols)))
			soil_tex(unlist(s[i[1], cols]))
		}
		data.frame(
			soil_sand = getv("^sand$"),
			soil_silt = getv("^silt$"),
			soil_clay = getv("^clay$"),
			soil_texture = gettex(),
			soil_EC = getv("electrical conductivity"),
			soil_pH = getv("^soil ph"),
			soil_P = getv("^phosphorus$"),
			soil_SOM = getv("^organic matter$"),
			soil_N_total = getv("^nitrogen total$") * 10000,
			soil_K = getv("^potassium$"),
			soil_Ca_exch = getv("^exchangeable calcium$"),
			soil_Mg_exch = getv("^exchangeable magnesium$"),
			soil_Na_exch = getv("^exchangeable sodium$"),
			soil_K_exch = getv("^exchangeable potas"),
			soil_ECEC = getv("cation exchange capacity"),
			soil_Cu = getv("^copper$"),
			soil_Zn = getv("^zinc$"),
			soil_Mn = getv("^manganese$"),
			soil_Fe = getv("^iron$"),
			soil_B = getv("^boron$")
		)
	}
	excel_hhmm <- function(frac) {
		mins <- round((frac %% 1) * 1440)
		hh <- (mins %/% 60L) %% 24L
		mm <- mins %% 60L
		sprintf("%02d:%02d", hh, mm)
	}

	agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")

	# ------------------------------------------------------------------
	# 1. San Ramon 2021 (Junin, Chanchamayo; Row-Column; heat stress)
	# ------------------------------------------------------------------
	f1 <- ff[basename(ff) == "01_VHW_SR_2021_Cycle 7.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Original", col_types="text", .name_repair="unique_quiet")
	ml1 <- carobiner::read.excel(f1, sheet="Material list", col_types="text")
	sa1 <- carobiner::read.excel(f1, sheet="Soil_analysis ", col_types="text")
	w1_raw <- carobiner::read.excel(f1, sheet="Weather_data", col_types="text")

	# 6 plants/plot at 0.3 m x 0.9 m = 1.62 m2 (matches Installation and TTYNA)
	pa1 <- 6 * 0.3 * 0.9
	snpp1 <- cbind(num(r1[["SNPP P1"]]), num(r1[["SNPP P2"]]), num(r1[["SNPP P3"]]))
	has_sn1 <- rowSums(!is.na(snpp1)) > 0
	snpp1_mean <- rep(NA_real_, nrow(r1))
	snpp1_mean[has_sn1] <- rowMeans(snpp1[has_sn1, , drop=FALSE], na.rm=TRUE)
	npe1 <- num(r1$NPE)

	# Original has two SE columns (col 20 early, col 28 final)
	se_cols1 <- grep("^SE\\.\\.\\.", names(r1))
	se1_early <- num(r1[[se_cols1[1]]])
	se1_final <- num(r1[[se_cols1[2]]])

	grp1 <- chr(r1$Grupo)
	vtype1 <- ifelse(grp1 %in% c("Checks", "CONTROL"), "check",
		ifelse(grp1 == "Parentales", "parental", "advanced clone"))
	d1 <- data.frame(
		trial_id = "SanRamon_2021",
		plot_id = paste0("SR21_", chr(r1$PLOT)),
		rep = as.integer(num(r1$REP)),
		plot_row = as.integer(num(r1$row)),
		plot_columns = as.integer(num(r1$col)),
		variety_code = chr(r1$INSTN),
		variety_alt = chr(r1[["Collecting number/Breeder code"]]),
		variety_type = vtype1,
		plot_area = pa1,
		row_spacing = 90,
		plant_spacing = 30,
		seed_density = num(r1$NTP) * 10000 / pa1,
		stem_density = snpp1_mean * npe1 * 10000 / pa1,
		tuber_density = num(r1$TNTP) * 10000 / pa1,
		yield = num(r1$TTWP) * 10000 / pa1,
		yield_moisture = 100 - num(r1$AVDM),
		plant_uniformity_ = num(r1$Plant_Unif),
		plant_vigor_ = num(r1$Plant_Vigor),
		flowering_score_ = num(r1$Flowering),
		flower_color_ = tolower(chr(r1[["Flower Color"]])),
		tuber_appearance_ = num(r1$Tuber_Apper),
		tuber_uniformity_ = num(r1$Tub_Unif),
		tuber_size_ = num(r1$Tub_Size),
		tuber_cracking_ = num(r1[["CK (%)"]]),
		secondary_growth_ = num(r1[["SG (%)"]]),
		tuber_knobbiness_ = num(r1[["KN (%)"]]),
		tuber_lenticels_ = num(r1$Lentic)
	)
	d1$record_id <- seq_len(nrow(d1))

	p1_fem <- ifelse(is.na(chr(ml1$Female_AcceNumb)), chr(ml1$Female_codename), chr(ml1$Female_AcceNumb))
	p1_mal <- ifelse(is.na(chr(ml1$Male_AcceNumb)), chr(ml1$Male_codename), chr(ml1$Male_AcceNumb))
	ped1 <- data.frame(
		variety_code = chr(ml1$Accession_Number),
		female_parent = p1_fem,
		male_parent = p1_mal,
		variety_pedigree = ifelse(!is.na(p1_fem) & !is.na(p1_mal), paste(p1_fem, p1_mal, sep=" x "), NA_character_),
		variety_population = chr(ml1$Population),
		selection_cycle = chr(ml1$Cycle)
	)
	ped1 <- ped1[!duplicated(ped1$variety_code), ]
	d1 <- merge(d1, ped1, by="variety_code", all.x=TRUE, sort=FALSE)

	# Named check/control varieties
	vnames1 <- c(
		CIP392797.22 = "UNICA",
		CIP390479.9 = "Tacna",
		CIP380389.1 = "Canchan",
		CIP391691.96 = "Serranita",
		CIP720064 = "Yungay",
		CIP384866.5 = "Amarilis-INIA",
		CIP800048 = "Desiree",
		CIP388611.22 = "Reiche",
		CIP704481 = "Amarilla",
		CIP720043 = "Revolucion"
	)
	d1$variety <- ifelse(d1$variety_code %in% names(vnames1), unname(vnames1[d1$variety_code]), d1$variety_code)
	d1$treatment <- d1$variety

	# Soil analysis: DATA 1 = Rep 1, DATA 2 = Rep 2
	s1 <- read_soil_block(sa1, c("DATA 1", "DATA 2"))
	s1$rep <- 1:2
	d1 <- merge(d1, s1, by="rep", all.x=TRUE, sort=FALSE)
	d1 <- d1[order(d1$record_id), ]

	d1$country <- "Peru"
	# GADM 4.1 for (-11.1275, -75.356389)
	d1$adm1 <- "Junín"
	d1$adm2 <- "Chanchamayo"
	d1$adm3 <- "San Ramon"
	d1$location <- "San Ramon"
	d1$latitude <- -11.1275
	d1$longitude <- -75.356389
	d1$elevation <- 828
	d1$geo_from_source <- TRUE
	d1$planting_date <- "2021-08-25"
	d1$harvest_date <- "2021-11-23"
	d1$stress <- "heat"
	d1$irrigated <- TRUE
	d1$irrigation_number <- 10L
	d1$irrigation_dates <- "2021-08-27;2021-08-30;2021-09-03;2021-09-08;2021-09-15;2021-09-22;2021-09-29;2021-10-12;2021-10-23;2021-11-06"
	# Fertilizer rates left NA due to contradiction between Fertilizacion and Crop_management
	d1$fertilizer_used <- TRUE
	d1$fertilizer_date <- "2021-08-27;2021-10-05"
	d1$foliar_fertilizer_used <- TRUE
	d1$N_fertilizer <- NA_real_
	d1$P_fertilizer <- NA_real_
	d1$K_fertilizer <- NA_real_
	d1$herbicide_used <- TRUE
	d1$herbicide_product <- "glyphosate, potassium salt;metribuzin;paraquat dichloride"
	d1$herbicide_times <- 3L
	d1$herbicide_dates <- "2021-08-31;2021-10-11;2021-10-12"
	d1$insecticide_used <- TRUE
	d1$insecticide_product <- "abamectin;beta-cyfluthrin;chlorpyrifos;imidacloprid;lambda-cyhalothrin;methomyl"
	d1$insecticide_times <- 5L
	d1$insecticide_dates <- "2021-09-01;2021-10-11;2021-10-18;2021-11-02;2021-11-10"
	d1$fungicide_used <- TRUE
	d1$fungicide_product <- "iprodione;mancozeb;pcnb"
	d1$fungicide_times <- 4L
	d1$fungicide_dates <- "2021-08-27;2021-10-27;2021-10-29;2021-11-10"

	# Emergence count and both senescence evaluations for San Ramon 2021 -> long table
	dl1 <- rbind(
		data.frame(record_id = seq_len(nrow(r1)), order = 1L, plant_density = npe1 * 10000 / pa1, senescence_score_ = se1_early),
		data.frame(record_id = seq_len(nrow(r1)), order = 2L, plant_density = NA_real_, senescence_score_ = se1_final)
	)
	dl1 <- dl1[rowSums(!is.na(dl1[, c("plant_density", "senescence_score_")])) > 0, ]

	# San Ramon 2021 15-min HOBO weather -> hourly
	# TMIN is air temperature (TMAX appears to be soil temp; TMEAN = (TMAX+TMIN)/2)
	# RHMEAN stuck at 1.0% on 246 startup rows (2021-08-27 to 2021-09-04) set to NA
	w1_date <- as.character(as.Date(num(w1_raw$DATE), origin="1899-12-30"))
	w1_rh <- num(w1_raw$RHMEAN)
	w1_rh[!is.na(w1_rh) & w1_rh == 1 & w1_date <= "2021-09-04"] <- NA_real_
	w1_sub <- data.frame(
		station_id = "San_Ramon_2021",
		country = "Peru",
		location = "San Ramon",
		latitude = -11.1275,
		longitude = -75.356389,
		date = w1_date,
		time = excel_hhmm(num(w1_raw$HOUR)),
		prec = num(w1_raw$RAIN),
		temp = num(w1_raw$TMIN),
		tmin = num(w1_raw$TMIN),
		tmax = num(w1_raw$TMIN),
		rhum = w1_rh,
		wspd = num(w1_raw[["WINDS SPEED"]]),
		wgst = num(w1_raw$GUSTS),
		wdir = num(w1_raw[["WINDS DIRECTION"]])
	)
	wth <- agg_hourly(w1_sub)

	# ------------------------------------------------------------------
	# 2. Huancayo 2022 (Junin, Jauja, San Lorenzo; Row-Column)
	# ------------------------------------------------------------------
	f2 <- ff[basename(ff) == "01_PTYield112022_EXP_LTVR_HYO.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet="Original", col_types="text", .name_repair="unique_quiet")
	ml2 <- carobiner::read.excel(f2, sheet="Material_List", col_types="text")
	sa2 <- carobiner::read.excel(f2, sheet="Soil_analysis", col_types="text")

	# 5 plants/plot at 0.3 m x 0.9 m = 1.35 m2 (corrects Installation/TTYNA 1.08 m2 fencepost error)
	pa2 <- 5 * 0.3 * 0.9
	npe2_1 <- num(r2[["NPE (1ra)"]])
	npe2_2 <- num(r2[["NPE (2da)"]])
	avdm2 <- num(r2$AVDM)
	# Two plots (450, 453) have AVDM = 0 with NA FWTS1/DWTS1 (empty-formula artifact)
	avdm2[!is.na(avdm2) & avdm2 == 0] <- NA_real_

	# Original has two CHIP_COLOR columns: col 60 (all NA) and col 71 (1167 non-NA)
	cc_cols2 <- grep("^CHIP_COLOR", names(r2))
	chip2 <- num(r2[[cc_cols2[length(cc_cols2)]]])
	# PLOT 928 records "12" (OBS: "1y42y3 ,2da fritura"), invalid on the 1-5 CIP scale
	chip2[!is.na(chip2) & chip2 > 5] <- NA_real_

	grp2 <- chr(r2$Grupo)
	vtype2 <- ifelse(grp2 == "Check", "check",
		ifelse(grp2 == "Var", "variety", "advanced clone"))
	cyc2 <- chr(r2$CYCLE)
	cyc2[cyc2 == "Cycel 4"] <- "Cycle 4"

	d2 <- data.frame(
		trial_id = "Huancayo_2022",
		plot_id = paste0("HYO22_", chr(r2$PLOT)),
		rep = as.integer(num(r2$REP)),
		plot_row = as.integer(num(r2$ROW)),
		plot_columns = as.integer(num(r2$COL)),
		variety_code = chr(r2$INSTN),
		variety_alt = chr(r2[["Collecting number/Breeder code"]]),
		variety_type = vtype2,
		selection_cycle = cyc2,
		plot_area = pa2,
		row_spacing = 90,
		plant_spacing = 30,
		seed_density = num(r2$NTP) * 10000 / pa2,
		tuber_density = num(r2$TNTP) * 10000 / pa2,
		tuber_density_marketable = num(r2$NMTP) * 10000 / pa2,
		yield = num(r2$TTWTP) * 10000 / pa2,
		yield_marketable = num(r2$MTWP) * 10000 / pa2,
		yield_moisture = 100 - avdm2,
		chipping_color = chip2,
		flowering_score_ = num(r2$Flwdgr),
		growth_habit_ = num(r2$PGH),
		plant_uniformity_ = num(r2$Plant_Unif),
		plant_vigor_ = num(r2$Plant_Vigor),
		stolon_length_ = num(r2[["Long stolon"]]),
		tuber_appearance_ = num(r2$Tuber_Apper),
		tuber_uniformity_ = num(r2$Tub_Unif),
		tuber_size_ = num(r2$Tub_Size),
		tuber_cracking_ = num(r2[["Crack %"]]),
		secondary_growth_ = num(r2[["SG%"]]),
		tuber_sprouting_ = num(r2[["TS %"]])
	)
	d2$record_id <- seq_len(nrow(d2)) + max(d1$record_id)

	p2_fem <- ifelse(is.na(chr(ml2$Female_AcceNumb)), chr(ml2$Female_codename), chr(ml2$Female_AcceNumb))
	p2_mal <- ifelse(is.na(chr(ml2$Male_AcceNumb)), chr(ml2$Male_codename), chr(ml2$Male_AcceNumb))
	vname2 <- chr(ml2[["Accesion name"]])
	vname2[vname2 == "INIA 309;SERRANITA"] <- "Serranita"
	ped2 <- data.frame(
		variety_code = chr(ml2$INSTN),
		variety_name_ = vname2,
		female_parent = p2_fem,
		male_parent = p2_mal,
		variety_pedigree = ifelse(!is.na(p2_fem) & !is.na(p2_mal), paste(p2_fem, p2_mal, sep=" x "), NA_character_),
		variety_population = chr(ml2$Population)
	)
	ped2 <- ped2[!duplicated(ped2$variety_code), ]
	d2 <- merge(d2, ped2, by="variety_code", all.x=TRUE, sort=FALSE)
	d2$variety <- ifelse(!is.na(d2$variety_name_), d2$variety_name_, d2$variety_code)
	d2$variety_name_ <- NULL
	d2$treatment <- d2$variety

	# Soil analysis: Data1 = Rep 1, Data2 = Rep 2 (Data3 is sheep guano analysis, excluded)
	s2 <- read_soil_block(sa2, c("Data1", "Data2"))
	s2$rep <- 1:2
	d2 <- merge(d2, s2, by="rep", all.x=TRUE, sort=FALSE)
	d2 <- d2[order(d2$record_id), ]

	d2$country <- "Peru"
	# GADM 4.1 for (-11.853456, -75.389495); Minimal Elevation = 3.304 (km) -> 3304 m
	d2$adm1 <- "Junín"
	d2$adm2 <- "Jauja"
	d2$adm3 <- "San Lorenzo"
	d2$location <- "San Lorenzo"
	d2$latitude <- -11.853456
	d2$longitude <- -75.389495
	d2$elevation <- 3304
	d2$geo_from_source <- TRUE
	d2$planting_date <- "2022-11-22"
	d2$harvest_date <- "2023-03-16"
	d2$irrigated <- TRUE
	d2$irrigation_method <- "furrow"
	d2$irrigation_number <- 1L
	d2$irrigation_dates <- "2022-12-01"
	# Nominal 180-180-160 kg/ha N-P2O5-K2O from Fertilizacion; sheep manure (125 sacks/ha) at planting
	d2$fertilizer_used <- TRUE
	d2$fertilizer_type <- "AN;DAP;KCl"
	d2$fertilizer_date <- "2022-11-22;2023-01-05"
	d2$foliar_fertilizer_used <- TRUE
	d2$N_fertilizer <- 180
	d2$P_fertilizer <- round(180 / 2.29, 2)
	d2$K_fertilizer <- round(160 / 1.2051, 2)
	d2$OM_used <- TRUE
	d2$OM_type <- "sheep manure (dried)"
	d2$herbicide_used <- TRUE
	d2$herbicide_product <- "metribuzin"
	d2$herbicide_dates <- "2022-12-17"
	d2$insecticide_used <- TRUE
	d2$insecticide_product <- "beta-cyfluthrin;cyfluthrin;deltamethrin;fipronil;imidacloprid"
	d2$fungicide_used <- TRUE
	d2$fungicide_product <- "benomyl;cymoxanil;dimethomorph;mancozeb;pcnb;propineb"
	d2$nematicide_used_ <- TRUE
	d2$nematicide_product_ <- "cadusafos"

	# Both emergence counts and senescence score for Huancayo 2022 -> long table
	rid2 <- d2$record_id
	dl2 <- rbind(
		data.frame(record_id = rid2, order = 1L, plant_density = npe2_1 * 10000 / pa2, senescence_score_ = num(r2$SE)),
		data.frame(record_id = rid2, order = 2L, plant_density = npe2_2 * 10000 / pa2, senescence_score_ = NA_real_)
	)
	dl2 <- dl2[rowSums(!is.na(dl2[, c("plant_density", "senescence_score_")])) > 0, ]

	# ------------------------------------------------------------------
	# Combine trials and long table
	# ------------------------------------------------------------------
	d <- carobiner::bindr(d1, d2)
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d <- d[order(d$record_id), ]
	rownames(d) <- NULL

	dlong <- carobiner::bindr(dl1, dl2)
	dlong <- dlong[order(dlong$record_id, dlong$order), ]
	rownames(dlong) <- NULL

	rownames(wth) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues = issues, notes = notes)
}
