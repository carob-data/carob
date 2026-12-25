# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tuber_appearance: visual tuber appearance score (1 = very poor to 9 = excellent, CIP scale).
# tuber_uniformity: visual tuber uniformity score (1 = very poor to 9 = excellent, CIP scale).
# tuber_size_score: visual tuber size score (1 = very small to 9 = very large, CIP scale).
# senescence_score: foliage senescence score (1 = very late/green to 9 = very early/senescent, CIP scale).
# plant_vigor: plant vigor score (1 = very weak to 9 = very vigorous, CIP scale).
# plant_uniformity: plant uniformity score (1 = very poor to 9 = very uniform, CIP scale).
# flowering_score: flowering degree score (0 = no buds to 7 = profuse, CIP scale).
# flower_color: predominant flower color (white, purple, blue).
# growth_habit: plant growth habit code (PGH, 1-3 scale; 0 recorded on 1 plot).
# stolon_length_score: stolon length score (1 = very short to 9 = very long, CIP scale).
# plant_wilting: visual plant wilting score under water deficit (1 = no wilting to 9 = severe wilting, CIP scale; in long table).
# tuber_cracking: percentage of tubers with cracking (%).
# secondary_growth: percentage of tubers with secondary growth (%).
# tuber_sprouting: percentage of tubers with sprouting at harvest (%).
# tuber_knobbiness: percentage of tubers with knobbiness/malformation (%).
# tuber_glucose: tuber glucose concentration (mg/dL; Majes 2018 glu_C and Majes 2022 DI mean of basal/center/apical measurements where numeric).
# nematicide_used: whether a nematicide was applied (logical).
# nematicide_product: nematicide active ingredient applied (cadusafos).

## NEW VALUES
# insecticide_product: lufenuron, profenofos

## DUPLICATE
# doi_10.21223_HZTMZI has a subset of these data (rejected).
# 01_LTVR_Majes_2022_Cycle 7.xlsx is also in doi_10.21223_S3RGSI. It is processed here only.

carob_script <- function(path) {

"
Dataset for:  Asian table potato early maturing. Preliminary trials

Evaluation of abiotic stress tolerance in advance potato clones of the lowland tropic virus resistant population (LTVR - Cycle 7) under drought conditions.
1) Arequipa, Majes -2018. A field trial of 1585 potato genotypes, among 1542 LVTR C7 genotypes, 41 parentals, and 2 checks, was planted using an Incomplete block design (Alpha design) of 264 blocks of 12 genotypes each, at Majes - Arequipa during the months of November 2018 to February 2019. Two irrigation treatments were applied: normal irrigation (NI) and deficit Irrigation (DI)).
2) Lima, La Molina - 2020. A field trial of 2554 potato genotypes, among 2237 LVTR C7 genotypes, 41 parentals, and 7  checks, were planted using a row and column design at La Molina - Lima during the months of November 2020 to February 2021. Two irrigation treatments were applied: normal irrigation (NI) and deficit Irrigation (DI)).
3) Arequipa, Santa Rita de Siguas - 2022. A field trial of 676  potato genotypes, among 522 LVTR C7 genotypes, 13 LTVR C5 genotypes; 67 LTVR C6 genotypes; 31 LDM genotypes; 26 LTLB genotypes and 17 varieties, were planted using a row and column design at Arequipa Majes during the months of December 2022 to February 2023. Two irrigation treatments were applied: normal irrigation (NI) and deficit Irrigation (DI)).
"

issues <- "
	La Molina 2020: two sheets have different N and P fertilizer rates (180-100-160 kg/ha N-P2O5-K2O in one); N and P are not given.
	Majes 2018: 13 plots have a tuber moisture above 90%, and 21 plots a total fresh biomass above 100 t/ha.
	Majes 2018 and 2022: fertilizer rates are the planned rates.
	La Molina 2020: 50 plots with normal irrigation have zero tubers, but also a number of plants with tubers; yield kept as 0.
"

notes <- "
	There are three trials, each with normal and deficit irrigation: Majes 2018, La Molina 2020 and Santa Rita de Siguas (Majes) 2022.
	Plot area is the number of plants x 0.3 x 0.9 m: 1.08 m2 in 2018 and 2020 and 1.62 m2 in 2022. The source uses (n - 1) plants for 2020 and 2022, and thus has higher yields.
	La Molina 2020: 1,216 plots (1,078 with deficit irrigation) had plants but none with tubers. The source has no tuber weight for these; yield is set to 0.
	Majes 2022: plot 2631 has 8 kg of discarded tubers, but no discarded tubers were counted; this weight is not included in the yield.
	Majes 2018: sheet Original is used, as it has more variables than Fieldbook. The dates of the second and third evaluation are from sheet Actividades_Exps.
	Majes 2018 and 2022: chipping color is in the long table, because there are several evaluations after storage.
	Weather data are aggregated to one hour. Wind speed was converted from km/h and, for 2022, rain from inches. Wind speed of the station in the irrigated part (2022) is always zero, and is not used.
	Soil values below the detection limit are missing.
	MISSING: soil, weather and irrigation dates for La Molina 2020; irrigation method and pesticides for Majes 2018.

	NOT PROCESSED
	01_PTAbiotic stress112018_Majes_VHW_Cycle 7.xlsx: variable \"standard\" (not explained), standard deviation of the NDVI, dates of irrigation (not separated by treatment).
	01_LTVR_LM_2020_VHW_Cycle 7.xlsx: Cronograma sheets (these have dates in 2018).
	01_LTVR_Majes_2022_Cycle 7.xlsx: Enmiendas_Compost-Majes (80 plots with four treatments, T0-T3, that are not explained), Humedad del Suelo (soil moisture by replicate), and the soil temperature and soil moisture sensors in the weather sheets (wrong values).
"

	uri <- "doi:10.21223/PNCHJP"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato",
		design = "alpha;row-column",
		data_type = "experiment",
		treatment_vars = "variety;irrigation_fulfillment",
		response_vars = "yield;yield_marketable;yield_moisture;plant_density;stem_density;tuber_density;tuber_density_marketable;fwy_residue;dmy_residue;fwy_total;dmy_total;harvest_index;chipping_color;reflectance;NDVI;ground_cover;plant_wilting;tuber_glucose",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 3.1 Pro; Claude Opus 5.6",
		carob_completion = 90
	)

	chr <- function(x) {
		x <- trimws(gsub("\u00a0", " ", as.character(x), fixed=TRUE))
		x[!nzchar(x) | x %in% c("NA", ".", "-")] <- NA_character_
		x
	}
	num <- function(x) {
		z <- chr(x)
		# Glucometer out-of-range / error codes in Majes 2022 DI Azucares columns
		z[z %in% c("E-3", "Err", "Hi", "Lo")] <- NA_character_
		as.numeric(z)
	}
	soil_num <- function(x) {
		z <- chr(x)
		# Values below detection limit (e.g. "< 0.01", "<0.02") left NA
		z[grepl("^<", z)] <- NA_character_
		as.numeric(z)
	}
	soil_tex <- function(x) {
		z <- tolower(chr(x))
		map <- c(
			"franco arenoso" = "sandy loam",
			"franco arcillo arenoso" = "sandy clay loam",
			"franco arcillo arenosa" = "sandy clay loam",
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
			soil_CaCO3 = getv("^caco3$") * 10,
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
	# 1. Majes 2018 (Arequipa, El Pedregal; Alpha design; NI & DI)
	# ------------------------------------------------------------------
	f1 <- ff[basename(ff) == "01_PTAbiotic stress112018_Majes_VHW_Cycle 7.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Original", col_types="text")
	ml1 <- carobiner::read.excel(f1, sheet="Material_List", col_types="text")
	sa1 <- carobiner::read.excel(f1, sheet="Soil_analysis", col_types="text")
	w1_raw <- carobiner::read.excel(f1, sheet="Weather_data", col_types="text")

	# 4 plants/plot at 0.3 m x 0.9 m = 1.08 m2 (matches TTYNA = TTWP * 10 / 1.08)
	pa1 <- 4 * 0.3 * 0.9
	is_di1 <- chr(r1$FACTOR) == "deficit_irrigation"
	instn1 <- chr(r1$INSTN)
	# Five plots record "Serranita" directly instead of CIP391691.96
	instn1[instn1 == "Serranita"] <- "CIP391691.96"
	npe1 <- num(r1$NPE)
	nph1 <- num(r1$NPH)
	# TAFW, TADW, TBFW, TBDW are in g/plot (TBFW = TTWP*1000 + TAFW); * 10 / pa1 converts to kg/ha
	d1 <- data.frame(
		trial_id = "Majes_2018",
		plot_id = paste0("M18_", chr(r1$PLOT)),
		rep = as.integer(num(r1$REP)),
		block_id = chr(r1$BLOCK),
		variety_code = instn1,
		variety_alt = chr(r1[["Breeder Code"]]),
		irrigated = TRUE,
		irrigation_fulfillment = ifelse(is_di1, "deficit", "full"),
		drought = is_di1,
		stress = ifelse(is_di1, "drought", "none"),
		plot_area = pa1,
		row_spacing = 90,
		plant_spacing = 30,
		seed_density = num(r1$NTP) * 10000 / pa1,
		plant_density = npe1 * 10000 / pa1,
		stem_density = num(r1$SNPP) * nph1 * 10000 / pa1,
		tuber_density = num(r1$TNTP) * 10000 / pa1,
		yield = num(r1$TTWP) * 10000 / pa1,
		yield_moisture = 100 - num(r1$AVTDMC),
		fwy_residue = num(r1$TAFW) * 10 / pa1,
		dmy_residue = num(r1$TADW) * 10 / pa1,
		fwy_total = num(r1$TBFW) * 10 / pa1,
		dmy_total = num(r1$TBDW) * 10 / pa1,
		harvest_index = num(r1$HI_DW) * 100,
		tuber_glucose = num(r1$glu_C),
		tuber_appearance = num(r1$Tuber_Apper),
		tuber_uniformity = num(r1$Tub_Unif),
		tuber_size_score = num(r1$Tub_Size)
	)
	d1$record_id <- seq_len(nrow(d1))

	p1_fem <- ifelse(is.na(chr(ml1$Female_AcceNumb)), chr(ml1$Female_codename), chr(ml1$Female_AcceNumb))
	p1_mal <- ifelse(is.na(chr(ml1$Male_AcceNumb)), chr(ml1$Male_codename), chr(ml1$Male_AcceNumb))
	pop1 <- chr(ml1$Population)
	vtype1 <- ifelse(pop1 %in% c("CHECK", "A"), "check",
		ifelse(pop1 == "Parental", "parental", "advanced clone"))
	ped1 <- data.frame(
		variety_code = chr(ml1$Accession_Number),
		variety_name = chr(ml1$Accesion_Name),
		female_parent = p1_fem,
		male_parent = p1_mal,
		variety_pedigree = ifelse(!is.na(p1_fem) & !is.na(p1_mal), paste(p1_fem, p1_mal, sep=" x "), NA_character_),
		variety_population = ifelse(pop1 %in% c("CHECK", "A", "Parental"), NA_character_, pop1),
		selection_cycle = chr(ml1$Cycle),
		variety_type = vtype1
	)
	ped1 <- ped1[!duplicated(ped1$variety_code), ]
	d1 <- merge(d1, ped1, by="variety_code", all.x=TRUE, sort=FALSE)
	d1$variety <- ifelse(!is.na(d1$variety_name), d1$variety_name, d1$variety_code)
	d1$variety_name <- NULL
	d1$treatment <- paste0(d1$variety, "; ", ifelse(d1$drought, "deficit irrigation", "normal irrigation"))

	# Soil analysis: Data1/Data2 = NI rep 1/2, Data3/Data4 = DI (water restricted) rep 1/2
	s1 <- read_soil_block(sa1, c("Data1", "Data2", "Data3", "Data4"))
	s1$drought <- c(FALSE, FALSE, TRUE, TRUE)
	s1$rep <- c(1L, 2L, 1L, 2L)
	d1 <- merge(d1, s1, by=c("drought", "rep"), all.x=TRUE, sort=FALSE)
	d1 <- d1[order(d1$record_id), ]

	d1$country <- "Peru"
	# GADM 4.1 for (-16.304004, -72.15638)
	d1$adm1 <- "Arequipa"
	d1$adm2 <- "Arequipa"
	d1$adm3 <- "Santa Isabel de Siguas"
	d1$location <- "El Pedregal"
	d1$latitude <- -16.304004
	d1$longitude <- -72.15638
	d1$elevation <- 1578
	d1$geo_from_source <- TRUE
	d1$planting_date <- "2018-11-19"
	d1$harvest_date <- "2019-02-21"
	# Nominal 180-180-160 kg/ha N-P2O5-K2O from Area y Fertilizacion (DAP 18-46-0, AN 33-0-0, SOP/KCl)
	d1$fertilizer_used <- TRUE
	d1$fertilizer_type <- "AN;DAP;SOP"
	d1$N_fertilizer <- 180
	d1$P_fertilizer <- round(180 / 2.29, 2)
	d1$K_fertilizer <- round(160 / 1.2051, 2)

	# Repeated in-season evaluations and cold-chipping color for Majes 2018 -> long table
	# Actividades_Exps: 2da eval & Drone 1 on 2019-01-23, 3ra eval & Drone 2 on 2019-02-07
	dl1_list <- list(
		data.frame(
			record_id = seq_len(nrow(r1)),
			order = 1L,
			date = NA_character_,
			timing = NA_character_,
			reflectance = num(r1$CR_EV1),
			NDVI = NA_real_,
			ground_cover = NA_real_,
			plant_wilting = NA_real_,
			chipping_color = num(r1$Chip_Color)
		),
		data.frame(
			record_id = seq_len(nrow(r1)),
			order = 2L,
			date = "2019-01-23",
			timing = NA_character_,
			reflectance = num(r1$CR_EV2),
			NDVI = num(r1$NDVI_EV1),
			ground_cover = num(r1$CC_EV1),
			plant_wilting = num(r1$PW_EV1),
			chipping_color = NA_real_
		),
		data.frame(
			record_id = seq_len(nrow(r1)),
			order = 3L,
			date = "2019-02-07",
			timing = NA_character_,
			reflectance = num(r1$CR_EV3),
			NDVI = num(r1$NDVI_EV2),
			ground_cover = num(r1$CC_EV2),
			plant_wilting = num(r1$PW_EV2),
			chipping_color = NA_real_
		)
	)
	dl1 <- do.call(rbind, dl1_list)
	dl1 <- dl1[rowSums(!is.na(dl1[, c("reflectance", "NDVI", "ground_cover", "plant_wilting", "chipping_color")])) > 0, ]

	# Majes 2018 10-min HOBO weather -> hourly; WINDS/GUSTS in km/h (0.33 m/s * 3.6 steps) -> m/s
	dt1_ser <- num(w1_raw$DATE)
	w1_sub <- data.frame(
		station_id = "Majes_2018",
		country = "Peru",
		location = "El Pedregal",
		latitude = -16.304004,
		longitude = -72.15638,
		date = as.character(as.Date(floor(dt1_ser), origin="1899-12-30")),
		time = excel_hhmm(dt1_ser),
		prec = num(w1_raw$RAIN),
		temp = num(w1_raw$TMEAN),
		tmin = num(w1_raw$TMEAN),
		tmax = num(w1_raw$TMEAN),
		rhum = num(w1_raw$RHMEAN),
		dewp = num(w1_raw$DEWPT),
		wspd = num(w1_raw$WINDS) / 3.6,
		wgst = num(w1_raw$GUSTS) / 3.6,
		wdir = num(w1_raw$WINDD)
	)
	w1 <- agg_hourly(w1_sub)

	# ------------------------------------------------------------------
	# 2. La Molina 2020 (Lima, La Molina; Row-Column design; NI & DI)
	# ------------------------------------------------------------------
	f2 <- ff[basename(ff) == "01_LTVR_LM_2020_VHW_Cycle 7.xlsx"]
	r2n <- carobiner::read.excel(f2, sheet="Fieldbook Normal Irrigation", col_types="text", .name_repair="unique_quiet")
	r2d <- carobiner::read.excel(f2, sheet="Fieldbook Defficit  Irrigation", col_types="text", .name_repair="unique_quiet")
	ml2 <- carobiner::read.excel(f2, sheet="Material list", col_types="text")

	# 4 plants/plot at 0.3 m x 0.9 m = 1.08 m2 (corrects Installation/TTYNA 0.81 m2 fencepost error)
	pa2 <- 4 * 0.3 * 0.9
	build_lm20 <- function(r, is_di, tntp_col) {
		tc <- chr(r$type_clone)
		vtype <- ifelse(tc %in% c("Control", "Control-Unica"), "check",
			ifelse(tc == "Parentals", "parental", "advanced clone"))
		data.frame(
			trial_id = "LaMolina_2020",
			plot_id = paste0(ifelse(is_di, "LM20_DI_", "LM20_NI_"), chr(r$PLOT)),
			rep = as.integer(num(r$rep)),
			plot_row = as.integer(num(r$row)),
			plot_columns = as.integer(num(r$col)),
			variety_code = chr(r$accession),
			variety_alt = chr(r$Breeder_Code),
			variety_type = vtype,
			irrigated = TRUE,
			irrigation_fulfillment = ifelse(is_di, "deficit", "full"),
			drought = is_di,
			stress = ifelse(is_di, "drought", "none"),
			planting_date = ifelse(is_di, "2020-11-23", "2020-11-16"),
			harvest_date = "2021-02-20",
			plot_area = pa2,
			row_spacing = 90,
			plant_spacing = 30,
			seed_density = num(r$NTP) * 10000 / pa2,
			# NPE not recorded in La Molina 2020; plant_density from NPH
			plant_density = num(r$NPH) * 10000 / pa2,
			tuber_density = num(r[[tntp_col]]) * 10000 / pa2,
			yield = num(r$TTWP) * 10000 / pa2,
			yield_moisture = 100 - num(r$DM),
			senescence_score = num(r$SE),
			tuber_appearance = num(r$Tuber_Apper),
			tuber_uniformity = num(r$Tub_Unif),
			tuber_size_score = num(r$Tub_Size),
			herbicide_used = TRUE,
			herbicide_product = "metribuzin",
			herbicide_times = 1L,
			herbicide_dates = ifelse(is_di, "2020-12-09", "2020-12-02"),
			# Absolute 60 CS (spinetoram), Movento (spirotetramat), Evisect (thiocyclam)
			insecticide_used = TRUE,
			insecticide_product = "spinetoram;spirotetramat;thiocyclam",
			insecticide_times = 4L,
			insecticide_dates = ifelse(is_di,
				"2020-12-19;2020-12-26;2021-01-19;2021-01-28",
				"2020-12-04;2020-12-19;2021-01-20;2021-01-29"),
			fertilizer_date = ifelse(is_di, "2020-11-23;2020-12-21", "2020-11-16;2020-12-16")
		)
	}
	# Col 18 and 19 in NI are identical TNTP columns; unique_quiet names col 18 "TNTP...18"
	d2n <- build_lm20(r2n, FALSE, grep("^TNTP", names(r2n))[1])
	d2d <- build_lm20(r2d, TRUE, "TNTP")
	d2 <- rbind(d2n, d2d)
	# plots with plants, but without any plant that had tubers (NPT = 0)
	npt <- num(c(r2n$NPT, r2d$NPT))
	i <- is.na(d2$yield) & (npt == 0) & (d2$plant_density > 0)
	d2$yield[i] <- 0
	d2$tuber_density[i] <- 0
	d2$record_id <- seq_len(nrow(d2)) + max(d1$record_id)

	p2_fem <- ifelse(is.na(chr(ml2$Female_AcceNumb)), chr(ml2$Female_codename), chr(ml2$Female_AcceNumb))
	p2_mal <- ifelse(is.na(chr(ml2$Male_AcceNumb)), chr(ml2$Male_codename), chr(ml2$Male_AcceNumb))
	ped2 <- data.frame(
		variety_code = chr(ml2$Accession_Number),
		female_parent = p2_fem,
		male_parent = p2_mal,
		variety_pedigree = ifelse(!is.na(p2_fem) & !is.na(p2_mal), paste(p2_fem, p2_mal, sep=" x "), NA_character_),
		variety_population = chr(ml2$Population),
		selection_cycle = chr(ml2$Cycle)
	)
	ped2 <- ped2[!duplicated(ped2$variety_code), ]
	d2 <- merge(d2, ped2, by="variety_code", all.x=TRUE, sort=FALSE)
	d2 <- d2[order(d2$record_id), ]

	ctrl_names2 <- c(
		CIP392797.22 = "UNICA",
		CIP388611.22 = "Reiche",
		CIP390478.9 = "Tacna",
		CIP800048 = "Desiree",
		CIP704481 = "Amarilla",
		CIP720043 = "Revolucion",
		CIP384866.5 = "Amarilis-INIA"
	)
	d2$variety <- ifelse(d2$variety_code %in% names(ctrl_names2), unname(ctrl_names2[d2$variety_code]), d2$variety_code)
	d2$treatment <- paste0(d2$variety, "; ", ifelse(d2$drought, "deficit irrigation", "normal irrigation"))
	d2$country <- "Peru"
	# GADM 4.1 for (-12.076289, -76.948417)
	d2$adm1 <- "Lima Province"
	d2$adm2 <- "Lima"
	d2$adm3 <- "La Molina"
	d2$location <- "La Molina"
	d2$latitude <- -12.076289
	d2$longitude <- -76.948417
	d2$elevation <- 244
	d2$geo_from_source <- TRUE
	# Fertilization All Exp and Crop_management disagree about N and P, but not about K
	d2$fertilizer_used <- TRUE
	d2$fertilizer_type <- "AN;DAP;KCl"
	d2$foliar_fertilizer_used <- TRUE
	d2$K_fertilizer <- round(160 / 1.2051, 2)

	# ------------------------------------------------------------------
	# 3. Majes 2022 (Arequipa, Santa Rita de Siguas; Row-Column; NI & DI)
	# ------------------------------------------------------------------
	f3 <- ff[basename(ff) == "01_LTVR_Majes_2022_Cycle 7.xlsx"]
	r3n <- carobiner::read.excel(f3, sheet="Original RN", col_types="text", .name_repair="unique_quiet")
	r3d <- carobiner::read.excel(f3, sheet="Original DI", col_types="text", .name_repair="unique_quiet")
	ml3 <- carobiner::read.excel(f3, sheet="Material list", col_types="text")
	sa3 <- carobiner::read.excel(f3, sheet="Soil_analysis ", col_types="text")
	cr3 <- carobiner::read.excel(f3, sheet="Cronogra NI-DI", col_types="text", .name_repair="minimal")
	w3n_raw <- carobiner::read.excel(f3, sheet="Weather_data_NI", col_types="text")
	w3d_raw <- carobiner::read.excel(f3, sheet="Weather_data_DI", col_types="text")

	# Irrigation dates from Cronogra NI-DI (row 15 = SEQUIA, row 16 = NORMAL)
	cr3_dates <- as.character(as.Date(num(unlist(cr3[1, 3:ncol(cr3)])), origin="1899-12-30"))
	irr_di3 <- cr3_dates[!is.na(chr(unlist(cr3[15, 3:ncol(cr3)])))]
	irr_ni3 <- cr3_dates[!is.na(chr(unlist(cr3[16, 3:ncol(cr3)])))]

	# 6 plants/plot at 0.3 m x 0.9 m = 1.62 m2 (corrects Installation/TTYNA 1.35 m2 fencepost error)
	pa3 <- 6 * 0.3 * 0.9
	build_m22 <- function(r, is_di) {
		grp <- chr(r$Grupo)
		vtype <- ifelse(grp == "Check", "check",
			ifelse(grp == "Var", "variety", "advanced clone"))
		npe <- num(r$NPE)
		out <- data.frame(
			trial_id = "Majes_2022",
			plot_id = paste0("M22_", chr(r$plot)),
			rep = as.integer(num(r$rep)),
			plot_row = as.integer(num(r$row)),
			plot_columns = as.integer(num(r$col)),
			variety_code = chr(r$INSTN),
			variety_alt = chr(r[["Collecting number/Breeder code"]]),
			variety_type = vtype,
			irrigated = TRUE,
			irrigation_method = "drip",
			irrigation_fulfillment = ifelse(is_di, "deficit", "full"),
			irrigation_number = as.integer(if (is_di) length(irr_di3) else length(irr_ni3)),
			irrigation_dates = paste(if (is_di) irr_di3 else irr_ni3, collapse=";"),
			drought = is_di,
			stress = ifelse(is_di, "drought", "none"),
			plot_area = pa3,
			row_spacing = 90,
			plant_spacing = 30,
			seed_density = num(r$NTP) * 10000 / pa3,
			plant_density = npe * 10000 / pa3,
			stem_density = num(r$NSP) * npe * 10000 / pa3,
			tuber_density = num(r$TNTP) * 10000 / pa3,
			tuber_density_marketable = num(r$NMTP) * 10000 / pa3,
			yield = num(r$TTWTP) * 10000 / pa3,
			yield_marketable = num(r$MTWP) * 10000 / pa3,
			yield_moisture = 100 - num(r$AVDM),
			growth_habit = num(r$PGH),
			plant_uniformity = num(r$Plant_Unif),
			plant_vigor = num(r$Plant_Vigor),
			flowering_score = num(r$Flowering),
			flower_color = tolower(chr(r$Flower_color)),
			senescence_score = num(r$SE),
			stolon_length_score = num(r[["Long Stolon"]]),
			tuber_appearance = num(r$Tuber_Apper),
			tuber_uniformity = num(r$Tub_Unif),
			tuber_size_score = num(r$Tub_Size),
			tuber_cracking = num(r$CK),
			secondary_growth = num(r$SG),
			tuber_sprouting = num(r$Sprout),
			tuber_knobbiness = num(r$KN)
		)
		if (is_di) {
			gmat <- cbind(
				num(r[["Azucares Basal (mg/dL)"]]),
				num(r[["Azucares Centro (mg/dL)"]]),
				num(r[["azucares Apical (mg/dL)"]])
			)
			has_g <- rowSums(!is.na(gmat)) > 0
			out$tuber_glucose <- NA_real_
			out$tuber_glucose[has_g] <- rowMeans(gmat[has_g, , drop=FALSE], na.rm=TRUE)
		} else {
			out$tuber_glucose <- NA_real_
		}
		out
	}
	d3n <- build_m22(r3n, FALSE)
	d3d <- build_m22(r3d, TRUE)
	# 8 kg of discarded tubers, but the number of discarded tubers is 0
	i <- chr(r3n$plot) == "2631"
	d3n$yield[i] <- (num(r3n$MTWP[i]) + num(r3n$NoMTWP[i])) * 10000 / pa3
	d3 <- rbind(d3n, d3d)
	d3$record_id <- seq_len(nrow(d3)) + max(d2$record_id)

	# Majes 2022 chipping color evaluations (NI cold storage 3d/21d ambient + DI) -> long table
	cc_3d <- num(r3n[["CHIP COLOR_60 días en 4 °C_3 días Temp. Ambiente_Rep 4"]])
	cc_21d <- num(r3n[["CHIP COLOR_60 días en 4 °C_21 días Temp. Ambiente_Rep 4"]])
	cc_di <- num(r3d$CHIP_COLOR)
	rid_3n <- d3$record_id[seq_len(nrow(d3n))]
	rid_3d <- d3$record_id[seq_len(nrow(d3d)) + nrow(d3n)]
	dl3 <- rbind(
		data.frame(record_id = rid_3n, order = 1L, timing = "60d at 4C + 3d ambient", chipping_color = cc_3d),
		data.frame(record_id = rid_3n, order = 2L, timing = "60d at 4C + 21d ambient", chipping_color = cc_21d),
		data.frame(record_id = rid_3d, order = 1L, timing = NA_character_, chipping_color = cc_di)
	)
	dl3 <- dl3[!is.na(dl3$chipping_color), ]

	p3_fem <- ifelse(is.na(chr(ml3$Female_AcceNumb)), chr(ml3$Female_codename), chr(ml3$Female_AcceNumb))
	p3_mal <- ifelse(is.na(chr(ml3$Male_AcceNumb)), chr(ml3$Male_codename), chr(ml3$Male_AcceNumb))
	vname3 <- chr(ml3$Accesion_Name)
	vname3[vname3 == "INIA 309;SERRANITA"] <- "Serranita"
	ped3 <- data.frame(
		variety_code = chr(ml3$Accession_Number),
		variety_name = vname3,
		female_parent = p3_fem,
		male_parent = p3_mal,
		variety_pedigree = ifelse(!is.na(p3_fem) & !is.na(p3_mal), paste(p3_fem, p3_mal, sep=" x "), NA_character_),
		variety_population = chr(ml3$Population),
		selection_cycle = chr(ml3$Cycle)
	)
	ped3 <- ped3[!duplicated(ped3$variety_code), ]
	d3 <- merge(d3, ped3, by="variety_code", all.x=TRUE, sort=FALSE)
	d3$variety <- ifelse(!is.na(d3$variety_name), d3$variety_name, d3$variety_code)
	d3$variety_name <- NULL
	d3$treatment <- paste0(d3$variety, "; ", ifelse(d3$drought, "deficit irrigation", "normal irrigation"))

	# Soil analysis: Date 1..4 correspond to Muestra R1..R4-LTVR (rep 1..4; Compost100_PS omitted)
	s3 <- read_soil_block(sa3, c("Date 1", "Date 2", "Date 3", "Date 4"))
	s3$rep <- 1:4
	d3 <- merge(d3, s3, by="rep", all.x=TRUE, sort=FALSE)
	d3 <- d3[order(d3$record_id), ]

	d3$country <- "Peru"
	# GADM 4.1 for (-16.5071667, -72.08152778)
	d3$adm1 <- "Arequipa"
	d3$adm2 <- "Arequipa"
	d3$adm3 <- "Santa Rita de Siguas"
	d3$location <- "Santa Rita de Siguas"
	d3$latitude <- -16.507167
	d3$longitude <- -72.081528
	d3$elevation <- 1261
	d3$geo_from_source <- TRUE
	d3$planting_date <- "2022-12-05"
	d3$harvest_date <- "2023-02-27"
	# Nominal 180-180-160 kg/ha N-P2O5-K2O from Fertilizacion / Crop_management
	d3$fertilizer_used <- TRUE
	d3$fertilizer_type <- "AN;DAP;SOP"
	d3$fertilizer_date <- "2022-12-05;2023-01-09"
	d3$foliar_fertilizer_used <- TRUE
	d3$N_fertilizer <- 180
	d3$P_fertilizer <- round(180 / 2.29, 2)
	d3$K_fertilizer <- round(160 / 1.2051, 2)
	d3$herbicide_used <- TRUE
	d3$herbicide_product <- "metribuzin"
	d3$herbicide_times <- 1L
	d3$herbicide_dates <- "2022-12-12"
	d3$insecticide_used <- TRUE
	d3$insecticide_product <- "abamectin;acetamiprid;alpha-cypermethrin;chlorpyrifos;deltamethrin;emamectin benzoate;fipronil;imidacloprid;lambda-cyhalothrin;lufenuron;methomyl;permethrin;profenofos"
	d3$insecticide_times <- 8L
	d3$insecticide_dates <- "2022-12-23;2023-01-04;2023-01-10;2023-01-17;2023-01-23;2023-01-28;2023-02-04;2023-02-14"
	d3$fungicide_used <- TRUE
	d3$fungicide_product <- "benomyl;dimethomorph;fluopicolide;mancozeb;metalaxyl;propamocarb;tebuconazole"
	d3$fungicide_times <- 7L
	d3$fungicide_dates <- "2023-01-04;2023-01-10;2023-01-17;2023-01-23;2023-01-28;2023-02-04;2023-02-14"
	d3$nematicide_used <- TRUE
	d3$nematicide_product <- "cadusafos"

	# Majes 2022 30-min HOBO weather (NI & DI loggers) -> hourly
	# RAIN is in inches (0.008 in tips = 0.2032 mm); wind/gust in km/h -> m/s; NI anemometer stuck at 0
	prep_w3 <- function(w, sid, wind_ok) {
		dewp_col <- grep("^Pt roc", names(w), value=TRUE)[1]
		data.frame(
			station_id = sid,
			country = "Peru",
			location = "Santa Rita de Siguas",
			latitude = -16.507167,
			longitude = -72.081528,
			date = as.character(as.Date(num(w$DATE), origin="1899-12-30")),
			time = excel_hhmm(num(w$HOUR)),
			prec = num(w$RAIN) * 25.4,
			temp = num(w$TEMP),
			tmin = num(w$TEMP),
			tmax = num(w$TEMP),
			rhum = num(w$RHMEAN),
			dewp = num(w[[dewp_col]]),
			wspd = if (wind_ok) num(w$WINDS_Speed) / 3.6 else NA_real_,
			wgst = if (wind_ok) num(w[["GUST Speed"]]) / 3.6 else NA_real_,
			wdir = num(w[["WINDS DIRECTION"]])
		)
	}
	w3n <- agg_hourly(prep_w3(w3n_raw, "Santa_Rita_2022_NI", FALSE))
	w3d <- agg_hourly(prep_w3(w3d_raw, "Santa_Rita_2022_DI", TRUE))

	# ------------------------------------------------------------------
	# Combine trials, long table, and hourly weather
	# ------------------------------------------------------------------
	d <- carobiner::bindr(d1, d2, d3)
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$variety_traits <- ifelse(d$variety_type == "check", "check", NA)
	d$variety_type[d$variety_type == "check"] <- NA
	d <- d[order(d$record_id), ]
	rownames(d) <- NULL

	dlong <- carobiner::bindr(dl1, dl3)
	dlong <- dlong[order(dlong$record_id, dlong$order), ]
	rownames(dlong) <- NULL

	wth <- rbind(w1, w3n, w3d)
	rownames(wth) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues = issues, notes = notes)
}
