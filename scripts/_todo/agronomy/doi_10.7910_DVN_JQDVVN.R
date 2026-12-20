# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# qtl: qDTY QTL(s) introgressed in the line (e.g. "1.1, 2.1, 3.1")
# generation: breeding generation (e.g. BC3F5), Donor, or RP (recurrent parent)
# parental_combination: cross group code (A-D) from IRRI CSV file
# soil_water_tension_se: standard error of mean soil water tension in long table (kPa)


carob_script <- function(path) {

"
qDTY introgression to improve the drought tolerance of Taiwanese japonica rice variety Tainan 11

Whereas many indica and rainfed rice-growing regions have historically been considered drought-prone, lowland japonica growing regions have typically not been considered to be affected by drought. However, the increasing incidence of drought in japonica rice-growing regions necessitates breeding for future climate scenarios. Several major-effect drought tolerance yield QTLs (qDTYs) have been introgressed into indica backgrounds, but further improvement of japonica varieties is now needed. In this study, we introgressed seven qDTYs and their combinations through crossing four qDTY donor lines with the Taiwanese japonica variety Tainan 11 (TN 11). BC3F6 - BC3F8 progeny were evaluated in agronomic trials under drought. Although no single group of introgression lines with the same qDTY stood out as best performing, we observed that the higher yield under drought appeared to correspond with earlier time to flowering. Selected lines for yield under drought showed similar height and grain type to TN 11. We identified three lines that could be evaluated for deployment in Taiwan or as pre-breeding material for developing other drought tolerant japonica varieties.
"

	issues <- "
	Expt 10 plot 114 has 126% MC giving negative yield (-42.7 kg/ha); kept as recorded.
	TARI cross names \"-82\" to \"-90\" look like spreadsheet auto-increment errors of \"-81\" (kept); drought management undocumented.
	Expt 10 Description says 4 reps but data have 3; Expt 8 is labeled \"Upland\" though transplanted and drained.
"

	notes <- "
	Tainan 11 qDTY introgression trials combined from IRRI 2015WS-2017DS CSV, IRRI Expt 10 (2018DS), IRRI Expt 8 (2019DS), and TARI Taiwan (2017-2019).
	Yields g/m2 x 10 -> kg/ha (14% MC); tensiometer readings for Expt 10 and Expt 8 drought plots stored in long.
	Excel float artifact \"4.0999999999999996\" in Expt 8 QTL column repaired to \"4.1\"; genotype name variants across files not harmonized.
	Georeferenced to IRRI Los Banos (14.1675, 121.2536) and TARI Wufeng, Taichung (24.0315, 120.6950) (geo_from_source = FALSE).
	Taiwan Agricultural Research Institute omitted from data_organization (terminag \"TARI\" is Tanzania).
	Missing: Fertilizer rates, and exact planting dates for IRRI CSV and TARI trials, not reported.
	Not processed: Diviner soil moisture, Licor gas exchange, per-hill heights, summary sheets (\"Computation\", \"DRI\"), 20 Mean TN without per-rep TN, TARI \"selected\"/\"order\".
"

	uri <- "doi:10.7910/DVN/JQDVVN"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI; TARI-TW",
		publication = "doi:10.1080/15427528.2025.2515047",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

## 1. IRRI 2015WS-2017DS, two reps in columns
	f1 <- ff[basename(ff) == "DTFYieldMeans05162024.csv"]
	r1 <- read.csv(f1, check.names=FALSE, na.strings=c("", "no data"))

	d1 <- lapply(1:2, function(i) {
		data.frame(
			trial_id = r1$Expt,
			season = ifelse(grepl("DS", r1$Season), "dry", "wet"),
			planting_date = paste0("20", substr(r1$Season, 3, 4)),
			parental_combination = r1[["Parental combination"]],
			variety_pedigree = r1$Cross,
			generation = r1$Generation,
			variety_code = r1[["Entry code"]],
			variety = trimws(r1$DESIGNATION),
			qtl = trimws(r1$QTL),
			treatment = r1$Treatment,
			rep = i,
			flowering_days = r1[[paste("DTF Rep", i)]],
			yield = as.numeric(r1[[paste("YieldKgHa Rep", i)]]),
			plant_height = r1[[paste("Height Rep", i)]],
			tiller_number = r1[[paste("TN Rep", i)]],
			location = "IRRI, Los Banos",
			country = "Philippines"
		)
	})
	d1 <- do.call(rbind, d1)

## 2. IRRI Expt 10, 2018DS
	f2 <- ff[basename(ff) == "10_Taiwan lines-Data 2018DS.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet="Harvest", skip=1)
	r5 <- carobiner::read.excel(f2, sheet="DTF & Ht", skip=1)
	r5 <- r5[!is.na(r5[["Ent#"]]), ]
	r5 <- data.frame(Plot=as.numeric(r5$Plot), flowering_days=r5[["DTF*"]], plant_height=r5[["Ave ht"]])

	d2 <- data.frame(
		Plot = r2$Plot,
		trial_id = paste0("2018DS_Expt10_", r2$Trt),
		season = "dry",
		planting_date = "2017-12-21",
		transplanting_date = "2018-01-14",
		variety_code = r2[["Ent#"]],
		variety = trimws(r2$Genotype),
		treatment = r2$Trt,
		rep = as.integer(r2$Rep),
		plot_id = as.character(r2$Plot),
		yield = r2$GY14,
		location = "IRRI, Los Banos",
		country = "Philippines"
	)
	d2 <- merge(d2, r5, by="Plot", all.x=TRUE)
	d2$Plot <- NULL

## 3. IRRI Expt 8, 2019DS
	f3 <- ff[basename(ff) == "8_Taiwanese Lines_ AliceB.xlsx"]
	r3 <- carobiner::read.excel(f3, sheet="Harvest")

	qtl3 <- trimws(as.character(r3$QTL))
	# Repair IEEE-754 float artifact from Excel numeric storage of 4.1
	qtl3[qtl3 == "4.0999999999999996"] <- "4.1"

	d3 <- data.frame(
		trial_id = paste0("2019DS_Expt8_", r3$Trt),
		season = "dry",
		planting_date = "2018-12-11",
		transplanting_date = "2018-12-28",
		harvest_date = as.character(as.Date(r3[["date harvest"]])),
		variety_code = r3[["Ent#"]],
		variety = trimws(r3$Genotype),
		qtl = qtl3,
		treatment = r3$Trt,
		rep = as.integer(r3$Rep),
		plot_id = as.character(r3$Plot),
		flowering_days = r3$DTF,
		plant_height = r3[["Ave ht"]],
		yield = r3$GY * 10,
		dmy_residue = r3$Biomass * 10,
		harvest_index = r3$HI * 100,
		location = "IRRI, Los Banos",
		country = "Philippines"
	)

## 4. TARI, Taiwan
	f4 <- ff[basename(ff) == "TARI Tn11 with IR designations replicated.csv"]
	r4 <- read.csv(f4, check.names=FALSE)

	d4 <- data.frame(
		trial_id = paste0("TARI_", r4$Season),
		season = ifelse(grepl("-II$", r4$Season), "second", "first"),
		planting_date = substr(r4$Season, 1, 4),
		variety_pedigree = r4[["Cross conbination"]],
		variety_code = r4[["No. IRRI"]],
		variety = trimws(r4[["IR designation"]]),
		qtl = trimws(r4$QTL),
		treatment = tolower(r4$Trait),
		rep = r4$Rep,
		yield = r4[["Yield\n(g/m2)"]] * 10,
		country = "Taiwan"
	)
	d4$variety_code[d4$variety_code == "n.a."] <- NA
	d4$qtl[d4$qtl == "TN 11"] <- NA
	# Trait is "n.a." for the recurrent parent Tainan 11; all TARI trials appear to be drought trials
	d4$treatment[d4$treatment == "n.a."] <- NA

	d <- carobiner::bindr(d1, d2, d3, d4)

	d$stress <- ifelse(d$treatment %in% c("S", "RSDS (ROS)", "drought"), "drought",
		ifelse(d$treatment %in% c("WW", "W"), "none", NA))
	d$adm1 <- ifelse(d$country == "Philippines", "Laguna", "Taichung")
	d$location[d$country == "Taiwan"] <- "TARI, Wufeng"
	d$latitude <- ifelse(d$country == "Philippines", 14.1675, 24.0315)
	d$longitude <- ifelse(d$country == "Philippines", 121.2536, 120.6950)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$planting_method <- ifelse(d$country == "Philippines" & !is.na(d$transplanting_date), "transplanting", NA)

	# Tensiometer readings (kPa) for drought-stressed plots in Expt 10 (2018DS) and Expt 8 (2019DS)
	rt10 <- read.csv(ff[basename(ff) == "Exp 10 tensiom.csv"], check.names=FALSE)
	rt8 <- read.csv(ff[basename(ff) == "Exp 8 tensio.csv"], check.names=FALSE)
	dlong <- rbind(
		data.frame(
			trial_id = "2018DS_Expt10_S",
			DAP = as.integer(rt10$DAS),
			soil_water_tension = as.numeric(rt10[["Ave Tensio"]]),
			soil_water_tension_se = as.numeric(rt10$SE)
		),
		data.frame(
			trial_id = "2019DS_Expt8_S",
			DAP = as.integer(rt8$DAS),
			soil_water_tension = as.numeric(rt8[["Ave Tensio"]]),
			soil_water_tension_se = as.numeric(rt8$SE)
		)
	)
	dlong <- unique(dlong)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
