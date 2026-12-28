# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# qtl: drought-yield QTLs (qDTY) that were introgressed, separated by ";"
# generation: breeding generation of the line, e.g. BC3F5, "donor" or "recurrent parent"
# soil_water_tension_se: standard error of soil_water_tension (kPa)


carob_script <- function(path) {

"
qDTY introgression to improve the drought tolerance of Taiwanese japonica rice variety Tainan 11

Whereas many indica and rainfed rice-growing regions have historically been considered drought-prone, lowland japonica growing regions have typically not been considered to be affected by drought. However, the increasing incidence of drought in japonica rice-growing regions necessitates breeding for future climate scenarios. Several major-effect drought tolerance yield QTLs (qDTYs) have been introgressed into indica backgrounds, but further improvement of japonica varieties is now needed. In this study, we introgressed seven qDTYs and their combinations through crossing four qDTY donor lines with the Taiwanese japonica variety Tainan 11 (TN 11). BC3F6 - BC3F8 progeny were evaluated in agronomic trials under drought. Although no single group of introgression lines with the same qDTY stood out as best performing, we observed that the higher yield under drought appeared to correspond with earlier time to flowering. Selected lines for yield under drought showed similar height and grain type to TN 11. We identified three lines that could be evaluated for deployment in Taiwan or as pre-breeding material for developing other drought tolerant japonica varieties.
"

issues <- "
	TARI trials: column Trait (drought) may be the breeding trait or the water treatment; stress is therefore NA.
	In the TARI trials Tainan 11 has Trait n.a. and yields more than the lines in each season.
	TARI crosses with IR 91648-B-89-B-82 to -90 are probably a fill error for -81; kept as in the data.
	2018DS (Expt 10): the design sheet says 4 replicates, the data have 3.
	2019DS (Expt 8) is called upland, but it was transplanted and drained.
"

notes <- "
	Yield trials of Tainan 11 with drought-yield QTLs: IRRI 2015WS to 2019DS, and TARI (Taiwan) 2017 to 2019.
	QTL names are given in one format in all files; Excel changed 4.1 to 4.0999999999999996 in one file.
	2018DS plot 114: moisture of 126% is a typing error for 12.6%; the yield is recalculated.
	Zero and very low yields under drought are kept.
	Tensiometer readings are treatment means, linked to the drought trials with trial_id.
	The paper is not open access; only its abstract was used.
	Missing: fertilizer, exact dates of the IRRI trials before 2018, dates and management of TARI.
	NOT PROCESSED: soil moisture probe, gas exchange, plant height per hill, 20 tiller means without replicates.
"

	uri <- "doi:10.7910/DVN/JQDVVN"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI;TARI-TW",
		publication = "doi:10.1080/15427528.2025.2515047",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "DTFYieldMeans05162024.csv"]
	f2 <- ff[basename(ff) == "10_Taiwan lines-Data 2018DS.xlsx"]
	f3 <- ff[basename(ff) == "8_Taiwanese Lines_ AliceB.xlsx"]
	f4 <- ff[basename(ff) == "TARI Tn11 with IR designations replicated.csv"]
	f5 <- ff[basename(ff) == "Exp 10 tensiom.csv"]
	f6 <- ff[basename(ff) == "Exp 8 tensio.csv"]

	r1 <- read.csv(f1, check.names=FALSE, na.strings=c("", "no data"))
	r2 <- carobiner::read.excel(f2, sheet="Harvest", skip=1)
	r2b <- carobiner::read.excel(f2, sheet="DTF & Ht", skip=1)
	r3 <- carobiner::read.excel(f3, sheet="Harvest")
	r4 <- read.csv(f4, check.names=FALSE, na.strings=c("", "n.a."))
	r5 <- read.csv(f5, check.names=FALSE)
	r6 <- read.csv(f6, check.names=FALSE)

	## IRRI 2015WS-2017DS, two replicates in columns
	d1 <- data.frame(
		trial_id = r1$Expt,
		season = ifelse(grepl("DS", r1$Season), "dry", "wet"),
		planting_date = paste0("20", substr(r1$Season, 3, 4)),
		variety_pedigree = r1$Cross,
		generation = r1$Generation,
		variety_code = r1[["Entry code"]],
		variety = trimws(r1$DESIGNATION),
		qtl = r1$QTL,
		treatment = r1$Treatment,
		rep = rep(1:2, each=nrow(r1)),
		flowering_days = c(r1[["DTF Rep 1"]], r1[["DTF Rep 2"]]),
		yield = c(r1[["YieldKgHa Rep 1"]], r1[["YieldKgHa Rep 2"]]),
		plant_height = c(r1[["Height Rep 1"]], r1[["Height Rep 2"]]),
		tiller_number = c(r1[["TN Rep 1"]], r1[["TN Rep 2"]]),
		country = "Philippines"
	)

	## IRRI Expt 10, 2018DS
	d2 <- data.frame(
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
		country = "Philippines"
	)
	# plot 114 has 126% moisture; 12.6% gives g per plot (1.5 m2) at 14% moisture
	i <- which(r2[["MC%"]] > 100)
	d2$yield[i] <- r2$GY[i] * (100 - 12.6) / 86 / 1.5 * 10

	d2b <- data.frame(
		plot_id = as.character(r2b$Plot),
		flowering_days = r2b[["DTF*"]],
		plant_height = r2b[["Ave ht"]]
	)
	d2b <- d2b[!is.na(r2b[["Ent#"]]), ]
	d2 <- merge(d2, d2b, by="plot_id", all.x=TRUE)

	## IRRI Expt 8, 2019DS
	d3 <- data.frame(
		trial_id = paste0("2019DS_Expt8_", r3$Trt),
		season = "dry",
		planting_date = "2018-12-11",
		transplanting_date = "2018-12-28",
		harvest_date = as.character(as.Date(r3[["date harvest"]])),
		variety_code = r3[["Ent#"]],
		variety = trimws(r3$Genotype),
		qtl = as.character(r3$QTL),
		treatment = r3$Trt,
		rep = as.integer(r3$Rep),
		plot_id = as.character(r3$Plot),
		flowering_days = r3$DTF,
		plant_height = r3[["Ave ht"]],
		yield = r3$GY * 10,
		dmy_residue = r3$Biomass * 10,
		harvest_index = r3$HI * 100,
		country = "Philippines"
	)

	## TARI, Taiwan
	d4 <- data.frame(
		trial_id = paste0("TARI_", r4$Season),
		season = ifelse(grepl("-II$", r4$Season), "second", "first"),
		planting_date = substr(r4$Season, 1, 4),
		variety_pedigree = r4[["Cross conbination"]],
		variety_code = r4[["No. IRRI"]],
		variety = trimws(r4[["IR designation"]]),
		qtl = r4$QTL,
		rep = r4$Rep,
		yield = r4[["Yield\n(g/m2)"]] * 10,
		country = "Taiwan"
	)

	d <- carobiner::bindr(d1, d2, d3, d4)

	d$qtl <- gsub("4.0999999999999996", "4.1", d$qtl, fixed=TRUE)
	d$qtl <- gsub("qDTY|donor| ", "", d$qtl)
	d$qtl <- gsub("partial2.1", "2.1 (partial)", d$qtl)
	d$qtl <- gsub(",", ";", d$qtl)
	d$qtl[d$qtl %in% c("Tn11", "TN11", "0")] <- "none"
	d$variety <- trimws(gsub(" *Donor| *\\(Rec. Parent\\)", "", d$variety))
	d$variety[d$variety %in% c("TN 11", "TN11", "Tn11", "Tn 11")] <- "Tainan 11"
	d$generation[grepl("donor", d$generation, ignore.case=TRUE)] <- "donor"
	d$generation[d$generation == "RP"] <- "recurrent parent"
	d$variety_pedigree[grepl("^(donor|TN 11|Tainan 11$)", d$variety_pedigree)] <- NA

	d$stress <- ifelse(d$treatment %in% c("S", "RSDS (ROS)"), "drought",
		ifelse(d$treatment %in% c("WW", "W"), "none", NA))
	d$planting_method <- ifelse(is.na(d$transplanting_date), NA, "transplanting")

	geo <- data.frame(
		country = c("Philippines", "Taiwan"),
		adm1 = c("Laguna", "Taichung"),
		location = c("IRRI, Los Banos", "TARI, Wufeng"),
		latitude = c(14.1675, 24.0315),
		longitude = c(121.2536, 120.6950)
	)
	d <- merge(d, geo, by="country", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE

	## tensiometer readings (kPa) in the drought treatments
	x1 <- data.frame(
		trial_id = "2018DS_Expt10_S",
		DAP = as.integer(r5$DAS),
		soil_water_tension = as.numeric(r5[["Ave Tensio"]]),
		soil_water_tension_se = as.numeric(r5$SE)
	)
	x2 <- data.frame(
		trial_id = "2019DS_Expt8_S",
		DAP = as.integer(r6$DAS),
		soil_water_tension = as.numeric(r6[["Ave Tensio"]]),
		soil_water_tension_se = as.numeric(r6$SE)
	)
	# one row is repeated in Expt 10
	dlong <- unique(rbind(x1, x2))

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
