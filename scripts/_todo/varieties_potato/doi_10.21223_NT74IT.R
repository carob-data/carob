# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# water_regime_: NI (normal irrigation) or REC (water deficit with recovery).
# drone_ndvi_: drone-measured normalized difference vegetation index (0-1).
# Metabolite columns (names ending in underscore, from Data S2): NMR signal intensities (unit not stated).

carob_script <- function(path) {

"
Replication Data for: Morphological and metabolic profiling of a tropical‐adapted potato association panel subjected to water recovery treatment reveals new insights into plant vigor

All 258 genotypes of the potato association panel were grown in a field trial in 2017 in Ica, Peru. The field trial was performed with triplicates in an augmented block design, with (i) control conditions (NI) and (ii) water-deficit conditions with recovery (REC), as  described in the handbook for evaluation and data management of potato clones.  All potato genotypes were profiled for 45 morphological traits and 42 central metabolites via nuclear magnetic resonance.
"

	issues <- "
	No exact planting/harvest dates (year 2017 only), fertilizer rates, or field coordinates (Ica gazetteer used, geo_from_source = FALSE).
	Data S2 metabolite rows have NA for yield because they cannot be joined 1:1 to Data S1 plots.
	Some HI_DW values exceed 100% (up to 222.2%) in Data S1; left as recorded.
	"

	notes <- "
	TTYA (t/ha) is converted to kg/ha; Data S2 genotype codes replace \"_\" with \".\" to match Data S1 INSTN codes (all 222 genotypes align).
	Data S2 NMR metabolite samples lack plot IDs and have multiple replicates per genotype x treatment, so they are stacked with Data S1 plot records via bindr().
	Repeated in-season evaluations (EV1: 41-45 DAP, EV2: 63-67 DAP, EV3: 84-88 DAP) of plant height, stem diameter (mm -> cm), SPAD, canopy reflectance NDVI, drone NDVI, and canopy cover (%) are stored in long linked via record_id.
	Not processed: Data S1: per-plot/per-plant weights and counts (TTWP, TTWPL, TNTP, TNTPL, TAFW, TADW, APFW, APDW, TFW, TDW, NPH, ATW, SNPP) with no stated plot area, derived slopes (*_Slp), HI_FW, APDMC, TTYNA, Plant_vigor, Plant_Unif.
	Not processed: Data S3 (SNP markers), Data S4 (fumarate-associated genes), and Data S6 (trait glossary).
	"

	uri <- "doi:10.21223/NT74IT"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; PUCP",
		publication = NA,
		project = NA,
		design = "augmented block",
		data_type = "experiment",
		treatment_vars = "variety;water_regime_",
		response_vars = "yield;yield_moisture;harvest_index;plant_height;stem_diameter;SPAD;NDVI;ground_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	slug <- function(x) {
		x <- gsub("\u03b1", "alpha_", x)
		x <- gsub("\u03b2", "beta_", x)
		x <- gsub("[^A-Za-z0-9]+", "_", x)
		x <- gsub("_+", "_", x)
		x <- gsub("^_+|_+$", "", x)
		x <- tolower(x)
		x[!nzchar(x)] <- "metabolite"
		make.unique(paste0(x, "_"), sep="")
	}

	f1 <- ff[basename(ff) == "Data S1. Morphological trait profiles_tpj14892-sup-0007-datas1.xlsx"]
	f2 <- ff[basename(ff) == "Data S2. Metabolite profiles_tpj14892-sup-0008-datas2.xlsx"]
	f5 <- ff[basename(ff) == "Data S5. Potato association panel._tpj14892-sup-0011-datas5.xlsx"]
	r1 <- carobiner::read.excel(f1, na=c("", "NA", "#VALUE!"))
	r2 <- carobiner::read.excel(f2, na=c("", "NA"))
	r3 <- carobiner::read.excel(f5, na=c("", "NA"))

	d1 <- data.frame(
		record_id = seq_len(nrow(r1)),
		plot_id = chr(r1$PLOT),
		variety = chr(r1$INSTN),
		water_regime_ = chr(r1$Treatment),
		yield = as.numeric(r1$TTYA) * 1000,
		yield_moisture = 100 - as.numeric(r1$TDMC),
		harvest_index = as.numeric(r1$HI_DW)
	)
	ped <- data.frame(
		variety = chr(r3[["CIP.code"]]),
		female_parent = chr(r3[["female.parent"]]),
		male_parent = chr(r3[["male.parent"]])
	)
	ped <- ped[!is.na(ped$variety) & !duplicated(ped$variety), ]
	d1 <- merge(d1, ped, by="variety", all.x=TRUE, sort=FALSE)

	# Repeated in-season evaluations (EV1..EV3) into long table
	ev_timings <- c("41-45 DAP", "63-67 DAP", "84-88 DAP")
	lparts <- lapply(1:3, function(k) {
		suf <- paste0("_EV", k)
		data.frame(
			record_id = seq_len(nrow(r1)),
			order = as.integer(k),
			timing = ev_timings[k],
			plant_height = as.numeric(r1[[paste0("PLAHE", suf)]]),
			# Vernier caliper stem diameter (5-15 mm) converted to cm
			stem_diameter = as.numeric(r1[[paste0("SD", suf)]]) / 10,
			SPAD = as.numeric(r1[[paste0("ChISPAD", suf)]]),
			NDVI = as.numeric(r1[[paste0("CR_NDVI", suf)]]),
			drone_ndvi_ = as.numeric(r1[[paste0("Drone_NDVI", suf)]]),
			ground_cover = as.numeric(r1[[paste0("CC", suf)]])
		)
	})
	dlong <- do.call(rbind, lparts)
	mcols <- c("plant_height", "stem_diameter", "SPAD", "NDVI", "drone_ndvi_", "ground_cover")
	dlong <- dlong[rowSums(!is.na(dlong[, mcols])) > 0, ]

	mets <- setdiff(names(r2), c("Genotype", "Treatment"))
	d2 <- data.frame(
		record_id = seq_len(nrow(r2)) + nrow(r1),
		plot_id = paste0("met_", seq_len(nrow(r2))),
		variety = gsub("_", ".", chr(r2$Genotype), fixed=TRUE),
		water_regime_ = chr(r2$Treatment)
	)
	for (k in mets) d2[[slug(k)]] <- as.numeric(r2[[k]])
	d2 <- merge(d2, ped, by="variety", all.x=TRUE, sort=FALSE)

	d <- carobiner::bindr(d1, d2)
	d <- d[!is.na(d$variety) & nzchar(d$variety), ]
	dlong <- dlong[dlong$record_id %in% d$record_id, ]
	d$water_regime_[is.na(d$water_regime_) | !nzchar(d$water_regime_)] <- "not recorded"
	d$treatment <- paste(d$variety, d$water_regime_)
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$irrigated <- TRUE
	d$planting_date <- "2017"
	d$country <- "Peru"
	d$adm1 <- "Ica"
	d$location <- "Ica"
	# Ica, Peru gazetteer coordinates
	d$latitude <- -14.0678
	d$longitude <- -75.7286
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 10000
	d$geo_source <- "gazetteer"
	d$trial_id <- "Ica_2017"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
