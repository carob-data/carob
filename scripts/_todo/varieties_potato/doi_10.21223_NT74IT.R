# R script for "carob"
# license: GPL (>=3)

## NOTES
# TTYA (t/ha) is converted to kg/ha; Data S2 genotype codes replace "_" with "." to match Data S1 INSTN codes (all 222 genotypes align).
# Data S2 NMR metabolite samples lack plot IDs and have multiple replicates per genotype x treatment, so they are stacked with Data S1 plot records via bindr().

## ISSUES
# No exact planting/harvest dates (year 2017 only), fertilizer rates, or field coordinates (Ica gazetteer used).
# Data S2 metabolite rows have NA for yield because they cannot be joined 1:1 to Data S1 plots.

## NEW
# water_regime_: NI (normal irrigation) or REC (water deficit with recovery).
# ttwp_: total tuber weight per plot (unit not stated in glossary).
# Metabolite columns (names ending in underscore, from Data S2): NMR signal intensities (unit not stated).

## NOT PROCESSED
# Data S1: repeated canopy cover, plant height, stem diameter, SPAD, NDVI evaluations (recorded over 5-day DAP ranges) and derived slopes/counts.
# Data S3 (SNP markers), Data S4 (fumarate-associated genes), and Data S6 (trait glossary).


carob_script <- function(path) {

"
Replication Data for: Morphological and metabolic profiling of a tropical‐adapted potato association panel subjected to water recovery treatment reveals new insights into plant vigor

All 258 genotypes of the potato association panel were grown in a field trial in 2017 in Ica, Peru. The field trial was performed with triplicates in an augmented block design, with (i) control conditions (NI) and (ii) water-deficit conditions with recovery (REC), as  described in the handbook for evaluation and data management of potato clones.  All potato genotypes were profiled for 45 morphological traits and 42 central metabolites via nuclear magnetic resonance.
"

	uri <- "doi:10.21223/NT74IT"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "augmented block",
		data_type = "experiment",
		treatment_vars = "variety;water_regime_",
		response_vars = "yield;yield_moisture",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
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
	r1 <- carobiner::read.excel(f1, na=c("", "NA"))
	r2 <- carobiner::read.excel(f2, na=c("", "NA"))
	r3 <- carobiner::read.excel(f5, na=c("", "NA"))

	d1 <- data.frame(
		plot_id = chr(r1$PLOT),
		variety = chr(r1$INSTN),
		water_regime_ = chr(r1$Treatment),
		yield = as.numeric(r1$TTYA) * 1000,
		yield_moisture = 100 - as.numeric(r1$TDMC),
		ttwp_ = as.numeric(r1$TTWP)
	)
	ped <- data.frame(
		variety = chr(r3[["CIP.code"]]),
		female_parent = chr(r3[["female.parent"]]),
		male_parent = chr(r3[["male.parent"]])
	)
	ped <- ped[!is.na(ped$variety) & !duplicated(ped$variety), ]
	d1 <- merge(d1, ped, by="variety", all.x=TRUE)

	mets <- setdiff(names(r2), c("Genotype", "Treatment"))
	d2 <- data.frame(
		plot_id = paste0("met_", seq_len(nrow(r2))),
		variety = gsub("_", ".", chr(r2$Genotype), fixed=TRUE),
		water_regime_ = chr(r2$Treatment)
	)
	for (k in mets) d2[[slug(k)]] <- as.numeric(r2[[k]])
	d2 <- merge(d2, ped, by="variety", all.x=TRUE)

	d <- carobiner::bindr(d1, d2)
	d <- d[!is.na(d$variety) & nzchar(d$variety), ]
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
	d$trial_id <- "Ica_2017"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d)
}
