# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# water_regime: water treatment, "normal irrigation" (kept near field capacity) or "drought" (soil water kept at -0.4 MPa from flower bud stage).
# NDVI_drone: NDVI measured with a drone (0 to 1).
# metabolite: name of a metabolite in the tubers.
# metabolite_content: content of the metabolite in the tubers (umol/g dry weight).

carob_script <- function(path) {

"
Replication Data for: Morphological and metabolic profiling of a tropical‐adapted potato association panel subjected to water recovery treatment reveals new insights into plant vigor

All 258 genotypes of the potato association panel were grown in a field trial in 2017 in Ica, Peru. The field trial was performed with triplicates in an augmented block design, with (i) control conditions (NI) and (ii) water-deficit conditions with recovery (REC), as  described in the handbook for evaluation and data management of potato clones.  All potato genotypes were profiled for 45 morphological traits and 42 central metabolites via nuclear magnetic resonance.
"

issues <- "
	The coordinates are those of the town of Ica; the exact field location, planting and harvest dates, and fertilizer rates are not given.
	Metabolites of the six check varieties (12 plots per treatment) cannot be linked to a plot.
	HI_DW (up to 222%) is tuber over aerial dry weight, mostly of samples, so not a harvest index.
"

notes <- "
	The plot area (2.7 m2, 10 plants) is derived from the plot weights and the yield per ha (TTYNA).
	yield is the harvested weight per area (TTYNA), not adjusted for missing plants (TTYA).
	Yields of 0 (13 plots, 12 with drought) are kept.
	Drone NDVI of exactly 0 (273 values), where handheld NDVI is 0.15 to 0.77, is set to NA.
	Metabolite contents are the mean of the laboratory samples of a genotype and treatment (Data S2).
	NOT PROCESSED: aerial biomass (TAFW, TADW; unclear if per plant or plot), HI_FW, HI_DW, and vigor scores.
	NOT PROCESSED: slopes of the repeated measurements and genetic data (Data S3 and S4).
"

	uri <- "doi:10.21223/NT74IT"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP;PUCP",
		publication = "doi:10.1111/tpj.14892",
		project = NA,
		design = "augmented block design",
		data_type = "experiment",
		treatment_vars = "variety;water_regime",
		response_vars = "yield;yield_moisture;tuber_density;plant_height;stem_diameter;SPAD;NDVI;ground_cover;metabolite_content",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Data S1. Morphological trait profiles_tpj14892-sup-0007-datas1.xlsx"]
	f2 <- ff[basename(ff) == "Data S2. Metabolite profiles_tpj14892-sup-0008-datas2.xlsx"]
	f5 <- ff[basename(ff) == "Data S5. Potato association panel._tpj14892-sup-0011-datas5.xlsx"]
	r1 <- carobiner::read.excel(f1, na=c("", "NA", "#VALUE!"))
	r2 <- carobiner::read.excel(f2, sheet="mmol", na=c("", "NA"))
	r5 <- carobiner::read.excel(f5, na=c("", "NA"))

	# m2 per ha / plot area
	perha <- 10000 / 2.7

	d <- data.frame(
		plot_id = as.character(r1$PLOT),
		record_id = 1:nrow(r1),
		variety = r1$INSTN,
		water_regime = ifelse(r1$Treatment == "NI", "normal irrigation", "drought"),
		yield = r1$TTYNA * 1000,
		yield_moisture = 100 - r1$TDMC,
		tuber_density = r1$TNTP * perha,
		plant_density = r1$NPH * perha,
		stem_density = r1$SNPP * r1$NPH * perha
	)
	d$treatment <- paste(d$variety, d$water_regime)

	panel <- data.frame(
		variety = r5$CIP.code,
		variety_population = r5$population,
		variety_pedigree = paste(r5$female.parent, "x", r5$male.parent)
	)
	d <- merge(d, panel, by="variety", all.x=TRUE)

	d$country <- "Peru"
	d$adm1 <- "Ica"
	d$location <- "Ica"
	d$latitude <- -14.0678
	d$longitude <- -75.7286
	d$geo_uncertainty <- 10000
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$trial_id <- "Ica_2017"
	d$planting_date <- "2017"
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$plot_area <- 2.7
	d$seed_density <- 10 * perha

	# in-season measurements; timing (days after planting) is from the paper
	get_eval <- function(i, timing) {
		data.frame(
			record_id = 1:nrow(r1),
			order = i,
			timing = timing,
			plant_height = r1[[paste0("PLAHE_EV", i)]],
			stem_diameter = r1[[paste0("SD_EV", i)]] / 10,	# mm to cm
			SPAD = r1[[paste0("ChISPAD_EV", i)]],
			NDVI = r1[[paste0("CR_NDVI_EV", i)]],
			NDVI_drone = r1[[paste0("Drone_NDVI_EV", i)]],
			ground_cover = r1[[paste0("CC_EV", i)]]
		)
	}
	ev <- rbind(get_eval(1L, "41-45 DAP"), get_eval(2L, "63-67 DAP"), get_eval(3L, "84-88 DAP"))
	ev$NDVI_drone[ev$NDVI_drone == 0] <- NA

	# mean metabolite content by genotype and treatment (mmol/g to umol/g)
	mets <- setdiff(names(r2), c("Genotype", "Treatment"))
	m <- aggregate(1000 * r2[mets], list(variety=gsub("_", ".", r2$Genotype), Treatment=r2$Treatment), mean, na.rm=TRUE)
	# varieties with a single plot by treatment
	plots <- data.frame(record_id=1:nrow(r1), variety=r1$INSTN, Treatment=r1$Treatment)
	plots <- plots[!(plots$variety %in% plots$variety[duplicated(plots[c("variety", "Treatment")])]), ]
	m <- merge(plots, m, by=c("variety", "Treatment"))
	met <- data.frame(
		record_id = m$record_id,
		metabolite = rep(mets, each=nrow(m)),
		metabolite_content = unlist(m[mets], use.names=FALSE)
	)
	met <- met[!is.na(met$metabolite_content), ]
	met$metabolite <- gsub("\u03b1", "alpha", gsub("\u03b2", "beta", met$metabolite))
	met$metabolite <- gsub("^UNK_", "unknown ", met$metabolite)

	dlong <- carobiner::bindr(ev, met)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
