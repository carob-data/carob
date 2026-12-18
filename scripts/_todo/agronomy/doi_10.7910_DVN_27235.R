# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# position: LEFT/RIGHT field position in trial 2 (meaning unclear)
# corn_density: volunteer corn density at 35 DAP (plants/ha)
# corn_biomass: volunteer corn dry biomass at 35 DAP (kg/ha)
# corn_broadcast: whether volunteer corn seeds were broadcast in the plot (logical)
# herbicide_rates: herbicide application rates in order of application (kg ai/ha, ";"-separated)
# weed_density_total: total non-corn weed density at 35 DAP on wide records (plants/ha)
# weed_biomass_total: total non-corn weed dry biomass at 35 DAP on wide records (kg/ha)


carob_script <- function(path) {

"
Management of Volunteer Corn Seedlings in Dry-Seeded Rice

The demand for corn is increasing in Asia for feed and biofuel. It is grown in the rice-corn cropping system. During harvest of corn, however, seeds drop on the soil surface and become problems as volunteer corn seedlings in the subsequent dry-seeded rice crop, in which the suppressive effect of standing water is absent. A study was conducted in screenhouse and field conditions to evaluate the effect of rice herbicides on the management of volunteer corn seedlings. In the screenhouse experiment, bispyribac-sodium at 0.030 and 0.045 kg ai/ha provided complete control of corn seedlings. Fenoxaprop + ethoxysulfuron and penoxsulam + cyhalofop did not provide effective control of corn seedlings. In the field, the sole application of bispyribac and sequential application of oxadiazon and bispyribac suppressed corn biomass by 60% - 82% and 89% - 91%, respectively, as compared with the nontreated control. The results of this study demonstrate that, in the absence of other management strategies, volunteer corn seedlings in dry-seeded rice systems can be managed by using bispyribac-sodium.
"

	issues <- "
	Trial 2 has LEFT/RIGHT POSITION (6 rows/treatment) not explained in paper (3 reps).
	Rice stand count at 14 DAS uses mean(4 counts) x 5; assumed 1 m row x 5 rows/m (20 cm rows), confirm plant_density.
	Weed-free (WF) treatment sheet lists oxadiazon fb bispyribac without corn; paper only calls it weed-free.
"

	notes <- "
	Volunteer glyphosate-resistant corn herbicide trials in dry-seeded rice (cv. Rc222) at IRRI, 2013 (2 RCBD field trials, 35 DAP harvest only).
	Management from Chauhan & Opena 2013 (doi:10.4236/ajps.2013.412294): 100 kg/ha seed, 20 cm rows, 60 kg N/ha (2 splits), irrigated.
	Per-species weed/corn counts and biomass at 13 and 35 DAP in long; total non-corn weed values kept as weed_density_total/weed_biomass_total on wide.
	herbicide_amount set for single-product treatments only (sequential rates in herbicide_rates); stem_density up to 7.14M/ha kept as recorded.
	Georeferenced to IRRI experimental farm, Los Banos, Laguna (14.1675, 121.2536; geo_from_source = FALSE).
	MISSING
	No final rice grain yield (early-season 35 DAP trial), Trial 1 rice stem/leaf biomass empty, and P/K fertilizer not reported.
	NOT PROCESSED
	Screenhouse POT EXPERIMENT and BLUE TRAY EXPERIMENT sheets (controlled-environment pot/tray studies).
"

	uri <- "doi:10.7910/DVN/27235"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.4236/ajps.2013.412294",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product",
		response_vars = "stem_density;LAI;dmy_stems;dmy_leaves",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Effect of pre and post emergence herbicide on survival and growth of rice and 2nd generation round up ready corn.xls"]
	rd <- function(range) carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range=range, col_names=FALSE)

	# rice stand count at 14 DAS
	ra1 <- rd("A4:J27")
	ra2 <- rd("A43:J90")
	# corn and weed count 1 day before bispyribac application (13 DAP)
	rb1 <- rd("P4:AC27")
	rb2 <- rd("P43:AC90")
	# 35 DAP sampling (rows are in a different order than above)
	rc1 <- rd("AF4:BD27")
	rc2 <- rd("AF44:BD91")

	stand <- function(r, trial) {
		data.frame(
			trial_id = trial,
			position = r[[2]],
			rep = as.integer(r[[3]]),
			treatment = r[[4]],
			# mean of 4 counts * 5; assumed 1 m row x 5 rows/m (20 cm rows)
			plant_density = as.numeric(r[[10]]) * 10000
		)
	}
	d <- rbind(stand(ra1, "1"), stand(ra2, "2"))

	dap35 <- function(r, trial) {
		data.frame(
			trial_id = trial,
			position = r[[1]],
			rep = as.integer(r[[2]]),
			treatment = r[[3]],
			stem_density = as.numeric(r[[4]]) * 10000,
			LAI = as.numeric(r[[5]]) / 10000,
			dmy_stems = as.numeric(r[[6]]) * 10,
			dmy_leaves = as.numeric(r[[7]]) * 10,
			corn_density = as.numeric(r[[8]]) * 10000,
			corn_biomass = as.numeric(r[[9]]) * 10,
			weed_density_total = as.numeric(r[[24]]) * 10000,
			weed_biomass_total = as.numeric(r[[25]]) * 10
		)
	}
	d35 <- rbind(dap35(rc1, "1"), dap35(rc2, "2"))
	d <- merge(d, d35, by=c("trial_id", "position", "rep", "treatment"), all=TRUE)
	d$plot_id <- paste(d$trial_id, d$position, d$rep, d$treatment, sep="_")

	trt <- data.frame(
		treatment = c("WEEDY", "OXA", "BISRR", "BIS1.5RR", "OXAfbBISRR", "OXAfbBIS1.5RR", "WF", "BUTPROP"),
		herbicide_product = c("none", "oxadiazon", "bispyribac-sodium", "bispyribac-sodium",
			"oxadiazon;bispyribac-sodium", "oxadiazon;bispyribac-sodium", "oxadiazon;bispyribac-sodium", "butachlor;propanil"),
		herbicide_amount = c(0, 0.75, 0.03, 0.045, NA, NA, NA, 0.6),
		herbicide_rates = c("0", "0.75", "0.03", "0.045", "0.75;0.03", "0.75;0.045", "0.75;0.03", "0.6"),
		herbicide_timing = c(NA, "1", "14", "14", "1;14", "1;14", "1;14", "6"),
		corn_broadcast = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE)
	)
	d <- merge(d, trt, by="treatment", all.x=TRUE)
	d$herbicide_used <- d$herbicide_product != "none"
	d$herbicide_times <- ifelse(grepl("fb", d$treatment) | d$treatment == "WF", 2L, ifelse(d$treatment == "WEEDY", 0L, 1L))

	d$crop <- "rice"
	d$variety <- "Rc222"
	d$planting_date <- ifelse(d$trial_id == "1", "2013-01-23", "2013-03-20")
	d$planting_method <- "direct seeding"
	d$seed_rate <- 100
	d$row_spacing <- 20
	d$land_prep_method <- "rotovating"
	d$N_fertilizer <- 60
	d$N_splits <- 2L
	d$irrigated <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$yield_part <- "grain"
	d$record_id <- 1:nrow(d)

	# weed and corn counts per species
	sp13 <- c("Zea mays", "Eleusine indica", "Digitaria", "Leptochloa chinensis", "Echinochloa colona", "Cyperus rotundus",
		"Cyperus iria", "Eclipta prostrata", "Phyllanthus niruri", "Portulaca oleracea")
	w13 <- function(r, trial) {
		do.call(rbind, lapply(seq_along(sp13), function(i) {
			data.frame(trial_id = trial, position = r[[1]], rep = as.integer(r[[2]]), treatment = r[[3]],
				weed_species = sp13[i], weed_density = as.numeric(r[[3 + i]]) * 10000)
		}))
	}
	L13 <- rbind(w13(rb1, "1"), w13(rb2, "2"))
	L13$DAP <- 13L

	sp35 <- c("Eleusine indica", "Echinochloa colona", "Digitaria", "Cyperus rotundus", "Cyperus iria",
		"Phyllanthus niruri", "Eclipta prostrata")
	w35 <- function(r, trial) {
		x <- lapply(seq_along(sp35), function(i) {
			data.frame(trial_id = trial, position = r[[1]], rep = as.integer(r[[2]]), treatment = r[[3]],
				weed_species = sp35[i], weed_density = as.numeric(r[[8 + 2*i]]) * 10000,
				weed_biomass = as.numeric(r[[9 + 2*i]]) * 10)
		})
		corn <- data.frame(trial_id = trial, position = r[[1]], rep = as.integer(r[[2]]), treatment = r[[3]],
			weed_species = "Zea mays", weed_density = as.numeric(r[[8]]) * 10000, weed_biomass = as.numeric(r[[9]]) * 10)
		do.call(rbind, c(list(corn), x))
	}
	L35 <- rbind(w35(rc1, "1"), w35(rc2, "2"))
	L35$DAP <- 35L

	dlong <- carobiner::bindr(L13, L35)
	dlong <- dlong[!is.na(dlong$weed_density), ]
	dlong <- merge(dlong, d[, c("trial_id", "position", "rep", "treatment", "record_id")],
		by=c("trial_id", "position", "rep", "treatment"))
	dlong <- dlong[, c("record_id", "DAP", "weed_species", "weed_density", "weed_biomass")]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
