# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# volunteer_crop: crop that emerges from seeds of a previous crop; here sown to mimic this ("maize", "none")


carob_script <- function(path) {

"
Management of Volunteer Corn Seedlings in Dry-Seeded Rice

The demand for corn is increasing in Asia for feed and biofuel. It is grown in the rice-corn cropping system. During harvest of corn, however, seeds drop on the soil surface and become problems as volunteer corn seedlings in the subsequent dry-seeded rice crop, in which the suppressive effect of standing water is absent. A study was conducted in screenhouse and field conditions to evaluate the effect of rice herbicides on the management of volunteer corn seedlings. In the screenhouse experiment, bispyribac-sodium at 0.030 and 0.045 kg ai/ha provided complete control of corn seedlings. Fenoxaprop + ethoxysulfuron and penoxsulam + cyhalofop did not provide effective control of corn seedlings. In the field, the sole application of bispyribac and sequential application of oxadiazon and bispyribac suppressed corn biomass by 60% - 82% and 89% - 91%, respectively, as compared with the nontreated control. The results of this study demonstrate that, in the absence of other management strategies, volunteer corn seedlings in dry-seeded rice systems can be managed by using bispyribac-sodium.
"

issues <- "
	There is no grain yield: the plants were sampled at 35 days after sowing.
	Trial 2 has a LEFT and a RIGHT block with three replicates each; the paper only mentions three replicates.
	The stand count is the mean of four counts times 5, assumed to be 1 m of row with rows at 20 cm.
"

notes <- "
	Two field trials at IRRI in 2013 with herbicides against volunteer maize in dry-seeded rice.
	Maize was broadcast at 50 seeds/m2 in all plots, except in the weed-free treatment.
	Plants per 1 m2 quadrat are converted to plants per ha, and g/m2 to kg/ha.
	Rice, maize and weed samples at 13 and 35 days are in the long table; maize is a weed species.
	Weed species that were not found in a plot are not in the long table.
	Herbicide amount is the sum for two products: oxadiazon 0.75 kg/ha and bispyribac 0.03 or 0.045 kg/ha.
	The leaf area index is calculated from the leaf area (cm2 per m2).
	Management is from the paper; there was no leaf and stem biomass measured in trial 1.
	Missing: P and K fertilizer.
	NOT PROCESSED: the pot and tray experiments, which are not field experiments.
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
		treatment_vars = "herbicide_product;herbicide_amount;volunteer_crop",
		response_vars = "weed_density;dmy_weeds;stem_density;LAI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Effect of pre and post emergence herbicide on survival and growth of rice and 2nd generation round up ready corn.xls"]

	# rice stand at 14 days
	r1 <- carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range="A4:J27", col_names=c("trial", "position", "rep", "treatment", paste0("count", 1:4), "average", "stand"))
	r2 <- carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range="A43:J90", col_names=c("trial", "position", "rep", "treatment", paste0("count", 1:4), "average", "stand"))
	# maize and weeds at 13 days, one day before bispyribac was applied
	sp13 <- c("Zea mays", "Eleusine indica", "Digitaria", "Leptochloa chinensis", "Echinochloa colona", "Cyperus rotundus",
		"Cyperus iria", "Eclipta prostrata", "Phyllanthus niruri", "Portulaca oleracea")
	r3 <- carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range="P4:AB27", col_names=c("position", "rep", "treatment", sp13))
	r4 <- carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range="P43:AB90", col_names=c("position", "rep", "treatment", sp13))
	# rice, maize and weeds at 35 days
	sp35 <- c("Zea mays", "Eleusine indica", "Echinochloa colona", "Digitaria", "Cyperus rotundus", "Cyperus iria",
		"Phyllanthus niruri", "Eclipta prostrata")
	n35 <- c("position", "rep", "treatment", "tillers", "leaf_area", "stems", "leaves", paste(rep(sp35, each=2), c("density", "biomass")))
	r5 <- carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range="AF4:BB27", col_names=n35)
	r6 <- carobiner::read.excel(f, sheet="FIELD EXPERIMENT", range="AF44:BB91", col_names=n35)

	r12 <- rbind(r1, r2)
	d <- data.frame(
		trial_id = ifelse(r12$trial == "1st", "1", "2"),
		block_id = r12$position,
		rep = as.integer(r12$rep),
		treatment = r12$treatment,
		plant_density = r12$stand * 10000
	)
	d$record_id <- 1:nrow(d)

	trt <- data.frame(
		treatment = c("WEEDY", "OXA", "BISRR", "BIS1.5RR", "OXAfbBISRR", "OXAfbBIS1.5RR", "WF", "BUTPROP"),
		herbicide_product = c("none", "oxadiazon", "bispyribac-sodium", "bispyribac-sodium", "oxadiazon;bispyribac-sodium",
			"oxadiazon;bispyribac-sodium", "oxadiazon;bispyribac-sodium", "butachlor;propanil"),
		# sum of the products, oxadiazon is 0.75
		herbicide_amount = c(0, 0.75, 0.03, 0.045, 0.75 + 0.03, 0.75 + 0.045, 0.75 + 0.03, 0.6),
		herbicide_timing = c(NA, "1", "14", "14", "1;14", "1;14", "1;14", "6"),
		herbicide_times = c(0L, 1L, 1L, 1L, 2L, 2L, 2L, 1L),
		volunteer_crop = c("maize", "maize", "maize", "maize", "maize", "maize", "none", "maize")
	)
	d <- merge(d, trt, by="treatment", all.x=TRUE)
	d$herbicide_used <- d$herbicide_product != "none"

	d$crop <- "rice"
	d$variety <- "NSIC Rc222"
	d$planting_date <- ifelse(d$trial_id == "1", "2013-01-23", "2013-03-20")
	d$harvest_date <- ifelse(d$trial_id == "1", "2013-02-27", "2013-04-26")
	d$planting_method <- "direct seeding"
	d$seed_rate <- 100
	d$row_spacing <- 20
	d$land_prep_method <- "rotovating"
	d$N_fertilizer <- 60
	d$N_splits <- 2L
	d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
	d$irrigated <- TRUE
	d$season <- "dry"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$yield <- as.numeric(NA)
	d$yield_part <- "grain"

	r34 <- rbind(data.frame(trial_id="1", r3, check.names=FALSE), data.frame(trial_id="2", r4, check.names=FALSE))
	w13 <- data.frame(
		r34[rep(1:nrow(r34), length(sp13)), c("trial_id", "position", "rep", "treatment")],
		DAP = 13L,
		weed_species = rep(gsub("^Digitaria$", "Digitaria sp.", sp13), each=nrow(r34)),
		weed_density = as.numeric(unlist(r34[, sp13])) * 10000
	)

	r56 <- rbind(data.frame(trial_id="1", r5, check.names=FALSE), data.frame(trial_id="2", r6, check.names=FALSE))
	w35 <- data.frame(
		r56[rep(1:nrow(r56), length(sp35)), c("trial_id", "position", "rep", "treatment")],
		DAP = 35L,
		weed_species = rep(gsub("^Digitaria$", "Digitaria sp.", sp35), each=nrow(r56)),
		weed_density = as.numeric(unlist(r56[, paste(sp35, "density")])) * 10000,
		dmy_weeds = as.numeric(unlist(r56[, paste(sp35, "biomass")])) * 10
	)
	rice <- data.frame(
		r56[, c("trial_id", "position", "rep", "treatment")],
		DAP = 35L,
		stem_density = as.numeric(r56$tillers) * 10000,
		# cm2 per m2
		LAI = as.numeric(r56$leaf_area) / 10000,
		dmy_stems = as.numeric(r56$stems) * 10,
		dmy_leaves = as.numeric(r56$leaves) * 10
	)

	weeds <- carobiner::bindr(w13, w35)
	long <- carobiner::bindr(rice, weeds[!is.na(weeds$weed_density), ])
	names(long)[names(long) == "position"] <- "block_id"
	long$rep <- as.integer(long$rep)
	long <- merge(d[, c("record_id", "trial_id", "block_id", "rep", "treatment")], long, by=c("trial_id", "block_id", "rep", "treatment"))
	long$trial_id <- long$block_id <- long$rep <- long$treatment <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
