# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaf_stratum: canopy stratum of the evaluated leaf ("bottom", "medium" or "top")
# plant: number of the evaluated plant within the plot (1-10)

carob_script <- function(path) {

"
Replication data for: Pest intensity-crop loss relationships for the leafminer fly Liriomyza huidobrensis (Blanchard) in different potato (Solanum tuberosum L.)

In the years 2005, 2007 and 2008, three trials were carried out in the Cañete valley (central coast of Peru) at two localities (Quilmana and Imperial, 91 and 161 m.a.s.l., respectively) during the potato cropping season from June to November. Field experiments were planted on 14th July (2005) in Quilmana, and on 9th July (2007) and 24th June (2008) in Imperial. The experiments were set up in a randomized complete block design with four (2005 and 2007) and three repetitions (2008). The experimental plots had six rows of 6 m (32.4 m2) in 2005 and of 7 m (37.8 m2) in 2007 and 2008. Row spacing was 0.9 m and potato seed was spaced 0.3 m within rows. A 1-m buffer area was used to separate plots. Crop management (irrigation, fertilization, etc.) followed traditional methods commonly employed in the region. Potato varieties varied over the years in the present study. The Canchan variety was planted in 2005 as it is the most common variety in the Cañete valley and is considered highly susceptible to L. huidobrensis. In 2007, three new varieties were included with different maturation times: Revolucion (early, susceptible), Tomasa (middle-late, tolerant) and Capiro (late, unknown susceptibility). In 2008, another early variety, Desiree, was included as well as Maria Tambeña, as a L. huidobrensis resistant variety. Capiro was replaced by Yungay because of the availability of seed.
"

issues <- "
	The number of insecticide applications is only known for 2008; for 2005 and 2007 insecticide_times is NA.
	The spray concentrations in the dictionary (abamectin 0.15%, cyromazine 0.035%, spinosad 0.1%, neem 0.1%) cannot be expressed as kg a.i./ha because the spray volume is not reported.
"

notes <- "
	Missing: harvest_date, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer
	Three RCBD field trials (2005 Quilmaná; 2007 and 2008 Imperial), Cañete valley, Lima, Peru; 156 plots with yield.
	The dictionary for 2005 and 2007 says \"6=control\", but no treatment 6 exists in the data. In 2005 code 5 is the untreated control: it has the lowest yield and the highest foliar damage, and the yield loss relative to code 1 (51%) is the loss that Mujica & Kroschel (2013) report for the untreated control of 2005. In 2007 only codes 1-4 occur, which are the four insecticides of the dictionary; there was no untreated plot that year (foliar damage of code 3 and code 4 is nearly equal, whereas in 2005 the untreated control was clearly above neem). In 2008 the dictionary gives four application frequencies and code 4 is \"no application\"; the yield losses of code 4 relative to code 1 (17-45% over the six varieties) are those reported in the paper for 2008.
	Yield is Ha-Total and yield_marketable is Ha-First quality, both t/ha in the file and converted to kg/ha. The P-First/Second/Total columns are the plot weights (kg) over the harvested sample area and were checked to be Ha-* x area/10000 in all 156 records, so they are not processed separately; that area is in sampled_plot_area (21.6 m2 in 2005, 25.2 m2 in 2007 and 2008), while plot_area is the whole plot.
	Leaf-level foliar damage (percentage of leaf area mined) by plant, canopy stratum and DAP is in long (23040 observations), joined to d on year, variety, treatment code and repetition.
	Variety traits are from the abstract; \"late\" for Yungay is from the CIP pest risk atlas, which also confirms that the variety called \"Tambeña\" in the files is Maria Tambeña.
	Coordinates are the two points in the geospatial metadata of the dataset (Quilmana and Imperial).
	Not processed: Ha-Second quality (= yield - yield_marketable).
"

	uri <- "doi:10.21223/P3/EGNLAF"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = "doi:10.1016/j.cropro.2012.12.019",
		project = "Tackling Liriomyza leafmining flies: invasive pests of global proportions",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;insecticide_product;insecticide_used",
		response_vars = "yield;yield_marketable;pest_severity",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "subchapter 3.1_2005 crop loss trial.xls"]
	f2 <- ff[basename(ff) == "subchapter 3.1_2007crop loss trial.xls"]
	f3 <- ff[basename(ff) == "subchapter 3.1_2008 crop loss trial.xls"]

	# Row 1 of each sheet is a merged title above the column names. The 2005 sheets and
	# the 2007 Capiro sheet have one additional empty row above that, hence skip=2.
	r1y <- carobiner::read.excel(f1, sheet="2005 yield data", skip=2)
	r1d <- carobiner::read.excel(f1, sheet="2005 damage data", skip=2)
	r2y <- carobiner::read.excel(f2, sheet="2007 yield data", skip=1)
	r2a <- carobiner::read.excel(f2, sheet="2007Revolucion damage data", skip=1)
	r2b <- carobiner::read.excel(f2, sheet="2007Canchan damage data", skip=1)
	r2c <- carobiner::read.excel(f2, sheet="2007 Tomasa damage data", skip=1)
	r2d <- carobiner::read.excel(f2, sheet="2007_CapiroDamageData", skip=2)
	r3y <- carobiner::read.excel(f3, sheet="2008_YieldData", skip=1)
	r3a <- carobiner::read.excel(f3, sheet="2008_DesireeDamageData", skip=1)
	r3b <- carobiner::read.excel(f3, sheet="2008_RevolucionDamageData", skip=1)
	r3c <- carobiner::read.excel(f3, sheet="2008_CanchanDamageData", skip=1)
	r3d <- carobiner::read.excel(f3, sheet="2008_TambeñaDamageData", skip=1)
	r3e <- carobiner::read.excel(f3, sheet="2008_TomasaDamageData", skip=1)
	r3f <- carobiner::read.excel(f3, sheet="2008_YungayDamageData", skip=1)

	# the two points of the geospatial metadata of the dataset; elevation and plot size from the abstract
	site <- data.frame(
		year = c(2005, 2007, 2008),
		location = c("Quilmaná", "Imperial", "Imperial"),
		longitude = c(-76.3985, -76.3778, -76.3778),
		latitude = c(-12.9407, -13.0101, -13.0101),
		elevation = c(91, 161, 161),
		planting_date = c("2005-07-14", "2007-07-09", "2008-06-24"),
		plot_length = c(6, 7, 7),
		plot_area = c(32.4, 37.8, 37.8),
		# the dictionary states the harvested area: 4 rows of 6 m (2005) and of 7 m (2007, 2008)
		sampled_plot_area = c(21.6, 25.2, 25.2)
	)

	# "Tambeña" in the files is Maria Tambeña; traits from the abstract, except "late" for
	# Yungay, which is from the CIP pest risk atlas (cipotato.org/riskatlasforafrica)
	variety <- data.frame(
		in_file = c("Canchan", "Revolucion", "Tomasa", "Capiro", "Desiree", "Tambeña", "Yungay"),
		name = c("Canchan", "Revolucion", "Tomasa", "Capiro", "Desiree", "Maria Tambeña", "Yungay"),
		variety_traits = c("highly susceptible to Liriomyza huidobrensis", "early; susceptible to Liriomyza huidobrensis",
			"middle-late; tolerant to Liriomyza huidobrensis", "late", "early", "resistant to Liriomyza huidobrensis", "late")
	)

	# the insecticides of 2005 and 2007 (dictionary); in 2005 code 5 is the untreated control
	trt57 <- data.frame(
		Treatment = 1:5,
		treatment = c("abamectin 0.15%", "cyromazine 0.035%", "spinosad 0.1%", "neem 0.1%", "untreated control"),
		insecticide_product = c("abamectin", "cyromazine", "spinosad", "neem", "none"),
		insecticide_used = c(TRUE, TRUE, TRUE, TRUE, FALSE),
		insecticide_times = c(NA, NA, NA, NA, 0L)
	)
	# the application frequencies of 2008 (dictionary)
	trt8 <- data.frame(
		Treatment = 1:4,
		treatment = c("four applications (2x abamectin, 2x cyromazine)", "two applications (1x abamectin, 1x cyromazine)",
			"one application (1x abamectin)", "no application"),
		insecticide_product = c("abamectin;cyromazine", "abamectin;cyromazine", "abamectin", "none"),
		insecticide_used = c(TRUE, TRUE, TRUE, FALSE),
		insecticide_times = c(4L, 2L, 1L, 0L)
	)

	# the yield sheets of 2005 have no variety column (only Canchan was grown that year);
	# those of 2007 and 2008 repeat "First quality", "Second quality" and "Total" for the
	# plot weight and for the weight per ha, so readxl numbers them by column
	d1y <- data.frame(year=2005, variety="Canchan", Treatment=r1y$Treatment, rep=as.integer(r1y$Repetition),
		yield=r1y[["Ha-Total"]] * 1000, yield_marketable=r1y[["Ha-First quality"]] * 1000)
	d2y <- data.frame(year=2007, variety=variety$name[match(r2y[["Potato variety"]], variety$in_file)],
		Treatment=r2y$Treatment, rep=as.integer(r2y$Repetition),
		yield=r2y[["Total...9"]] * 1000, yield_marketable=r2y[["First quality...7"]] * 1000)
	d3y <- data.frame(year=2008, variety=variety$name[match(r3y[["Potato variety"]], variety$in_file)],
		Treatment=r3y$Treatment, rep=as.integer(r3y$Repetition),
		yield=r3y[["Total...9"]] * 1000, yield_marketable=r3y[["First quality...7"]] * 1000)

	d <- rbind(
		merge(d1y, trt57, by="Treatment"),
		merge(d2y, trt57, by="Treatment"),
		merge(d3y, trt8, by="Treatment")
	)
	stopifnot(nrow(d) == nrow(d1y) + nrow(d2y) + nrow(d3y))
	d <- merge(d, variety[, c("name", "variety_traits")], by.x="variety", by.y="name")
	d <- merge(d, site, by="year")
	stopifnot(nrow(d) == 156)

	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$trial_id, d$variety, d$Treatment, d$rep, sep="_")
	stopifnot(!anyDuplicated(d$plot_id))
	d$country <- "Peru"
	d$adm1 <- "Lima"
	d$adm2 <- "Cañete"
	d$geo_uncertainty <- 5000
	d$geo_from_source <- TRUE
	d$crop <- "potato"
	d$plot_width <- 5.4
	d$row_spacing <- 90
	d$plant_spacing <- 30
	d$seed_density <- round(10000 / (0.9 * 0.3))
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$pest_species <- "Liriomyza huidobrensis"
	d$stress <- "pests"
	d$severity_scale <- "0-100"
	d$irrigated <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	# the damage sheets have one row per plant and one column per DAP x canopy stratum
	dmg <- function(r, year) {
		nms <- grep("^[0-9]+(bottom|medium|top)$", names(r), value=TRUE)
		out <- data.frame(
			year = year,
			variety = variety$name[match(trimws(r[[2]]), variety$in_file)],
			Treatment = r$Treatment,
			rep = r$Repetition,
			plant = r$Plant,
			DAP = rep(as.integer(sub("[a-z]+$", "", nms)), each=nrow(r)),
			leaf_stratum = rep(sub("^[0-9]+", "", nms), each=nrow(r)),
			pest_severity = unlist(r[nms], use.names=FALSE)
		)
		out[!is.na(out$pest_severity), ]
	}

	stopifnot(!anyNA(d$variety), !anyNA(d$variety_traits))

	dd <- rbind(
		dmg(r1d, 2005), dmg(r2a, 2007), dmg(r2b, 2007), dmg(r2c, 2007), dmg(r2d, 2007),
		dmg(r3a, 2008), dmg(r3b, 2008), dmg(r3c, 2008), dmg(r3d, 2008), dmg(r3e, 2008), dmg(r3f, 2008)
	)
	dd$record_id <- d$record_id[match(
		paste(dd$year, dd$variety, dd$Treatment, dd$rep),
		paste(d$year, d$variety, d$Treatment, d$rep))]
	stopifnot(!anyNA(dd$record_id))
	stopifnot(!anyDuplicated(dd[, c("record_id", "DAP", "leaf_stratum", "plant")]))

	dlong <- data.frame(
		record_id = dd$record_id,
		DAP = dd$DAP,
		plant = as.integer(dd$plant),
		leaf_stratum = dd$leaf_stratum,
		pest_severity = as.character(dd$pest_severity)
	)

	d$year <- NULL
	d$Treatment <- NULL
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
