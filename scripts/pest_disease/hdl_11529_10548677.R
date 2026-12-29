# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_product_dose: dose of the formulated herbicide product (g or mL product/ha); ";"-separated and aligned with herbicide_product; "0" for the checks
# grain_test_weight: hectoliter (test) weight of the grain (kg/hL)
# lodging: lodged plants (%)
# heading_dae: days from emergence to heading (days)
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)
# dmy_weeds: oven-dry weed biomass (kg/ha)
# phytotoxicity_score: visual score of herbicide damage to the crop

## NEW VALUES
# weed_species: "broadleaf", "grass" and "sedge" are the three weed groups counted by the protocol
# weed_species: "all weeds" is the whole weed community, weighed together
# weed_species: "elve", "hierba del cancer" are Spanish field-book names that could not be identified

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in wheat in El Batán, México (2017)

Effectiveness of 14 herbicides were compared during 2017 in El Batán, México. The results will be used to make recommendations to wheat farmers for weed control.
"

issues <- "
	Weed counts and biomass: unclear whether a plot value is the sum of the two quadrats or of one quadrat.
	Weed species are Spanish field-book names; elve and hierba del cancer could not be identified.
	Weed group totals do not always equal the sum of the species columns.
	Planting date is not reported; only the year is known.
	Protocol gives 1.5 m wide beds but also 4 narrow beds per 3 m plot; 1.5 m used for the quadrat area.
"

notes <- "
	Rainfed wheat herbicide trial, 14 treatments in a RCBD with 2 replicates, at CIMMYT El Batan (Lote J8).
	Coordinates, elevation and administrative units of the CIMMYT El Batan station were assigned; not in the data.
	Blanket management from the protocol: 30 m2 plots, 1.5 m wide permanent beds, 110 kg/ha seed, 150 kg N/ha as urea, 40 kg P2O5/ha as TSP, 1.5 kg/ha borax (180 g B/ha).
	No potassium was applied, so K_fertilizer is 0.
	Grain yield is reported at 12% moisture; the oven-dry grain yield is kept as yield_dry.
	head_density is from CountSpikes, the average of 4 counts in 50 cm per plot (AreaCount 0.375 m2), converted to per ha.
	Weed counts per species and per weed group and weed dry weights, on three dates each, and the 2017-06-29 phytotoxicity score, are in the long table.
	Weed counts and dry weights were converted to per ha with two 0.50 m x 1.5 m quadrats (1.5 m2) per plot.
	Blank weed group totals were read as 0; blank species counts were left out.
	Plant height is the average of 4 measurements per plot made on 2017-08-16.
	Harvest date read as 2017-09-12: the Legend stores dates day/month swapped (CountSpikes shows 9 May, before the season).
	NOT PROCESSED
	DAT-BV101-17-Yield_Wheat.xlsx (Calculations): Grains/m2, WGrain/spike, DaysGrain, GrainRateA, GrainRateB, KernelRate are derived.
	DAT-BV101-17-Yield_Wheat.xlsx (Calculations): harvest area, grain and subsample weights are intermediate variables.
"

	uri <- "hdl:11529/10548677"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BV101B/17",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_done",
		response_vars = "yield;yield_dry;plant_height;seed_weight;head_density;grains_per_spike;grain_test_weight;maturity_dae",
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_date = "2026-12-29",
		carob_completion = 90,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "DAT-BV101-17-Yield_Wheat.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV101-17-WeedCounts_Wheat.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV101-17-WeedDryWeight_Wheat.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]
	# weed counts per species on three dates
	r2a <- carobiner::read.excel(f2, sheet="20-Jun-17", skip=2, na=c(".", ""))
	r2b <- carobiner::read.excel(f2, sheet="03-Jul-17", skip=2, na=c(".", ""))
	r2c <- carobiner::read.excel(f2, sheet="07-Ago-17", skip=2, na=c(".", ""))
	# weed dry weights; the two replicates are in two blocks of columns
	r3 <- carobiner::read.excel(f3, sheet="WeedDryWeight", col_names=FALSE, na=c(".", ""))

	# treatments and product doses (g or mL/ha) from BV101-17-B-Wheat.docx
	key <- data.frame(
		trt = 1:14,
		treatment = c(
			"untreated check", "weed free", "Peak (prosulfuron)", "Amber (triasulfuron)",
			"Peak+Amber (prosulfuron+triasulfuron)", "Banvel 12-24 (dicamba+2,4-D)",
			"Esteron (2,4-D)", "Puma (fenoxaprop-p-ethyl)", "Starane (fluroxypyr)",
			"Everest+Topik (flucarbazone-sodium+clodinafop)", "Topik (clodinafop)",
			"Axial (pinoxaden)", "Sigma (mesosulfuron-methyl+iodosulfuron)",
			"Veloz (carfentrazone)"
		),
		herbicide_product = c(
			"none", "none", "prosulfuron", "triasulfuron", "prosulfuron;triasulfuron",
			"dicamba;2,4-D", "2,4-D", "fenoxaprop-p-ethyl", "fluroxypyr",
			"flucarbazone-sodium;clodinafop", "clodinafop", "pinoxaden",
			"mesosulfuron-methyl;iodosulfuron", "carfentrazone"
		),
		herbicide_product_dose = c(
			"0", "0", "30", "10", "26.3;6.66", "1000", "500", "1000", "400",
			"30;750", "750", "600", "500", "1000"
		),
		herbicide_used = c(FALSE, FALSE, rep(TRUE, 12)),
		weeding_done = c(FALSE, TRUE, rep(FALSE, 12))
	)

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "Lote J8",
		# approximate centre of the CIMMYT El Batan research station
		longitude = -98.845,
		latitude = 19.531,
		elevation = 2249,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory",
		trial_id = "BV101B-17",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "wheat",
		variety = "BV232-2016-Ent 13",
		variety_code = "6569899",
		planting_date = "2017",
		# Legend dates stored by Excel as month/day: "12/9/17" (12 Sep) became 2017-12-09
		harvest_date = "2017-09-12",
		yield_part = "grain",
		yield = as.numeric(r1[[grep("^Yield_12", names(r1), value=TRUE)]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		plant_height = as.numeric(r1$Height),
		seed_weight = as.numeric(r1$Thou),
		# spikes counted in 0.375 m2 per plot
		head_density = as.numeric(r1$CountSpikes) / as.numeric(r1$AreaCount) * 10000,
		grains_per_spike = as.numeric(r1[["Grains/spike"]]),
		grain_test_weight = as.numeric(r1[["P.H."]]),
		lodging = as.numeric(r1$Lodging),
		heading_dae = as.numeric(r1$Tasseling),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		# blanket management from BV101-17-B-Wheat.docx
		plot_area = 30,
		row_spacing = 20,
		seed_rate = 110,
		fertilizer_used = TRUE,
		fertilizer_type = "urea;TSP;Borax",
		N_fertilizer = 150,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 0,
		B_fertilizer = 0.18,
		land_prep_method = "wide permanent beds",
		irrigated = FALSE,
		stress = "weeds",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	stopifnot(nrow(d) == 28, anyDuplicated(d$plot_id) == 0)

	# field-book names of the weeds; the groups are totals over the species counted
	wsp <- c(
		"Verd" = "Portulaca oleracea", "Quint" = "Amaranthus sp.", "Golon" = "Euphorbia sp.",
		"Coquillo" = "Cyperus sp.", "Oxalis" = "Oxalis sp.", "Elve" = "elve",
		"Lech" = "Lactuca sp.", "Bromos" = "Bromus sp.", "Alpistillo" = "Phalaris sp.",
		"Malva" = "Malva sp.", "Agrostis" = "Agrostis sp.", "Pasto" = "unidentified grass",
		"Chayotillo" = "Sicyos angulatus", "H. Mora" = "Solanum nigrum", "H.Mora" = "Solanum nigrum",
		"H del C" = "hierba del cancer", "H de Cancer" = "hierba del cancer",
		"H.Cancer" = "hierba del cancer",
		"H.ANCHA" = "broadleaf", "H.ANGOSTA" = "grass", "CIPERACEAS" = "sedge"
	)

	# two 0.50 m long quadrats, each as wide as a 1.5 m bed, were sampled per plot
	qarea <- 2 * 0.5 * 1.5

	# make one row per plot, weed name and date; a blank group total means that no weeds of that group were found
	addw <- function(w, date) {
		for (j in intersect(c("H.ANCHA", "H.ANGOSTA", "CIPERACEAS"), names(w))) w[[j]][is.na(w[[j]])] <- 0
		sp <- setdiff(names(w), "PARC")
		x <- stats::reshape(w, direction="long", varying=sp, v.names="count",
			timevar="weed_species", times=sp, idvar="PARC")
		x <- x[!is.na(x$count), ]
		data.frame(
			plot_id = sprintf("%03d", as.integer(x$PARC)),
			date = date,
			weed_species = unname(wsp[x$weed_species]),
			weed_density = x$count / qarea * 10000,
			dmy_weeds = NA_real_,
			phytotoxicity_score = NA_real_,
			severity_scale = NA_character_
		)
	}
	dl1 <- rbind(addw(r2a, "2017-06-20"), addw(r2b, "2017-07-03"), addw(r2c, "2017-08-07"))

	wd <- rbind(r3[8:34, 1:4], stats::setNames(r3[8:34, 6:9], names(r3)[1:4]))
	wd <- wd[!is.na(wd[[1]]), ]
	wdates <- c("2017-06-23", "2017-07-07", "2017-08-11")
	dl2 <- data.frame(
		plot_id = sprintf("%03d", as.integer(rep(wd[[1]], 3))),
		date = rep(wdates, each=nrow(wd)),
		weed_species = "all weeds",
		weed_density = NA_real_,
		# g per sampled area to kg/ha
		dmy_weeds = as.numeric(c(wd[[2]], wd[[3]], wd[[4]])) / qarea * 10,
		phytotoxicity_score = NA_real_,
		severity_scale = NA_character_
	)

	# visual score per plot on a 1 (as the control) to 6 (plants dying) scale
	dl3 <- data.frame(
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		date = "2017-06-29",
		weed_species = NA_character_,
		weed_density = NA_real_,
		dmy_weeds = NA_real_,
		phytotoxicity_score = as.numeric(r1[["Scoring_29/06/17"]]),
		severity_scale = "1-6"
	)

	long <- rbind(dl1, dl2, dl3)
	long <- long[order(long$plot_id, long$date, long$weed_species), ]
	long$trial_id <- "BV101B-17"
	stopifnot(all(long$plot_id %in% d$plot_id), !is.na(long$weed_species[!is.na(long$weed_density)]),
		anyDuplicated(long[, c("plot_id", "date", "weed_species")]) == 0)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
