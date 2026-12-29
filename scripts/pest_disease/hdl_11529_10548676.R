# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# herbicide_product_dose: dose of the formulated herbicide product (g or mL product/ha); ";"-separated and aligned with herbicide_product; "0" for the checks
# good_ear_density: undamaged maize ears per ha (ears/ha)
# bad_ear_density: maize ears that are more than 50% damaged, per ha (ears/ha)
# lodging_density: lodged plants per ha (plants/ha)
# root_lodging_density: root-lodged plants per ha (plants/ha)
# stalk_lodging_density: stalk-lodged plants per ha (plants/ha)
# tasseling_dae: days from emergence to tasseling (days)
# silking_dae: days from emergence to silking (days)
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)
# dmy_weeds: oven-dry weed biomass (kg/ha)
# phytotoxicity_score: visual score of herbicide damage to the crop

## NEW VALUES
# weed_species: "broadleaf", "grass" and "sedge" are the three weed groups counted by the protocol
# weed_species: "all weeds" is the whole weed community, weighed together
# weed_species: "elve", "hierba del cancer", "pata de gallo" are Spanish field-book names that could not be identified

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in maize in El Batán, México (2017)

Effectiveness of 14 herbicides were compared during 2017 in El Batán, México. The results will be used to make recommendations to maize farmers for weed control.
"

issues <- "
	Weed counts and biomass: unclear whether a plot value is the sum of the two quadrats or of one quadrat.
	Weed species are Spanish field-book names; elve, hierba del cancer and pata de gallo could not be identified.
	Weed group totals do not always equal the sum of the species columns.
	The scoring columns are named 2017-07-03, 2017-09-01 and 2017-09-15 but the legend gives 2017-08-31 and 2017-09-15.
	Planting date is not reported; only the year is known.
"

notes <- "
	Rainfed maize herbicide trial, 14 treatments in a RCBD with 2 replicates, at CIMMYT El Batan (Lote J8).
	Coordinates, elevation and administrative units of the CIMMYT El Batan station were assigned; not in the data.
	Blanket management from the protocol: 30 m2 plots, 1.5 m wide permanent beds, 55000 seeds/ha, 150 kg N/ha as urea, 40 kg P2O5/ha as TSP, 1.5 kg/ha borax (180 g B/ha).
	No potassium was applied, so K_fertilizer is 0.
	Grain yield is reported at 12% moisture; the oven-dry grain yield is kept as yield_dry.
	The workbook reports ASI as tasseling minus silking; it was reversed to the usual silking minus tasseling.
	Weed counts per species and per weed group, weed dry weights and phytotoxicity scores, on three dates each, are in the long table.
	Weed counts and dry weights were converted to per ha with two 0.50 m x 1.5 m quadrats (1.5 m2) per plot.
	Blank weed group totals were read as 0; blank species counts were left out.
	Plant height is the average of 4 measurements per plot made on 2017-08-31.
	NOT PROCESSED
	DAT-BV101-17-Yield_Maize.xlsx (Calculations_Maize): Grains/m2 and %GoodEars are derived from the yield, seed weight and ear counts.
	DAT-BV101-17-Yield_Maize.xlsx (Calculations_Maize): harvest area, ear and subsample weights are intermediate variables.
"

	uri <- "hdl:11529/10548676"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = "BV101A/17",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "herbicide_product;herbicide_product_dose;weeding_done",
		response_vars = "yield;yield_dry;cob_density;good_ear_density;bad_ear_density;plant_height;seed_weight;asi;lodging_density;maturity_dae",
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_date = "2026-12-29",
		carob_completion = 90,
		carob_effort = 0.2
	)

	f1 <- ff[basename(ff) == "DAT-BV101-17-Yield_Maize.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV101-17-WeedCounts_Maize.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV101-17-WeedDryWeight_Maize.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Calculations_Maize")
	r1 <- r1[!is.na(r1$Rep) & !is.na(r1$Trt), ]
	# weed counts per species on three dates
	r2a <- carobiner::read.excel(f2, sheet="20-Jun-17", skip=2, na=c(".", ""))
	r2b <- carobiner::read.excel(f2, sheet="03-Jul-17", skip=2, na=c(".", ""))
	r2c <- carobiner::read.excel(f2, sheet="07-Ago-17", skip=2, na=c(".", ""))
	# weed dry weights; the dates are Excel serial numbers in the fifth row
	r3 <- carobiner::read.excel(f3, sheet="PBiomasa", col_names=FALSE, na=c(".", ""))

	# treatments and product doses (g or mL/ha) from BV101-17-A-Maize.docx
	key <- data.frame(
		trt = 1:14,
		treatment = c(
			"untreated check", "weed free", "Gesaprim (atrazine)", "Surpass (acetochlor)",
			"Gesaprim+Surpass (acetochlor+atrazine)", "Primagram gold (atrazine+s-metolachlor)",
			"Sempra (halosulfuron-methyl)", "Adengo (isoxaflutole+thiencarbazone-methyl)",
			"Calistto (mesotrione)", "Laudis (tembotrione)", "Marvel (dicamba+atrazine)",
			"Gesaprim+Banvel (atrazine+2,4-D+dicamba)", "Gesaprim+Veloz (atrazine+carfentrazone)",
			"Sanson (nicosulfuron)"
		),
		herbicide_product = c(
			"none", "none", "atrazine", "acetochlor", "acetochlor;atrazine",
			"atrazine;s-metolachlor", "halosulfuron-methyl", "isoxaflutole;thiencarbazone-methyl",
			"mesotrione", "tembotrione", "dicamba;atrazine", "atrazine;2,4-D;dicamba",
			"atrazine;carfentrazone", "nicosulfuron"
		),
		herbicide_product_dose = c(
			"0", "0", "1388", "2000", "1111;2000", "4000", "100", "250",
			"415", "300", "3000", "1111;1000", "1111;1000", "1000"
		),
		herbicide_used = c(FALSE, FALSE, rep(TRUE, 12)),
		weeding_done = c(FALSE, TRUE, rep(FALSE, 12))
	)

	# the harvest area is only used to convert the lodged plant counts
	harea <- as.numeric(r1$Area)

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
		trial_id = "BV101A-17",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "maize",
		variety = "CHLHW09035",
		planting_date = "2017",
		harvest_date = "2017-11-24",
		yield_part = "grain",
		yield = as.numeric(r1[[grep("^Yield_12", names(r1), value=TRUE)]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_dry),
		cob_density = as.numeric(r1[[grep("^Ears/m", names(r1), value=TRUE)]]) * 10000,
		good_ear_density = as.numeric(r1[[grep("^GoodEars/m", names(r1), value=TRUE)]]) * 10000,
		bad_ear_density = as.numeric(r1[[grep("^BadEars/m", names(r1), value=TRUE)]]) * 10000,
		plant_height = as.numeric(r1$Height),
		seed_weight = as.numeric(r1$Thou),
		asi = as.numeric(r1$Silking) - as.numeric(r1$Tasseling),
		lodging_density = as.numeric(r1[["Lodging/ha"]]),
		root_lodging_density = as.numeric(r1[["Lodging A"]]) / harea * 10000,
		stalk_lodging_density = as.numeric(r1[["Lodging D"]]) / harea * 10000,
		tasseling_dae = as.numeric(r1$Tasseling),
		silking_dae = as.numeric(r1$Silking),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		# blanket management from BV101-17-A-Maize.docx
		plot_area = 30,
		row_spacing = 75,
		seed_density = 55000,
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
		"Coquillo" = "Cyperus sp.", "Oxalis" = "Oxalis sp.", "Elve" = "elve", "Elev" = "elve",
		"Lech" = "Lactuca sp.", "Lechu" = "Lactuca sp.", "Bromos" = "Bromus sp.", "Bromo" = "Bromus sp.",
		"Alpistillo" = "Phalaris sp.", "Malva" = "Malva sp.", "Quesito" = "Malva parviflora",
		"Campanita" = "Ipomoea sp.", "Trigo" = "Triticum aestivum", "Pirul" = "Schinus molle",
		"Mastuerza" = "Lepidium sp.", "H. Mora" = "Solanum nigrum", "H.Pastor" = "Capsella bursa-pastoris",
		"O.Raton" = "Cerastium sp.", "P.Gallo" = "pata de gallo",
		"Hidel C" = "hierba del cancer", "H. Cancer" = "hierba del cancer",
		"H.ANCHA" = "broadleaf", "H.ANGOSTA" = "grass", "CIPERACEAS" = "sedge"
	)

	# two 0.50 m long quadrats, each as wide as a 1.5 m bed, were sampled per plot
	qarea <- 2 * 0.5 * 1.5

	# make one row per plot, weed name and date; a blank group total means that no weeds of that group were found
	addw <- function(w, date) {
		for (j in c("H.ANCHA", "H.ANGOSTA", "CIPERACEAS")) w[[j]][is.na(w[[j]])] <- 0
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

	wd <- r3[7:34, 2:5]
	wdates <- as.character(as.Date(as.numeric(unlist(r3[5, 3:5])), origin="1899-12-30"))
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

	# visual score, mean of 7 observations per plot, on a 0 (as the control) to 5 (plants dying) scale
	sc <- c("Scoring 03-07-17" = "2017-07-03", "Scoring 01-09-17" = "2017-09-01", "Scoring 15-09-17" = "2017-09-15")
	dl3 <- data.frame(
		plot_id = rep(sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)), 3),
		date = rep(unname(sc), each=nrow(r1)),
		weed_species = NA_character_,
		weed_density = NA_real_,
		dmy_weeds = NA_real_,
		phytotoxicity_score = as.numeric(unlist(r1[, names(sc)])),
		severity_scale = "0-5"
	)

	long <- rbind(dl1, dl2, dl3)
	long <- long[order(long$plot_id, long$date, long$weed_species), ]
	long$trial_id <- "BV101A-17"
	stopifnot(all(long$plot_id %in% d$plot_id), !is.na(long$weed_species[!is.na(long$weed_density)]),
		anyDuplicated(long[, c("plot_id", "date", "weed_species")]) == 0)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
