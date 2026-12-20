# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tasseling_dae: days from emergence to tasseling (days)
# silking_dae: days from emergence to silking (days)
# flowering_dae: days from emergence to flowering (days)
# maturity_dae: days from emergence to maturity (days)
# good_ear_density: undamaged (<50% damaged) maize ears per ha (ears/ha)
# bad_ear_density: damaged (>50% damaged) maize ears per ha (ears/ha)
# lodging_density: total lodged plants per ha (plants/ha)
# root_lodging_density: root-lodged plants per ha (plants/ha)
# stalk_lodging_density: stalk-lodged plants per ha (plants/ha)
# herbicide_product_dose: commercial herbicide product dose (g or mL product/ha; semicolon-separated for tank mixes)
# weed_count: weed plant count per sampled quadrat on observation date (count)
# weed_dry_weight: total weed dry weight per sampled quadrat on observation date (g)
# phytotoxicity_score: visual herbicide phytotoxicity score (0-5 scale, mean of 7 observations/plot)

carob_script <- function(path) {

"
Evaluation of herbicides for weed control in maize in El Batán, México (2017)

Effectiveness of 14 herbicides were compared during 2017 in El Batán, México. The results will be used to make recommendations to maize farmers for weed control.
"

	issues <- "
	Scoring columns say \"Damages for diseases\" in English but \"Danos por fitotoxicidad\" in Spanish (0-5); stored as phytotoxicity_score.
	Weed counts use 2 quadrats of 0.75 m2 each; unclear if values are per quadrat or summed, so kept unscaled in long.
	Exact planting date unstated (meta 2017-06 to 2017-12); maturity 183 DAE and harvest 2017-11-24 imply late-May emergence; planting_date=\"2017\".
	Raw ASI is Tasseling-Silking (-2); stored as Silking-Tasseling (+2) to match the standard ASI definition.
	Herbicide doses in BV101-17-A-Maize.docx are product rates (g or mL/ha), not kg a.i./ha; kept in herbicide_product_dose.
	"

	notes <- "
	Herbicide efficacy trial in rainfed maize (cv. CHLHW09035) at CIMMYT El Batan (Lote J8), Mexico, 2017 (protocol BV101-17-A-Maize.docx).
	RCBD with 2 replicates and 14 treatments on wide permanent beds (1.5 m); 150 kg N/ha urea, 40 kg P2O5/ha TSP, 1.5 kg/ha borax (~0.18 kg B/ha).
	Coordinates estimated for CIMMYT El Batan research station (Texcoco, Mexico).
	Yield at 12% H2O and yield_dry are in d; weed counts (3 dates), weed dry weight (3 dates), and phytotoxicity (3 dates) are in long.
	Field-book weed codes translated to English common names; full scientific names are not in the legend.
	Not processed: DAT-BV101-17-Yield_Maize.xlsx (Calculations_Maize): Grains/m2, %GoodEars (derived from yield, seed_weight, and ear densities).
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
		treatment_vars = "herbicide_product;herbicide_used;weeding_done",
		response_vars = "yield;cob_density;plant_height;seed_weight",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 88,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "DAT-BV101-17-Yield_Maize.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV101-17-WeedCounts_Maize.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV101-17-WeedDryWeight_Maize.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Calculations_Maize")
	r1 <- r1[!is.na(r1$Trt), ]
	r2a <- carobiner::read.excel(f2, sheet="20-Jun-17", skip=2, na=c(".", ""))
	r2b <- carobiner::read.excel(f2, sheet="03-Jul-17", skip=2, na=c(".", ""))
	r2c <- carobiner::read.excel(f2, sheet="07-Ago-17", skip=2, na=c(".", ""))
	r3 <- carobiner::read.excel(f3, sheet="PBiomasa", col_names=FALSE, na=c(".", ""))

	# Treatments, active ingredients, and product doses (g or mL/ha) from BV101-17-A-Maize.docx
	key <- data.frame(
		trt = 1:14,
		treatment = c(
			"untreated check", "weed free", "Gesaprim (atrazine)", "Surpass (acetochlor)",
			"Gesaprim+Surpass (acetochlor;atrazine)", "Primagram gold (atrazine;s-metolachlor)",
			"Sempra (halosulfuron-methyl)", "Adengo (isoxaflutole;thiencarbazone-methyl)",
			"Calistto (mesotrione)", "Laudis (tembotrione)", "Marvel (dicamba;atrazine)",
			"Gesaprim+Banvel (atrazine;2,4-D;dicamba)", "Gesaprim+Veloz (atrazine;carfentrazone)",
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

	y12 <- grep("^Yield_12", names(r1), value=TRUE)[1]
	ears_tot <- grep("^Ears/m", names(r1), value=TRUE)[1]
	ears_good <- grep("^GoodEars/m", names(r1), value=TRUE)[1]
	ears_bad <- grep("^BadEars/m", names(r1), value=TRUE)[1]
	area <- as.numeric(r1$Area)

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "Lote J8",
		# CIMMYT El Batan research station, Texcoco
		longitude = -98.848,
		latitude = 19.533,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "CIMMYT El Batan research station",
		trial_id = "BV101A-17",
		plot_id = sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)),
		rep = as.integer(r1$Rep),
		trt = as.integer(r1$Trt),
		crop = "maize",
		variety = "CHLHW09035",
		planting_date = "2017",
		harvest_date = "2017-11-24",
		yield_part = "grain",
		yield = as.numeric(r1[[y12]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_dry),
		cob_density = as.numeric(r1[[ears_tot]]) * 10000,
		good_ear_density = as.numeric(r1[[ears_good]]) * 10000,
		bad_ear_density = as.numeric(r1[[ears_bad]]) * 10000,
		plant_height = as.numeric(r1$Height),
		seed_weight = as.numeric(r1$Thou),
		# Raw ASI is Tasseling - Silking; standard ASI is Silking - Tasseling
		asi = as.numeric(r1$Silking) - as.numeric(r1$Tasseling),
		lodging_density = as.numeric(r1[["Lodging/ha"]]),
		root_lodging_density = as.numeric(r1[["Lodging A"]]) / area * 10000,
		stalk_lodging_density = as.numeric(r1[["Lodging D"]]) / area * 10000,
		plot_area = area,
		row_spacing = 75,
		seed_density = 55000,
		tasseling_dae = as.numeric(r1$Tasseling),
		silking_dae = as.numeric(r1$Silking),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		N_fertilizer = 150,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 0,
		B_fertilizer = 0.18,
		fertilizer_type = "urea;TSP;Borax",
		land_prep_method = "wide permanent beds",
		stress = "weeds",
		irrigated = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, key, by="trt", sort=FALSE)
	d$trt <- NULL
	d$record_id <- as.integer(seq_len(nrow(d)))

	# Translate field-book weed codes to English common names (scientific names not in legend)
	fix_sp <- function(x) {
		m <- c(
			"Verd" = "purslane", "Golon" = "spurge", "Oxalis" = "oxalis",
			"Elve" = "elve", "Elev" = "elve", "Lech" = "wild lettuce", "Lechu" = "wild lettuce",
			"Bromos" = "brome", "Bromo" = "brome", "Alpistillo" = "canarygrass",
			"Coquillo" = "nutsedge", "Hidel C" = "cancer weed", "H. Cancer" = "cancer weed",
			"Quesito" = "cheeseweed", "Campanita" = "morning glory", "Trigo" = "volunteer wheat",
			"Pirul" = "pepper tree", "Mastuerza" = "garden cress", "Malva" = "mallow",
			"H. Mora" = "mulberry weed", "H.Pastor" = "shepherd's purse", "O.Raton" = "mouseear",
			"P.Gallo" = "cockspur", "Quint" = "goosefoot",
			"H.ANCHA" = "broadleaf total", "H.ANGOSTA" = "narrowleaf total",
			"CIPERACEAS" = "sedges total"
		)
		idx <- match(x, names(m))
		ifelse(is.na(idx), x, unname(m[idx]))
	}

	long_list <- list()
	add_counts <- function(w, date) {
		pid <- sprintf("%03d", as.integer(w$PARC))
		rid <- d$record_id[match(pid, d$plot_id)]
		sp_cols <- setdiff(names(w), "PARC")
		out <- list()
		for (sp in sp_cols) {
			val <- as.numeric(w[[sp]])
			keep <- !is.na(rid) & !is.na(val)
			if (!any(keep)) next
			out[[length(out) + 1]] <- data.frame(
				record_id = rid[keep],
				date = date,
				weed_species = fix_sp(trimws(sp)),
				weed_count = val[keep],
				weed_dry_weight = NA_real_,
				phytotoxicity_score = NA_real_,
				severity_scale = NA_character_
			)
		}
		out
	}
	long_list <- c(long_list, add_counts(r2a, "2017-06-20"), add_counts(r2b, "2017-07-03"), add_counts(r2c, "2017-08-07"))

	# Weed dry weight dates are Excel serials in row 5: 42909, 42923, 42958
	wd_dates <- as.character(as.Date(as.numeric(unlist(r3[5, 3:5])), origin="1899-12-30"))
	wd_body <- r3[7:nrow(r3), ]
	pid <- sprintf("%03d", as.integer(wd_body[[2]]))
	rid <- d$record_id[match(pid, d$plot_id)]
	for (k in 1:3) {
		val <- as.numeric(wd_body[[k + 2]])
		keep <- !is.na(rid) & !is.na(val)
		if (!any(keep)) next
		long_list[[length(long_list) + 1]] <- data.frame(
			record_id = rid[keep],
			date = wd_dates[k],
			weed_species = "all weeds",
			weed_count = NA_real_,
			weed_dry_weight = val[keep],
			phytotoxicity_score = NA_real_,
			severity_scale = NA_character_
		)
	}

	sc_cols <- c("Scoring 03-07-17" = "2017-07-03", "Scoring 01-09-17" = "2017-09-01", "Scoring 15-09-17" = "2017-09-15")
	for (sc in names(sc_cols)) {
		val <- as.numeric(r1[[sc]])
		keep <- !is.na(val)
		if (!any(keep)) next
		rid <- d$record_id[match(sprintf("%d%02d", as.integer(r1$Rep), as.integer(r1$Trt)), d$plot_id)]
		long_list[[length(long_list) + 1]] <- data.frame(
			record_id = rid[keep],
			date = unname(sc_cols[sc]),
			weed_species = NA_character_,
			weed_count = NA_real_,
			weed_dry_weight = NA_real_,
			phytotoxicity_score = val[keep],
			severity_scale = "0-5"
		)
	}

	long <- do.call(rbind, long_list)
	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
