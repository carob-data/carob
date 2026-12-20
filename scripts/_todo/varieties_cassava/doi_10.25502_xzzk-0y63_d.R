# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: sequential plant number (1-10) sampled within each plot
# cmd_infection_type: cassava mosaic transmission mode ("healthy", "cutting-borne", "whitefly-borne", or raw "1")
# typhlodromalus_aripo: presence (TRUE/FALSE) of predatory mite Typhlodromalus aripo on plant apex

carob_script <- function(path) {

"
Cassava clonal evaluation in Cameroon, 2011

RTB is a partnership collaboration of five research centers, led by the International Potato Center, with decades of experience in these crops on different continents, including four CGIAR research centers (Bioversity International, the International Center for Tropical Agriculture, the International institute of Tropical Agriculture and the International Potato Center) and the French Agricultural Research Centre for International Development (CIRAD). By working with more than 360 other partners, these five centers mobilize complementary expertise and resources; avoid duplication of efforts; and create synergies to increase the benefits of their research for smallholder farmers, consumers and other stakeholders.
"

	issues <- "
	Likely data-entry errors kept as reported: 5 rows (SN 4166-4170) have CMD_Sev 6-10 (Excel autofill of Plant 6-10 on healthy plants); 10 rows (SN 4261-4270) shift Sooty_Mould/CGM/SWF left by one column (Sooty_Mould 70-450); 10 rows (SN 3891-3900) have CMD_Inf = \"1\".
	Sooty_Mould mixes 1-3 severity scores (Sep 2010-Mar 2011) with 0/1 presence coding (May-Jul 2011); kept as recorded in disease_severity without severity_scale.
	Six plot-date blocks (60 rows) plus 4 single plants appear twice on the same date with different counts; all preserved via sample_id (raw SN).
	SWF (Aleurodicus dispersus) is 0/1 presence/absence stored in pest_incidence (other pests are counts per plant).
	"

	notes <- "
	On-farm cassava clonal evaluation (24 clones x 3 replicates x 10 plants) at Babessi, Northwest Cameroon, across 9 dates (1 Sep 2010 to 20 Jul 2011; no root/shoot yield recorded).
	Dates are M/D/Y (e.g. 10/19/2010); coordinates (05°58.831 N, 010°32.542 E; elevation 1175 m) are degrees and decimal minutes converted to decimal degrees (geo_uncertainty = 10 m).
	Variety case variants (achacha, lmr, tme 419, tme 693) and single-plot/Excel-autofill typos (THE/TMS 693 -> TME 693, 98/00002 -> 98/0002, 01/0037 -> 01/0034, 98/0181 -> 98/0581, 98/132 -> 98/2132, 96/0326 -> 92/0326, 01/0099..01/0107 -> 01/0098) are aligned to the 24 clones (verified 1-to-1 against missing Date x Rep slots).
	d holds 72 unique plots (plot_id = variety_rep); long holds all plant-date disease and pest records keyed by plot_id, date, sample_id (raw SN), and plant_number.
	Diseases in long: cassava mosaic (CMD_Sev, 1-5 + cmd_infection_type decoded h/c/w = healthy/cutting-borne/whitefly-borne), cassava anthracnose (CAD_Sev, 1-5), cassava bacterial blight (CBB_Sev, 1-5), and sooty mould (Sooty_Mould).
	Pests in long: Bemisia tabaci (pest_incidence = Adult_WF, pest_severity = WF_damage 1-5), Bemisia tabaci nymph stages (normal, yellow parasitized, black parasitized in pest_incidence), Mononychellus tanajoa (pest_incidence = CGM, plus predator typhlodromalus_aripo TRUE/FALSE), and Aleurodicus dispersus (SWF 0/1 presence/absence in pest_incidence).
	Tot_Nym equals NN_WF + YN_WF + BN_WF (not Adult_WF), so the dictionary swap between Adult_WF and NN_WF is ignored; PAR (= YN_WF + BN_WF) and Perc_PAR (= 100 * PAR / Tot_Nym) are exact derived columns.
	Missing: yield, yield_moisture, planting_date, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer: not recorded in this pest/disease screening file.
	Not processed: Size: field size (constant 2500 on every row, unit unstated).
	Not processed: Age: plant age (3-14 across sampling dates, likely months after planting, unit unstated).
	Not processed: Tot_Nym, PAR, Perc_PAR: exact arithmetic derivations from NN_WF, YN_WF, and BN_WF.
	Not processed: metadata.csv: column dictionary, not an observation table.
	"

	uri <- "doi:10.25502/xzzk-0y63/d"
	group <- "varieties_cassava"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "RTB",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity; pest_incidence; pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "data-on-babessi-clones-aug11_apollin-fotso.csv"]
	r <- read.csv(text=readLines(f, encoding="latin1", warn=FALSE), na.strings=c("", "NA"))

	# Convert degrees and decimal minutes (e.g. "05°58.831") to decimal degrees
	decmin <- function(x) {
		x <- trimws(x)
		deg <- as.numeric(sub("[^0-9].*$", "", x))
		mins <- as.numeric(sub("^[0-9]+[^0-9]+", "", x))
		round(deg + mins / 60, 5)
	}

	# Standardize case variants and verified single-plot/Excel-autofill clone typos
	vfix <- c(
		"achacha" = "Achacha",
		"lmr" = "LMR",
		"tme 419" = "TME 419",
		"tme 693" = "TME 693",
		"THE 693" = "TME 693",
		"TMS 693" = "TME 693",
		"98/00002" = "98/0002",
		"01/0037" = "01/0034",
		"98/0181" = "98/0581",
		"98/132" = "98/2132",
		"96/0326" = "92/0326",
		"01/0099" = "01/0098",
		"01/0100" = "01/0098",
		"01/0101" = "01/0098",
		"01/0102" = "01/0098",
		"01/0103" = "01/0098",
		"01/0104" = "01/0098",
		"01/0105" = "01/0098",
		"01/0106" = "01/0098",
		"01/0107" = "01/0098"
	)
	var <- trimws(as.character(r$Variety))
	hit <- var %in% names(vfix)
	var[hit] <- unname(vfix[var[hit]])

	repn <- as.integer(r$Repetition)
	pid <- paste(var, repn, sep="_")
	sdate <- as.character(as.Date(r$Date, "%m/%d/%Y"))
	sid <- as.character(r$SN)
	pnum <- as.integer(r$Plant)

	# Plot-level table (72 unique plots: 24 clones x 3 replicates)
	up <- !duplicated(pid)
	d <- data.frame(
		country = "Cameroon",
		adm1 = "Nord-Ouest",
		adm2 = "Ngo-Ketunjia",
		location = "Babessi",
		trial_id = "Babessi_2010",
		plot_id = pid[up],
		latitude = decmin(r$Latitude[up]),
		longitude = decmin(r$Longitude[up]),
		elevation = r$Elevation[up],
		geo_uncertainty = 10,
		geo_from_source = TRUE,
		variety = var[up],
		treatment = var[up],
		rep = repn[up],
		crop = "cassava",
		yield_part = "roots",
		stress = "pests;disease",
		on_farm = TRUE,
		is_survey = FALSE
	)

	inf_map <- c("h" = "healthy", "c" = "cutting-borne", "w" = "whitefly-borne", "1" = "1")

	# Disease records in long format (4 diseases per plant-date observation)
	dl_cmd <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		disease = "cassava mosaic",
		disease_severity = as.character(r$CMD_Sev),
		severity_scale = "1-5",
		cmd_infection_type = unname(inf_map[trimws(as.character(r$CMD_Inf))])
	)
	dl_cmd <- dl_cmd[!is.na(dl_cmd$disease_severity) | !is.na(dl_cmd$cmd_infection_type), ]

	dl_cad <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		disease = "cassava anthracnose",
		disease_severity = as.character(r$CAD_Sev),
		severity_scale = "1-5"
	)
	dl_cad <- dl_cad[!is.na(dl_cad$disease_severity), ]

	dl_cbb <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		disease = "cassava bacterial blight",
		disease_severity = as.character(r$CBB_Sev),
		severity_scale = "1-5"
	)
	dl_cbb <- dl_cbb[!is.na(dl_cbb$disease_severity), ]

	dl_sm <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		disease = "sooty mould",
		disease_severity = as.character(r$Sooty_Mould)
	)
	dl_sm <- dl_sm[!is.na(dl_sm$disease_severity), ]

	# Pest records in long format (whitefly adults/nymphs, cassava green mite, spiralling whitefly)
	dl_wf <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		pest_species = "Bemisia tabaci",
		pest_incidence = as.integer(r$Adult_WF),
		pest_severity = as.character(r$WF_damage),
		severity_scale = ifelse(is.na(r$WF_damage), NA_character_, "1-5")
	)
	dl_wf <- dl_wf[!is.na(dl_wf$pest_incidence) | !is.na(dl_wf$pest_severity), ]

	dl_nn <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		pest_species = "Bemisia tabaci normal nymphs",
		pest_incidence = as.integer(r$NN_WF)
	)
	dl_nn <- dl_nn[!is.na(dl_nn$pest_incidence), ]

	dl_yn <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		pest_species = "Bemisia tabaci yellow parasitized nymphs",
		pest_incidence = as.integer(r$YN_WF)
	)
	dl_yn <- dl_yn[!is.na(dl_yn$pest_incidence), ]

	dl_bn <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		pest_species = "Bemisia tabaci black parasitized nymphs",
		pest_incidence = as.integer(r$BN_WF)
	)
	dl_bn <- dl_bn[!is.na(dl_bn$pest_incidence), ]

	dl_cgm <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		pest_species = "Mononychellus tanajoa",
		pest_incidence = as.integer(r$CGM),
		typhlodromalus_aripo = as.logical(r$T_aripo)
	)
	dl_cgm <- dl_cgm[!is.na(dl_cgm$pest_incidence) | !is.na(dl_cgm$typhlodromalus_aripo), ]

	dl_swf <- data.frame(
		plot_id = pid, date = sdate, sample_id = sid, plant_number = pnum,
		pest_species = "Aleurodicus dispersus",
		# SWF is 0/1 presence/absence per plant
		pest_incidence = as.integer(r$SWF)
	)
	dl_swf <- dl_swf[!is.na(dl_swf$pest_incidence), ]

	dlong <- carobiner::bindr(dl_cmd, dl_cad, dl_cbb, dl_sm, dl_wf, dl_nn, dl_yn, dl_bn, dl_cgm, dl_swf)

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
