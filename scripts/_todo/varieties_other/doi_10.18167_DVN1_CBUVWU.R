# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# bunch_weight: bunch weight at harvest, kg/plant (BW).
# flowering_height: pseudostem height at flowering, cm (Htf).
# flowering_girth: pseudostem girth at 50 cm at flowering, cm (G50f).
# flowering_leaves: living leaves at flowering (NLLf).
# flowering_emitted_leaves: emitted leaves at flowering (NELf).
# flowering_emitted_leaf_area: total emitted leaf area at flowering, m2 (TEFAf).
# flowering_green_area: green area at flowering, m2 (GAf).
# harvest_leaves: living leaves at harvest (NLLh).
# harvest_green_area: green area at harvest, m2 (GAh).
# hands: number of hands on the bunch (NHB).
# fingers: number of fingers on the bunch (NFB).
# plant_position: plant position within the elementary plot (Pos).
# exp_plot: elementary plot number (Plot).
# pseudostem_girth: girth at 50 cm on the 15-day series, cm (G50).
# emitted_leaves: emitted leaves on that date (NEL).
# living_leaves: living leaves on that date (NLL).
# emitted_leaf_area: emitted leaf area, m2 (ELA).
# green_leaf_area: green foliar area, m2 (GFA).

carob_script <- function(path) {

"
The 'Plantain-Optim' dataset: growth, development and yield of 405 plantains

The 'Plantain-Optim' dataset contains growth, development and yield data of 405 plantain every 15 days from planting to harvest. These data represent 9 plantain varieties, included 5 natural plantains (Essong, Batard, French clair, Mbouroukou n°3 and Big Ebanga) and 4 plantain-like hybrids (CRBP39, FHIA21, DD248, DC535). These data come from the 'Optim' experiment conducted at CARBAP station (Cameroon) from 2009 to 2011.
"

	issues <- "
	No plant density or plot area, so bunch weight kept as kg/plant (no yield kg/ha).
	Fertilizer and irrigation not stated in captions; irrigated left NA.
	Plantain harvest_date often >366 days after planting (write_files datespan warning).
	Fingers per hand (NFH1-NFH13) and thermal-time columns not processed.
	"

	notes <- "
	CARBAP station, Njombé, Littoral, Cameroon. On-station Optim trial; planting 2009-06-29 (Dataverse collection start).
	Nine varieties: five natural plantains and four hybrids (CRBP39, FHIA21, DD248, DC535).
	Bunch weight is kg/plant; plant density not in files, so yield kg/ha is not computed.
	Mother-plant growth every 15 days is the long table (height cm; girth cm at 50 cm; leaf area m2).
	Group codes Frh/Fre/Fah/Hyb mapped to French / False Horn / hybrid in variety_traits.
	Not processed: optim_mp-leaves-length.txt and optim_mp-leaves-width.txt (one column per leaf rank).
	Not processed: optim_sucker-growth.txt (sucker height/girth/leaves every 15 days).
	Not processed: NFH1-NFH13 (fingers per hand). FHP2, PHP2, F1FP, F1F2P, F2FP (thermal time / intervals).
	"

	uri <- "doi:10.18167/DVN1/CBUVWU"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.dib.2018.01.065",
		project = "Optim",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "bunch_weight;flowering_days;harvest_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "optim_mp-harvest.txt"]
	f2 <- ff[basename(ff) == "optim_mp-flowering.txt"]
	f3 <- ff[basename(ff) == "optim_mp-growth.txt"]

	r1 <- read.delim(f1, na.strings = "NA", check.names = FALSE)
	# Flowering file is UTF-16; harvest and growth are not.
	r2 <- read.delim(f2, fileEncoding = "UTF-16LE", na.strings = "NA", check.names = FALSE)
	r3 <- read.delim(f3, na.strings = "NA", check.names = FALSE)
	names(r1) <- trimws(names(r1))
	names(r2) <- trimws(names(r2))
	names(r3) <- trimws(names(r3))

	# Codes follow the description: hybrids are CRBP39, DC535, DD248, FHIA21.
	vname <- c(BA = "Batard", BE = "Big Ebanga", ES = "Essong", FC = "French clair",
		MB = "Mbouroukou n°3", CR = "CRBP39", DC = "DC535", DD = "DD248", FH = "FHIA21")
	# Plantain morphological subgroups in the file.
	gtrait <- c(Frh = "French", Fre = "French", Fah = "False Horn", Hyb = "hybrid")

	i2 <- match(r1$Plant, r2$Plant)

	d <- data.frame(
		trial_id = "CARBAP_2009",
		plot_id = as.character(r1$Plant),
		exp_plot = as.integer(r1$Plot),
		plant_position = as.integer(r1$Pos),
		variety = unname(vname[r1$Var]),
		variety_type = ifelse(r1$Type == "Nat", "natural", "hybrid"),
		variety_traits = unname(gtrait[r1$Group]),
		treatment = unname(vname[r1$Var]),
		# Dataverse dateOfCollectionStart
		planting_date = "2009-06-29",
		flowering_days = as.numeric(r2$PFP[i2]),
		flowering_height = as.numeric(r2$Htf[i2]),
		flowering_girth = as.numeric(r2$G50f[i2]),
		flowering_leaves = as.numeric(r2$NLLf[i2]),
		flowering_emitted_leaves = as.numeric(r2$NELf[i2]),
		flowering_emitted_leaf_area = as.numeric(r2$TEFAf[i2]),
		flowering_green_area = as.numeric(r2$GAf[i2]),
		harvest_days = as.numeric(r1$PHP1),
		harvest_leaves = as.numeric(r1$NLLh),
		harvest_green_area = as.numeric(r1$GAh),
		bunch_weight = as.numeric(r1$BW),
		hands = as.numeric(r1$NHB),
		fingers = as.numeric(r1$NFB),
		country = "Cameroon",
		adm1 = "Littoral",
		location = carobiner::fix_name("Njombé", "title"),
		# CARBAP station, Njombé
		latitude = 4.583,
		longitude = 9.650,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "Google Maps (CARBAP Njombé)",
		crop = "plantain",
		yield_part = "fruit",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d$harvest_date <- as.character(as.Date(d$planting_date) + d$harvest_days)

	# Growth file uses the Excel token #N/A.
	num <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA", "#N/A")] <- NA_character_
		as.numeric(x)
	}
	dlong <- data.frame(
		trial_id = "CARBAP_2009",
		plot_id = as.character(r3$Plant),
		DAP = as.integer(num(r3$DAP)),
		plant_height = num(r3$Ht),
		pseudostem_girth = num(r3$G50),
		emitted_leaves = num(r3$NEL),
		living_leaves = num(r3$NLL),
		emitted_leaf_area = num(r3$ELA),
		green_leaf_area = num(r3$GFA)
	)
	dlong <- dlong[!is.na(dlong$DAP), ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
