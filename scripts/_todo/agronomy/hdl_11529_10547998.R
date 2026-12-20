# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# component_code: single-letter crop code for this season in the cropping-system label
# cropping_system: full cropping-system treatment code (e.g. R-W-J, R-M, R-L-B)


carob_script <- function(path) {

"
Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to exiting systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

	issues <- "
	Letter \"B\" in R-L-B and R-M-B is undefined in both workbooks (crop left NA).
	Letter \"M\" in R-M-J and R-M-B has ~0.6 t/ha rabi yield at ~38 Rs/kg (unlike ~6 t/ha maize in R-M); crop left NA (likely mustard).
"

	notes <- "
	On-farm SRFSI alternative cropping-system trials in Cooch Behar, West Bengal, India (2015-16); Cooch Behar centroid (26.324, 89.448) assigned (geo_from_source = FALSE).
	System letters (R = rice, W = wheat, M = maize in R-M, L = lentil, J = jute) taken from 2016-17 CSE-2017 sheet; jute yield_part mapped to \"stems\".
	Yields t/ha x 1000 -> kg/ha; farm-gate price kept in INR/kg; zero-yield empty third-season cells in two-crop systems omitted.
	Missing: Fertilizer rates, exact planting/harvest dates, and grain moisture not reported.
	Not processed: 2015-16 Sheet1 and stat (pivot/duplicate copies), AUD costs/returns, 2016-17 CSE-2017/Cal-syst (no yields), and 2016-17 Incrop-17 (mixed layouts, vegetable returns).
"

	uri <- "hdl:11529/10547998"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; UBKV",
		publication = NA,
		project = "SRFSI",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "cropping_system",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Rabi crops 2015-16-ACST-All nodes-Chochbehar.xlsx"]
	r <- carobiner::read.excel(f, sheet="CROPPING SYSTEM")
	r <- r[!is.na(r$`Cropping systems`), ]

	# Letters named in CSE-2017 in the 2016-17 workbook.
	known <- c(R="rice", W="wheat", M="maize", L="lentil", J="jute")
	part <- c(rice="grain", wheat="grain", maize="grain", lentil="seed", jute="stems")
	sys <- trimws(as.character(r$`Cropping systems`))
	bits <- strsplit(sys, "-", fixed=TRUE)
	farmer <- trimws(as.character(r$`NAME OF THE FARMER`))
	ycol <- c("GY (t ha-1)-kharif", "GY (t ha-1)-rabi", "GY (t ha-1)-kharif 1")
	pcol <- c("FARM GATE PRICE (RS./KG)...5", "FARM GATE PRICE (RS./KG)...10", "FARM GATE PRICE (RS/KG)")
	sname <- c("kharif", "rabi", "early wet")

	blocks <- vector("list", 3)
	for (i in 1:3) {
		letter <- vapply(bits, function(z) if (length(z) >= i) z[i] else NA_character_, "")
		y <- as.numeric(r[[ycol[i]]])
		keep <- !is.na(letter) & !is.na(y)
		crop <- unname(known[letter])
		# M is maize in the two-crop system R-M. In R-M-J and R-M-B the rabi yield and price do not match that maize.
		crop[letter == "M" & sys != "R-M"] <- NA_character_
		yp <- unname(part[crop])
		price <- as.numeric(r[[pcol[i]]])
		blocks[[i]] <- data.frame(
			country = "India",
			adm1 = "West Bengal",
			adm2 = "Cooch Behar",
			location = "Cooch Behar",
			latitude = 26.324,
			longitude = 89.448,
			trial_id = "Cooch Behar 2015-16",
			plot_id = paste(farmer, sys),
			season = sname[i],
			treatment = sys,
			component_code = letter,
			crop = crop,
			yield_part = yp,
			yield = y * 1000,
			crop_price = price,
			currency = "INR",
			on_farm = TRUE,
			is_survey = FALSE,
			geo_from_source = FALSE
		)
		blocks[[i]] <- blocks[[i]][keep, ]
	}

	d <- carobiner::bindr(blocks[[1]], blocks[[2]], blocks[[3]])
	d$record_id <- as.integer(seq_len(nrow(d)))

	d$cropping_system <- d$treatment
	d$geo_uncertainty <- 15000
	d$geo_source <- "gazetteer"
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
