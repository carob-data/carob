# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Most data are copies: the 2015-16 samples are those of Rangpur (hdl:11529/10548002), and the dates and management
# of 2016-17 are those of Malda (hdl:11529/10548006). 66 maize yields of 2016-17 (Cooch Behar) are in no other dataset,
# but these are not trusted either, because most of the other data are copies from other sites.

carob_script <- function(path) {

"
5.5-Rabi (winter) crops-all nodes- Inter-cropping trial -Choochbehar-West Bengal

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to exiting systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	Most of the data are copies from other trials and were not used. Only the grain samples of maize in 2016-17 are unique.
	It is not known if these grain samples can be trusted. The dataset could be rejected.
"

notes <- "
	Maize with leafy vegetables, and sole maize. Only the grain yield for 2016-17 and the amounts of fertilizer were used.
	2015-16 was not used: all biomass samples are 4.5 times those of Rangpur (hdl:11529/10548002),
	grain samples are multiples of each other or of other plots, and most intercrop samples are the same as in Rangpur.
	2016-17: the dates, varieties, irrigation and pesticides are those of Malda (hdl:11529/10548006), row by row.
	The biomass and intercrop samples of 2016-17 are those of 2015-16, for other plots and crops.
	Yield is the mean of three samples of 9 m2, because the formula in the workbook has the mean of several plots.
	P2O5 and K2O were converted to P and K. The product with 20% boron is assumed to be Solubor.
	MISSING: coordinates (the centroid of the district is used), planting dates, and moisture.
	NOT PROCESSED: yields of the intercrops, labour, and all data that were copied.
"

	uri <- "hdl:11529/10548005"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; UBKV",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops",
		response_vars = "yield",
		carob_completion = 60,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	# There is one workbook per season and node (or for all nodes together), with one sheet per topic.
	# In all sheets, the header starts with "Year" and the plots are listed in the same order.
	# This function returns the rows with plots, with the text of the (one or two) header rows as names.
	get_sheet <- function(f, topic) {
		s <- grep(topic, readxl::excel_sheets(f), value=TRUE, ignore.case=TRUE)
		if (length(s) == 0) return(NULL)
		r <- as.data.frame(carobiner::read.excel(f, sheet=s[length(s)], col_names=FALSE, col_types="text", na=c("", "NA"), n_max=400))
		r[] <- lapply(r, \(x) gsub("[[:space:]]+", " ", trimws(x)))
		first <- which(r[[1]] %in% c("Year"))[1]
		plots <- grep("^20[0-9][0-9]", r[[1]])
		header <- apply(r[first:(plots[1]-1), ], 2, \(x) paste(x[!is.na(x)], collapse="_"))
		r <- r[plots, ]
		names(r) <- header
		r
	}

	f <- ff[grepl("2016-17", basename(ff))]
	r <- get_sheet(f, "Grain Harvest")
	ferts <- get_sheet(f, "Fertilizer am")
	price <- get_sheet(f, "farm gate")

	d <- data.frame(
		location = carobiner::fix_name(r[[6]], "title"),
		treatment = r[[9]],
		crop = "maize",
		intercrops = tolower(gsub("Maize\\+|Sole Maize", "", r[[9]])),
		plot_area = as.numeric(r[[11]]),
		row_spacing = as.numeric(r[[15]]) * 100,
		# three samples (g) of 9 m2
		yield = rowMeans(sapply(r[17:19], as.numeric)) / 9 * 10,
		crop_price = as.numeric(price[[12]])
	)
	d$intercrops[d$intercrops == ""] <- NA
	d$intercrops <- gsub("napashak", "napa shak", d$intercrops)
	d$intercrops <- gsub("coriander", "cilantro", d$intercrops)

	## fertilizer (g/plot): NPK 10-26-26, boron (20%), urea, KCl, and boron
	kgha <- sapply(ferts[c(17, 24, 31, 38, 45)], as.numeric) * 10 / d$plot_area
	d$fertilizer_type <- "NPK;urea;KCl;Solubor"
	d$N_fertilizer <- kgha[,1] * 0.10 + kgha[,3] * 0.46
	d$P_fertilizer <- kgha[,1] * 0.26 / 2.29
	d$K_fertilizer <- (kgha[,1] * 0.26 + kgha[,4] * 0.60) / 1.2051
	d$B_fertilizer <- (kgha[,2] + kgha[,5]) * 0.20

	d$country <- "India"
	d$adm1 <- "West Bengal"
	d$adm2 <- "Cooch Behar"
	d$latitude <- 26.324
	d$longitude <- 89.448
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$season <- "rabi"
	d$planting_date <- "2016"
	d$crop_rotation <- ifelse(is.na(d$intercrops), "rice;maize", paste0("rice;maize_", d$intercrops))

	## the plots of a farmer start with sole maize (site numbers are not unique)
	d$field_id <- cumsum(d$treatment == "Sole Maize")
	d$location <- ave(d$location, d$field_id, FUN=\(x) x[1])
	d$trial_id <- paste(d$location, "2016-17", sep="_")
	d$plot_id <- paste(d$trial_id, d$field_id, 1:nrow(d), sep="_")
	d$field_id <- paste(d$location, d$field_id, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$currency <- "INR"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
