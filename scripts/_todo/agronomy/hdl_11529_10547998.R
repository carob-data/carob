# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
4.5-Rabi (winter) crops-all nodes-Alternative cropping systems trial-Choochbehar-West Bengal

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to exiting systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	The crop codes are not explained. M must be mustard (0.6 t/ha, 38 INR/kg) in all systems with yields below 1 t/ha.
	There are no coordinates in the workbook. The centroid of the district is used.
"

notes <- "
	Farmers' fields with different cropping systems, for one year (2015-16).
	R: rice, W: wheat, L: lentil, M: maize or mustard (see issues), J: jute, B: boro rice (same price as rice).
	Yields were computed from the kg per bigha (1333 m2). Yield of jute is the yield of dry fiber.
	Most farmers have two systems with the same rice and third crop. That crop has one record.
	The sheet 'stat' has the yields of the rabi crops in the column for rice; it was not used.
	MISSING: dates, fertilizer, varieties, moisture, plot size, and tillage.
	NOT PROCESSED: workbook 2016-17, that has no yields, only costs and returns.
"

	uri <- "hdl:11529/10547998"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; UBKV",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "crop_rotation",
		response_vars = "yield",
		carob_completion = 80,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[grepl("2015-16", basename(ff))]
	r <- as.data.frame(carobiner::read.excel(f, sheet="CROPPING SYSTEM", col_types="text"))
	# repeated names of columns are for the kharif, rabi and pre-kharif (kharif 1) crop
	names(r) <- gsub("[.][.][.][0-9]*$", "", names(r))
	r <- r[!is.na(r$"Cropping systems"), ]
	# the names of the farmers are only used to number them
	farmer <- as.integer(factor(r$"NAME OF THE FARMER", unique(r$"NAME OF THE FARMER")))
	crops <- do.call(rbind, strsplit(paste0(r$"Cropping systems", "-"), "-") |> lapply(\(x) x[1:3]))
	yields <- sapply(r[grep("^YIELD OF", names(r))], as.numeric)
	prices <- sapply(r[grep("^FARM GATE PRICE", names(r))[1:3]], as.numeric)
	costs <- sapply(r[grep("^COST OF CULTIVATION", names(r))], as.numeric)

	d <- data.frame(
		field_id = as.character(farmer),
		treatment = r$"Cropping systems",
		crop = c(crops),
		season = rep(c("kharif", "rabi", "early wet"), each=nrow(r)),
		planting_date = rep(c("2015", "2015", "2016"), each=nrow(r)),
		yield = c(yields) * 7.5,           # one bigha is 1333 m2
		crop_price = c(prices),
		variable_cost = c(costs) * 7.5
	)
	d <- d[!is.na(d$yield), ]
	d$season[d$crop == "B"] <- "boro"
	## M is maize if the yield is 6 t/ha, and mustard if it is 0.6 t/ha
	name <- c(R="rice", W="wheat", M="maize", L="lentil", J="jute", B="rice")
	mustard <- d$crop == "M" & d$yield < 1000
	d$crop <- as.vector(name[d$crop])
	d$crop[mustard] <- "mustard"
	d$crop_rotation <- sapply(strsplit(d$treatment, "-"), \(x) paste(name[x], collapse=";"))
	i <- paste(d$field_id, d$treatment) %in% paste(d$field_id, d$treatment)[mustard]
	d$crop_rotation[i] <- gsub("maize", "mustard", d$crop_rotation[i])

	## the rice and the third crop of a farmer are repeated for the second system of that farmer
	first <- !duplicated(d[c("field_id", "season", "crop", "yield")])
	i <- paste(d$field_id, d$season) %in% paste(d$field_id, d$season)[!first]
	d[i, c("treatment", "crop_rotation")] <- NA
	d <- d[first, ]

	d$country <- "India"
	d$adm1 <- "West Bengal"
	d$adm2 <- "Cooch Behar"
	d$location <- "Cooch Behar"
	d$latitude <- 26.324
	d$longitude <- 89.448
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000

	d$trial_id <- "Cooch Behar_2015-16"
	d$plot_id <- paste(d$trial_id, d$field_id, ifelse(is.na(d$treatment), "all", d$treatment), sep="_")
	d$field_id <- paste(d$location, d$field_id, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$yield_part <- c(rice="grain", wheat="grain", maize="grain", lentil="seed", mustard="seed", jute="stems")[d$crop]
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
	d$currency <- "INR"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
