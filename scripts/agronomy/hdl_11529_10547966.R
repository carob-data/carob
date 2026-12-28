# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to existing systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers."

issues <- "
	Rows with missing yield, and three plots without a crop (yield is zero, no planting date), are dropped.
	The five samples of a plot are nearly always the same fractions of their mean. They were probably computed from the yield of the plot.
	The biomass of 2016-17 was computed with a fixed harvest index (for example, 0.398 for all maize in Dogachi). It is not used.
	Urea on one plot in Udaynagar (site 11, 2016-17) is 1050 kg/ha, probably a typing error. N is not given.
	Maize yields in Katheli for 2015-16 are high (up to 15.3 t/ha).
"

notes <- "
	The sheets of a workbook have the same plots in the same order, and are combined by row. Some sheets have no node name, and a site can have the same treatment twice.
	The coordinates are the mean of the sites of the same node in hdl:11529/10547958 (rice in the same trials).
	Biomass and straw are sun-dried.
	N, P and K were computed from the products and amounts of all applications, with standard grades, because the totals in the workbooks leave out some of them.
	Urea+MOP in Tikapatti (2015-16) is taken as half urea and half MOP, as in the totals of the workbook.
	Zinc sulphate was used on 45 plots; the zinc content is not known, and Zn_fertilizer is not given.
	Fixed shifted treatcode/treatname lookup (previously 22 codes vs 21 names, shifting all treatments from UPTR-ZTW onward) and added land_prep_method derived from treatment tillage codes (CT -> conventional, ZT -> none, UP -> not puddled).
	Fixed day/month swap in Katheli_2 CTM planting_date (2014-04-12 -> 2014-12-04, matching Katheli_2 ZTM and Katheli_321 harvested 2015-05-27) and Excel serial date origin to 1899-12-30.
	duplicate_of: the maize of the intercropping trial (25 plots, 2015-16) is also in hdl:11529/10548004, that has the intercrops and more variables.
"

	uri <- "hdl:11529/10547966"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project = NA,
		publication = "doi:10.1016/j.fcr.2019.04.005",
		data_organization = "CIMMYT; BAUB",
		data_type = "on-farm experiment",
		carob_contributor = "Mitchelle Njukuya",
		carob_LLM = "Claude Opus 5.6",
		carob_effort = NA,
		carob_date = "2024-04-25",
		response_vars = "yield",
		related_to = "overlaps:hdl_11529_10548004",
		treatment_vars = "land_prep_method;intercrops"
	)

	# N, P and K in kg/ha for each plot, from the products and amounts (g/plot) of all applications.
	# The totals in the workbooks leave out applications. Standard grades are used because some grades are missing or
	# are those of another product. "0.435" is 10:26:26 (NPK) that Excel read as a time
	get_npk <- function(f) {
		r <- as.data.frame(carobiner::read.excel(f, sheet="6 - Fertilizer amounts ", col_names=FALSE, col_types="text"))
		plots <- grep("^20[0-9]{2}", r[[1]])
		header <- apply(r[1:(plots[1]-1), ], 2, \(x) paste(x[!is.na(x)], collapse="_"))
		r <- r[plots, ]
		area <- as.numeric(r[[grep("Plot size", header)[1]]])
		grades <- list(urea=c(46, 0, 0), DAP=c(18, 46, 0), TSP=c(0, 46, 0), SSP=c(0, 16, 0), KCl=c(0, 0, 60), NPK=c(10, 26, 26),
			# the total in the workbook is for half of each
			mix=c(23, 0, 30))
		npk <- matrix(0, nrow(r), 3)
		for (i in grep("Product used", header)) {
			product <- tolower(trimws(r[[i]]))
			type <- rep(NA, nrow(r))
			type[grepl("urea", product)] <- "urea"
			type[grepl("dap", product)] <- "DAP"
			type[grepl("tsp", product)] <- "TSP"
			type[grepl("ssp", product)] <- "SSP"
			type[grepl("mop|muriate", product)] <- "KCl"
			type[grepl("^[0-9.]+$|n:p:k|10-26-26", product)] <- "NPK"
			type[grepl("urea.*mop", product)] <- "mix"
			kgha <- suppressWarnings(as.numeric(r[[i+5]])) * 10 / area
			# if the amount is missing (NA), the nutrients in that product are not known
			for (j in which(!is.na(type) & !is.infinite(kgha))) {
				g <- grades[[type[j]]]
				npk[j, g > 0] <- npk[j, g > 0] + kgha[j] * g[g > 0] / 100
			}
		}
		# nothing recorded
		npk[rowSums(npk, na.rm=TRUE) == 0, ] <- NA
		data.frame(N_fertilizer = npk[, 1], P_fertilizer = npk[, 2] / 2.29, K_fertilizer = npk[, 3] / 1.2051)
	}

	## process all Wheat and Maize - Purnea files
	proc_data <- function(f) {
		suppressWarnings(r1 <- carobiner::read.excel.hdr(f, sheet = "4- Stand counts & Phenology", skip = 4, hdr = 3))
		colnames(r1) <- gsub("Date.of.harvest.dd.mm.yy", "Datw.of.harvest.dd.mm.yy", colnames(r1))
		colnames(r1) <- gsub("X.6", "Node", colnames(r1))

		r1 <- r1[!is.na(r1$Tmnt), ]
		d1 <- data.frame(
			year = gsub("^.*(20[0-9]{2}-[0-9]{2}).*$", "\\1", basename(f)),
			treatment = r1$Tmnt,
			trial_id = paste0(r1$Node, "_", r1$Site.No),
			location = r1$Node,
			variety = r1$Variety,
			row_spacing = r1$Row.spacing.cm,
			crop = tolower(r1$Crop),
			planting_date = as.character(r1$Date.of.seeding.dd.mm.yy),
			harvest_date = as.character(r1$Datw.of.harvest.dd.mm.yy)
		)
		if (d1$location[1] == "Rabi maize") {
			d1$location <- r1$Site.No.Unique.farmer.ID
		}

		r2 <- carobiner::read.excel.hdr(f, sheet = "6 - Fertilizer amounts ", skip = 4, hdr = 3)

		r2 <- r2[!is.na(r2$Tmnt), ]
		d2 <- data.frame(
			get_npk(f)
		)
		d2$fertilizer_type <- apply(r2[, grep("Application_Product.used", names(r2))], 1,
			\(i) paste(unique(i), collapse = ";"))

		string0 <- readxl::excel_sheets(f)[grep("Grain Harvest", readxl::excel_sheets(f))]
		r3 <- carobiner::read.excel.hdr(f, sheet = string0, skip = 4, hdr = 3)
		colnames(r3) <- gsub("Gy.t.ha|Grain.Yield.t.Ha|Calculation_Grain.Yield.t.ha|Grain.Yield.t.ha",
			"Grain.yield.t.ha", colnames(r3))
		colnames(r3) <- gsub("Biomass.t.ha", "Biomass", colnames(r3))

		if (is.null(r3$Starw.t.ha)) r3$Starw.t.ha <- NA
		# remove rows without a plot
		r3 <- r3[!is.na(r3$Tmnt), ]
		d3 <- data.frame(
			yield = r3$Grain.yield.t.ha * 1000,
			fwy_residue = r3$Starw.t.ha * 1000,
			fwy_total = r3$Biomass * 1000
		)

		# the plots are in the same order in all sheets
		stopifnot(nrow(d1) == nrow(d2), nrow(d1) == nrow(d3), all(r1$Tmnt == r2$Tmnt))
		cbind(d1, d2, d3)
	}

	fx <- grep("xlsx$", ff, value = TRUE)
	dx <- lapply(fx, proc_data)
	d <- do.call(rbind, dx)

	i <- which(substr(d$planting_date, 1, 1) == "4")
	d$planting_date[i] <- as.character(as.Date("1899-12-30") + as.integer(d$planting_date[i]))
	d$planting_date[d$planting_date == "0"] <- NA
	# Katheli_2 CTM has day/month swapped (2014-04-12 vs 2014-12-04 on companion plots)
	d$planting_date[d$trial_id == "Katheli_2" & d$planting_date == "2014-04-12"] <- "2014-12-04"

	i <- which(substr(d$harvest_date, 1, 1) == "4")
	d$harvest_date[i] <- as.character(as.Date("1899-12-30") + as.integer(d$harvest_date[i]))
	d$harvest_date[d$harvest_date %in% c("0", "N/A")] <- NA
	d$harvest_date[d$harvest_date == "14-04-16"] <- "2016-04-14"

	# Derive land_prep_method from rabi crop tillage code before expanding treatment names
	tr_code <- trimws(d$treatment)
	d$land_prep_method <- ifelse(grepl("ZT|ZCTW", tr_code), "none",
		ifelse(grepl("CTM|CTW|FP$", tr_code), "conventional",
		ifelse(grepl("UP", tr_code), "not puddled", "unknown")))

	d$intercrops <- ifelse(tr_code == "Maize+Coriander", "coriander",
		ifelse(tr_code == "Maize+Red Amaranth", "amaranth", "none"))

	treat_map <- c(
		"CTW" = "Conventional tillage wheat",
		"ZTW" = "Zero tillage wheat",
		"CTTPR-CTM" = "Conventional tillage transplanted puddled rice - Conventional tillage maize",
		"CTTPR-CTW" = "Conventional tillage transplanted puddled rice - Conventional tillage wheat",
		"CTTPR-ZTM" = "Conventional tillage transplanted puddled rice - Zero tillage maize",
		"CTTPR-ZTW" = "Conventional tillage transplanted puddled rice - Zero tillage wheat",
		"FP" = "Farmers practice",
		"UPTR-ZTM" = "Unpuddled transplanted rice - Zero tillage maize",
		"UPTR-ZTW" = "Unpuddled transplanted rice - Zero tillage wheat",
		"ZT" = "Zero tillage",
		"ZTDSR-ZTM" = "Zero tillage direct-seeded rice - Zero tillage maize",
		"ZTDSR-ZTW" = "Zero tillage direct-seeded rice - Zero tillage wheat",
		"ZTTPR_ZTW" = "Zero tillage transplanted rice - Zero tillage wheat",
		"CTM" = "Conventional tillage maize",
		"ZTM" = "Zero tillage maize",
		"UPTPR-ZTM" = "Unpuddled transplanted rice - Zero tillage maize",
		"UPTPR-ZTW" = "Unpuddled transplanted rice - Zero tillage wheat",
		"CTPR-ZTW" = "Conventional tillage puddled rice - Zero tillage wheat",
		"CTPTR-CTW" = "Conventional tillage puddled transplanted rice - Conventional tillage wheat",
		"CTPTR-ZTW" = "Conventional tillage puddled transplanted rice - Zero tillage wheat",
		"CTPTR ZCTW" = "Conventional tillage puddled transplanted rice - Zero tillage wheat",
		"UPPTR-ZTW" = "Unpuddled transplanted rice - Zero tillage wheat",
		"Maize+Coriander" = "Maize + coriander",
		"Maize+Red Amaranth" = "Maize + red amaranth",
		"Sole Maize" = "Sole maize"
	)
	m_tr <- unname(treat_map[tr_code])
	d$treatment <- ifelse(!is.na(m_tr), m_tr, tr_code)

	d$country <- "India"
	d$adm1 <- "Bihar"
	d$adm2 <- "Purnia"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$yield_part <- "grain"
	d$fertilizer_type <- gsub("MOP|urea+MOP|Mop|mop", "KCl", d$fertilizer_type)
	d$fertilizer_type <- gsub("Urea|UREA", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("Zinc sulphate", "ZnSO4", d$fertilizer_type)
	d$fertilizer_type <- gsub("\\+", ";", d$fertilizer_type)
	d$crop <- gsub("rabi maize", "maize", d$crop)
	d$location <- gsub("^(Takapati|Tikapati)$", "Tikapatti", d$location)

	# All 5 nodes are in Purnea district, Bihar. Mean of the sites in hdl:11529/10547958
	geo <- data.frame(
		location = c("Puranigarel", "Dogachi", "Katheli", "Tikapatti", "Udaynagar"),
		latitude = c(25.765, 25.862, 25.956, 25.519, 25.562),
		longitude = c(87.212, 87.563, 87.551, 87.200, 87.242)
	)
	d$geo_from_source <- FALSE
	d$geo_source <- "hdl:11529/10547958"
	d$geo_uncertainty <- 3000

	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)
	d <- d[!is.na(d$yield), ]
	# not planted
	d <- d[!(d$yield == 0 & is.na(d$planting_date)), ]
	d$N_fertilizer[which(d$N_fertilizer > 400)] <- NA   # see issues
	# biomass computed with a fixed harvest index
	d$fwy_total[d$year == "2016-17"] <- NA
	d$year <- NULL
	d$yield_isfresh <- TRUE
	d$yield_moisture <- ifelse(d$crop %in% "wheat", 12, NA)   # sun-dried

	d$fertilizer_type <- gsub(";NA|NA", "", d$fertilizer_type)
	d$fertilizer_type[d$fertilizer_type == ""] <- "unknown"

	# the plots of the intercropping trial are also in 10548004, with the same treatment, planting date and yield
	intercrop <- d$treatment %in% c("Sole maize", "Maize + coriander", "Maize + red amaranth")
	d$duplicate_of <- ifelse(intercrop, "hdl_11529_10548004", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


