# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Farmers’ participatory researchers managed long-term trails aimed to improve the productivity, profitability, and sustainability of smallholder agriculture in the EGP by activities carried out to address the objectives:
1. Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation.
2. Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders.
3. Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems. (2018-02-18)"

issues <- "
	The lentil data for 2014-15 (24 plots) are not used. The grain samples are those of 2015-16, in most cases multiplied with 0.95, and with other treatment names.
	Lentil 2015-16: some samples are the same for plots in different fields, for example 1.4 t/ha for one treatment on three farms in Mansai where the other plots have 0.5 to 0.8 t/ha.
	Maize 2015-16 and wheat 2016-17: 13 pairs of plots have the same grain samples.
	14 plots in Durganagar and Mansai have the opposite treatment in hdl:11529/10548010. It is not clear which one is right.
"

notes <- "
	trial_id combines workbook name, node, and site number; rep numbers repeated plots with the same site and treatment within a workbook (including two farmers sharing Patchara site 692 in 2014-15 wheat).
	land_prep_method is for the crop in the data; the treatment name also has the tillage for rice and jute.
	Biomass and grain are sun-dried. The moisture content is not in the data; 12% is given in the paper. It is not known for maize.
	N, P and K were computed from the products and amounts of all applications, with standard grades, because the totals in the workbooks leave out some of them.
	The coordinates of the villages are approximate, and the same as in hdl:11529/10547961.
	duplicate_in: 14 maize plots of 2014-15 are also in hdl:11529/10548010, with the opposite treatment names.
"

	uri <- "hdl:11529/10547969"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		project=NA,
		publication="doi:10.1016/j.fcr.2019.04.005",
		data_organization="CIMMYT;UBKV",
		data_type="on-farm experiment",
		response_vars="yield",
		treatment_vars="land_prep_method;crop_rotation",
		related_to = "overlaps:hdl_11529_10548010",
		carob_contributor="Mitchelle Njukuya",
		carob_LLM="Claude Opus 5.6",
		carob_effort=NA,
		carob_date="2024-05-21"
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
		grades <- list(urea=c(46, 0, 0), DAP=c(18, 46, 0), TSP=c(0, 46, 0), SSP=c(0, 16, 0), KCl=c(0, 0, 60), NPK=c(10, 26, 26))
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

	## process all Wheat, Maize, and Lentil files
	proc_data <- function(f) {
		fid <- sub("\\.xlsx$", "", basename(f))

		suppressWarnings(r1 <- carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=3))
		colnames(r1) <- gsub("Date.of.harvest.dd.mm.yy", "Datw.of.harvest.dd.mm.yy", colnames(r1))

		d1 <- data.frame(
			code=r1$Tmnt,
			trial_id=paste(fid, r1$Node, r1$Site.No, sep="_"),
			location=r1$Node,
			variety=r1$Variety,
			row_spacing=r1$Row.spacing.cm,
			crop=tolower(r1$Crop),
			planting_date=as.character(r1$Date.of.seeding.dd.mm.yy),
			harvest_date=as.character(r1$Datw.of.harvest.dd.mm.yy)
		)
		d1$rep <- as.integer(stats::ave(seq_len(nrow(d1)), d1$trial_id, d1$code, FUN=seq_along))

		r2 <- carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=3)

		d2 <- data.frame(
			code=r2$Tmnt,
			location=r2$Node,
			trial_id=paste(fid, r2$Node, r2$Site.No, sep="_"),
			get_npk(f),
			Zn_fertilizer=r2$ZnSO4.kg.ha,
			B_fertilizer=r2$Boric.acid.kg.ha.1 * 0.1748 # H3BO3 is 17.48% B
		)
		d2$rep <- as.integer(stats::ave(seq_len(nrow(d2)), d2$trial_id, d2$code, FUN=seq_along))

		d2$fertilizer_type <- apply(r2[, grep("Application_Product.used", names(r2))], 1,
			\(i) {
				u <- unique(trimws(as.character(i[!is.na(i)])))
				u <- u[u != ""]
				if (length(u) == 0) NA_character_ else paste(u, collapse="; ")
			})

		r3 <- carobiner::read.excel.hdr(f, sheet="14 - Grain Harvest ", skip=4, hdr=3)
		colnames(r3) <- gsub("Calculation_Calculation_Grain.yield.t.ha|Calculation_Grain.yield.t.ha|Calculation_Grain.Yield.t.ha", "Grain.yield.t.ha", colnames(r3))

		d3 <- data.frame(
			code=r3$Tmnt,
			location=r3$Node,
			trial_id=paste(fid, r3$Node, r3$Site.No, sep="_"),
			yield=r3$Grain.yield.t.ha * 1000,
			fwy_residue=r3$Straw.yield.t.ha * 1000,
			fwy_total=r3$Biomass.t.ha * 1000
		)
		d3$rep <- as.integer(stats::ave(seq_len(nrow(d3)), d3$trial_id, d3$code, FUN=seq_along))

		## merge all
		dd <- merge(d1, d2, by=c("code", "trial_id", "location", "rep"), all.x=TRUE)
		merge(dd, d3, by=c("code", "trial_id", "location", "rep"), all.x=TRUE)
	}

	f0 <- grep("xlsx$", ff, value=TRUE)
	# a copy of the lentil data for 2015-16
	f0 <- f0[!grepl("^Lentil 2014-15", basename(f0))]
	d0 <- lapply(f0, proc_data)
	d <- do.call(rbind, d0)

	d$country <- "India"
	d$adm1 <- "West Bengal"
	d$adm2 <- "Koch Bihar"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$yield_isfresh <- TRUE
	d$yield_moisture <- ifelse(d$crop == "maize", NA, 12)
	d$yield_part <- "grain"
	d$yield_part[d$crop == "lentil"] <- "seed"

	d$fertilizer_type <- gsub("MoP|MOP", "KCl", d$fertilizer_type)
	d$fertilizer_type <- gsub("UREA", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("N:P:K|10-26-26|1899-12-31 10:26:26|:26:26", "NPK", d$fertilizer_type)
	d$fertilizer_type <- gsub("[0-9]|-|:|,", "", d$fertilizer_type)
	d$fertilizer_type <- sapply(strsplit(d$fertilizer_type, ";"), \(x) {
		x <- trimws(x)
		x <- x[!is.na(x) & x != "" & x != "NA"]
		x[grepl("boron", x, ignore.case=TRUE)] <- "Borax"
		x <- unique(x)
		if (length(x) == 0) "unknown" else paste(x, collapse="; ")
	})

	trt <- data.frame(
		code = c("CTTPR-RL-JTJ", "CTTPR-RL-ZTJ", "UPTPR-RL-ZTJ", "CTTPR-CTL-ZTJ", "CTTPR-ZTL-ZTJ",
			"UPTPR-CTL-ZTJ", "UPTPR-ZTL-ZTJ", "CTTPR-CTM", "UPTPR-ZTM", "CTTPR-ZTM", "UPTPR-CTM", "CTTPR-CTW",
			"UPTPR-ZTW", "CTTPR-CTW-ZTJ", "CTTPR-ZTW-ZTJ", "UPTPR-CTW-ZTJ", "UPTPR-ZTW-ZTJ"),
		crop_rotation = c("rice;lentil;jute", "rice;lentil;jute", "rice;lentil;jute", "rice;lentil;jute",
			"rice;lentil;jute", "rice;lentil;jute", "rice;lentil;jute", "rice;maize", "rice;maize", "rice;maize",
			"rice;maize", "rice;wheat", "rice;wheat", "rice;wheat;jute", "rice;wheat;jute", "rice;wheat;jute",
			"rice;wheat;jute"),
		treatment = c(
			"CTTPR-RL-JTJ: conventional tillage transplanted puddled rice; relay lentil; conventional jute",
			"CTTPR-RL-ZTJ: conventional tillage transplanted puddled rice; relay lentil; zero-till jute",
			"UPTPR-RL-ZTJ: unpuddled transplanted rice; relay lentil; zero-till jute",
			"CTTPR-CTL-ZTJ: conventional tillage transplanted puddled rice; conventional lentil; zero-till jute",
			"CTTPR-ZTL-ZTJ: conventional tillage transplanted puddled rice; zero-till lentil; zero-till jute",
			"UPTPR-CTL-ZTJ: unpuddled transplanted rice; conventional lentil; zero-till jute",
			"UPTPR-ZTL-ZTJ: unpuddled transplanted rice; zero-till lentil; zero-till jute",
			"CTTPR-CTM: conventional tillage transplanted puddled rice; conventional maize",
			"UPTPR-ZTM: unpuddled transplanted rice; zero-till maize",
			"CTTPR-ZTM: conventional tillage transplanted puddled rice; zero-till maize",
			"UPTPR-CTM: unpuddled transplanted rice; conventional maize",
			"CTTPR-CTW: conventional tillage transplanted puddled rice; conventional wheat",
			"UPTPR-ZTW: unpuddled transplanted rice; zero-till wheat",
			"CTTPR-CTW-ZTJ: conventional tillage transplanted puddled rice; conventional wheat; zero-till jute",
			"CTTPR-ZTW-ZTJ: conventional tillage transplanted puddled rice; zero-till wheat; zero-till jute",
			"UPTPR-CTW-ZTJ: unpuddled transplanted rice; conventional wheat; zero-till jute",
			"UPTPR-ZTW-ZTJ: unpuddled transplanted rice; zero-till wheat; zero-till jute"),
		# relay (RL) and zero tillage (ZT) or conventional tillage (CT) for the second crop
		land_prep_method = c("none", "none", "none", "conventional", "none", "conventional",
			"none", "conventional", "none", "none", "conventional", "conventional", "none",
			"conventional", "none", "conventional", "none")
	)

	d <- merge(d, trt, by="code")
	d$code <- NULL

	d$location <- gsub("DURGANAGAR", "Durganagar", d$location)
	d$location <- gsub("MANSAI", "Mansai", d$location)
	d$location <- gsub("GHUGHUMARI", "Ghughumari", d$location)
	d$location <- gsub("PATCHARA", "Patchara", d$location)

	geo <- data.frame(
		location=c("Durganagar", "Mansai", "Falimari", "Ghughumari", "Patchara"),
		latitude=c(26.175, 26.325, 26.190, 26.286, 26.290),
		longitude=c(89.510, 89.467, 89.390, 89.470, 89.430),
		geo_from_source=FALSE
	)

	d <- merge(d, geo, by="location", all.x=TRUE)

	# these plots are also in the validation trials (sites 602-608, 661 and 662 in 2014-15); found by their yields
	i <- d$crop == "maize" & grepl("2014-15", d$trial_id) & (d$location == "Durganagar" | (grepl("_66[12]$", d$trial_id) & d$land_prep_method == "none"))
	d$duplicate_in <- ifelse(i, "hdl_11529_10548010", NA)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}
