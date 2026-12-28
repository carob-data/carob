# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
1.7-Kharif (summer) rice-all nodes-Long term trial (LT)-Choohbehar-West Bengal

Farmers' participatory researchers managed long-term trails aimed to improve the productivity, profitability, and sustainability of smallholder agriculture in the EGP by activities carried out to address the objectives:   1.	Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation.   2.	Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders.   3.	Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems.
"

issues <- "
	The grain samples of 15 plots in 2016 are those of another field in the same village. These plots are not used: sites 642, 645 and 650 in Ghughumari
	(as 641, 649 and 643) and three plots of site 612 in Durganagar (as 610). There are other pairs of plots with the same grain samples, that were kept
	(for example sites 47 and 48 in 2014, 627 and 628 in 2015, and 607 in 2016).
	The total N, P2O5, and K2O (kg/ha) in the workbooks were not used. They differ from the sum of the applications: they leave out some (urea and MOP in 2017), and include N for SSP (2014).
"

notes <- "
	Assigned approximate Cooch Behar district coordinates for the five study nodes (geo_from_source = FALSE); normalized Folimari to Falimari.
	Fixed 2015 Land Prep treatment spelling typos by joining aligned plot sheets by row order after verifying farmer names match row-by-row.
	Fertilizer product 0.43502314814814813 in Excel is the time-formatted string 10:26:26 (NPK).
	Converted g/plot amounts to elemental kg/ha with standard grades, for each application (long) and as the sum for each plot (d).
	Grain harvest sheet reports sun-dry / air-dry grain yield. The moisture content is not in the data; 12% is given in the paper.
	MISSING: irrigated is not reported.
	NOT PROCESSED: sheets 1 (daily rainfall), 7 (irrigation), 8 (water ponding), 10 (weeds/pests/diseases), 12 (biomass samples), 15 (soil analysis), 16 (farm gate price and notes).
"

	uri <- "hdl:11529/10547961"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; UBKV",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "crop_rotation;land_prep_method",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-07-01",
		carob_completion = 80,
		carob_LLM = "Claude Opus 5.6",
		carob_effort = 7
	)

	ff <- ff[grepl("nodes", basename(ff))]

	# helper to read multi-row header sheets consistently across the 4 yearly workbooks
	read_hdr <- function(f, sheet, hdr_rows, skip_rows) {
		x <- carobiner::read.excel(f, sheet = sheet, na = "")
		hdr <- x[hdr_rows, , drop = FALSE]
		names(x) <- apply(hdr, 2, function(v) {
			v <- trimws(as.character(v))
			v <- v[!is.na(v) & v != ""]
			if (length(v)) v[1] else NA_character_
		})
		x <- x[-seq_len(skip_rows), , drop = FALSE]
		names(x) <- make.names(names(x), unique = TRUE)
		names(x) <- gsub("Cropping.systems|Cropping.system", "Cropping.System", names(x))
		names(x) <- gsub("Trial.Code", "Trial.code", names(x))
		x[!is.na(x$Year) & trimws(as.character(x$Year)) != "0", , drop = FALSE]
	}

	na0 <- function(x) {
		x <- trimws(as.character(x))
		x[x == "0" | x == ""] <- NA_character_
		x
	}

	excel_date <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "0", "-", "8/8/116")] <- NA_character_
		out <- rep(NA_character_, length(x))
		is_iso <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)
		out[is_iso] <- substr(x[is_iso], 1, 10)
		is_num <- !is.na(x) & !is_iso & grepl("^[0-9]+(\\.[0-9]+)?$", x)
		if (any(is_num)) {
			nv <- as.numeric(x[is_num])
			nv[nv <= 0] <- NA_real_
			out[is_num] <- as.character(as.Date(nv, origin = "1899-12-30"))
		}
		out
	}

	map_fert_prod <- function(x) {
		x <- trimws(tolower(as.character(x)))
		x[x == "" | x == "na"] <- NA_character_
		x[grepl("^0\\.435023", x)] <- "NPK" # Excel formatted "10:26:26" as time
		x[grepl("urea", x)] <- "urea"
		x[grepl("^mop$", x)] <- "KCl"
		x[grepl("^ssp$", x)] <- "SSP"
		x[grepl("zinc", x)] <- "ZnSO4"
		x
	}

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

	proc <- function(f) {
		is1617 <- grepl("2016-LT-All|2017-LT-All", basename(f))

		r3 <- read_hdr(f, "2 - Site information",
			hdr_rows = if (is1617) c(4, 3, 2) else c(5, 3, 4),
			skip_rows = if (is1617) 4 else 5)

		sh3 <- if (is1617) "3-  Land Preparation Operations" else "3-  Land Prep Operations"
		r4 <- carobiner::read.excel(f, sheet = sh3, skip = 4)
		names(r4) <- make.names(names(r4), unique = TRUE)
		r4 <- r4[!is.na(r4$Year) & trimws(as.character(r4$Year)) != "0", , drop = FALSE]

		r5 <- read_hdr(f, "4- Stand counts & Phenology", hdr_rows = c(4, 3), skip_rows = 4)
		names(r5) <- gsub("Date.of.80..physiological.maturity..dd.mm.yy.", "Date.of.80..physiological.maturity..mm.dd.yy.", names(r5))
		names(r5) <- gsub("Datw.of.harvest..dd.mm.yy.", "Date.of.harvest..dd.mm.yy.", names(r5))
		names(r5) <- gsub("Date.of.50..first.flower..mm.dd.yy.", "Date.of.50..first.flower..dd.mm.yy.", names(r5))
		names(r5) <- gsub("Date.of.100..plant.emergence..mm.dd.yy.", "Date.of.100..plant.emergence..dd.mm.yy.", names(r5))
		names(r5) <- gsub("Sedding.date", "Date.of.seeding..dd.mm.yy.", names(r5))
		names(r5) <- gsub("Date.of.transplanting..mm.dd.yy.", "Date.of.transplanting..dd.mm.yy.", names(r5))

		sh5 <- if (is1617) "5- Crop Managment Operations" else "5- Crop Mgmt Operations"
		r6 <- carobiner::read.excel(f, sheet = sh5, skip = 4)
		names(r6) <- make.names(names(r6), unique = TRUE)
		r6 <- r6[!is.na(r6$Year) & trimws(as.character(r6$Year)) != "0", , drop = FALSE]

		r7 <- read_hdr(f, "6 - Fertilizer amounts ", hdr_rows = c(4, 3), skip_rows = 4)
		r10 <- read_hdr(f, "9 - Pesticide applications", hdr_rows = c(4, 3), skip_rows = 4)

		r11 <- carobiner::read.excel(f, sheet = "11 - Harvest operations", skip = 4)
		names(r11) <- make.names(names(r11), unique = TRUE)
		r11 <- r11[!is.na(r11$Year) & trimws(as.character(r11$Year)) != "0", , drop = FALSE]

		r14 <- read_hdr(f, "14 - Grain Harvest ", hdr_rows = c(4, 3), skip_rows = 4)
		names(r14) <- gsub("Grain.yield..t.ha.|Sun.dry.grain.yield..t.ha.|Sundry.grain.yield..t.ha", "grain.yield.t.ha.", names(r14))

		# Verify aligned plot sheets match row-by-row on farmer name and row count
		n <- nrow(r14)
		fn_ref <- trimws(tolower(as.character(r14$Farmer.s.name)))
		stopifnot(
			nrow(r3) == n, nrow(r4) == n, nrow(r5) == n, nrow(r6) == n, nrow(r7) == n, nrow(r11) == n,
			all(trimws(tolower(as.character(r3$Farmer.s.name))) == fn_ref),
			all(trimws(tolower(as.character(r4$Farmer.s.name))) == fn_ref),
			all(trimws(tolower(as.character(r5$Farmer.s.name))) == fn_ref),
			all(trimws(tolower(as.character(r6$Farmer.s.name))) == fn_ref),
			all(trimws(tolower(as.character(r7$Farmer.s.name))) == fn_ref),
			all(trimws(tolower(as.character(r11$Farmer.s.name))) == fn_ref)
		)

		area <- as.numeric(r14$Plot.size..m2.)
		cs <- gsub("Note:", NA_character_, as.character(r14$Cropping.System))
		loc <- carobiner::fix_name(r14$Node, "title")
		loc[loc == "Folimari"] <- "Falimari"

		# Derive per-plot fertilizer_date and N_splits from splits 1..8
		pcols <- grep("^Product\\.used", names(r7), value = TRUE)
		dcols <- grep("^Date\\.of\\.application", names(r7), value = TRUE)
		stopifnot(length(dcols) == 8, length(pcols) == 8)
		dmat <- sapply(dcols, function(col) excel_date(r7[[col]]))
		fdate <- apply(dmat, 1, function(v) {
			u <- unique(v[!is.na(v)])
			if (length(u)) paste(u, collapse = "; ") else NA_character_
		})
		gcols <- paste0("Fertilizer.applied.g.plot", c("", paste0(".", 1:7)))
		nsplits <- rowSums(sapply(1:8, function(k) {
			map_fert_prod(r7[[pcols[k]]]) %in% c("urea", "NPK") & as.numeric(r7[[gcols[k]]]) %in% c(NA, 0) == FALSE
		}))

		d <- data.frame(
			year = as.character(r14$Year),
			site = as.character(r14$Site.No),
			season = tolower(as.character(r14$Season)),
			trial_id = na0(r14$Trial.code),
			location = loc,
			farm_nm = trimws(tolower(as.character(r14$Farmer.s.name))),
			treatment = trimws(as.character(r14$Tmnt)),
			plot_area = area,
			soil_texture = as.character(r3$Soil.texture..sand..silt..clay.etc..),
			land_prep_method = paste(r4$Operation.2.......Name.of.operation,
				r4$Operation.3.......Name.of.operation, sep = ";"),
			crop = "rice",
			variety = as.character(r5$Variety),
			stubble_height = as.numeric(r5$Height.of.rice.stubble.in.plot..cm.),
			planting_date = excel_date(r5$Date.of.seeding..dd.mm.yy.),
			transplanting_date = excel_date(r5$Date.of.transplanting..dd.mm.yy.),
			row_spacing = as.numeric(r5$Row.spacing..cm.),
			seed_rate = as.numeric(r5$Seedrate..kg.ha.),
			seed_price = as.numeric(r5$Cost.of.seed.per.kg),
			seed_cost = as.numeric(r5$Seed.cost..INR.ha.),
			emergence_date = excel_date(r5$Date.of.100..plant.emergence..dd.mm.yy.),
			flowering_date = excel_date(r5$Date.of.50..anthesis..mm.dd.yy.),
			maturity_date = excel_date(r5$Date.of.80..physiological.maturity..mm.dd.yy.),
			harvest_date = excel_date(r5$Date.of.harvest..dd.mm.yy.),
			emergence_days = as.numeric(r5$X100..emergence..DAS.),
			flowering_days = as.numeric(r5$X50..first.flowering..DAS.),
			anthesis_days = as.numeric(r5$X50..anthesis..DAS.),
			maturity_days = as.numeric(r5$X80..physiological.maturity..DAS.),
			harvest_days = as.numeric(r5$Harvesting..DAS.),
			weeding_dates = excel_date(r6$X0peration.2.........Date..mm.dd.yy.),
			weeding_done = grepl("WEEDING", r6$Operation.2.......Name.of.operation),
			weeding_implement = tolower(as.character(r6$X0peration.3...Implement.used)),
			labour = as.numeric(r6$Total.labor..no.ha.),
			get_npk(f),
			N_splits = as.integer(ifelse(nsplits == 0, NA, nsplits)),
			fertilizer_date = fdate,
			fertilizer_cost = as.numeric(r7$Fertilizer.cost..INR.ha.),
			currency = "INR",
			harvest_cost = as.numeric(r11$Operation.cost.thresher..INR.ha.),
			yield = as.numeric(r14$grain.yield.t.ha.) * 1000,
			fwy_total = as.numeric(r14$Biomass..t.ha.) * 1000,
			# Sheet stores HI as a fraction (0.1-0.5); terminag harvest_index is a percent
			harvest_index = as.numeric(r14$HI) * 100,
			crop_rotation = ifelse(grepl("R-L-J", cs), "rice;lentil;jute",
				ifelse(grepl("R-W-J", cs), "rice;wheat;jute", "rice;maize"))
		)

		d$emergence_days[d$emergence_days < 0] <- NA_real_
		d$anthesis_days[d$anthesis_days < 0] <- NA_real_
		d$plot_idx <- seq_len(n)

		# Split fertilizer applications 1..8 in tall long format with per-split fertilizer_type
		flist <- lapply(1:8, function(k) {
			suf <- if (k == 1) "" else paste0(".", k - 1)
			grams <- as.numeric(r7[[paste0("Fertilizer.applied.g.plot", suf)]])
			pr <- as.numeric(r7[[paste0("Farm.gate.price.per.kg", suf)]])
			amt <- grams * 10 / area # g/plot -> kg/ha
			dt <- excel_date(r7[[dcols[k]]])
			ft <- map_fert_prod(r7[[pcols[k]]])
			# standard grades; some are missing or are those of another product
			gn <- c(urea=46, NPK=10)[ft]
			gp <- c(SSP=16, NPK=26)[ft]
			gk <- c(KCl=60, NPK=26)[ft]
			rbind(
				data.frame(plot_idx = seq_len(n), order = as.integer(k), date = dt, fertilizer_type = ft, variable = "fertilizer_amount", value = amt),
				data.frame(plot_idx = seq_len(n), order = as.integer(k), date = dt, fertilizer_type = ft, variable = "N_fertilizer", value = amt * gn / 100),
				data.frame(plot_idx = seq_len(n), order = as.integer(k), date = dt, fertilizer_type = ft, variable = "P_fertilizer", value = amt * gp / 100 / 2.29),
				data.frame(plot_idx = seq_len(n), order = as.integer(k), date = dt, fertilizer_type = ft, variable = "K_fertilizer", value = amt * gk / 100 / 1.2051),
				data.frame(plot_idx = seq_len(n), order = as.integer(k), date = dt, fertilizer_type = ft, variable = "fertilizer_price", value = pr)
			)
		})
		fl <- do.call(rbind, flist)
		fl <- fl[!is.na(fl$value), ]

		# Sheet 9 (Pesticide applications; 2015 has 104 rows for 112 plots)
		p_loc <- carobiner::fix_name(r10$Node, "title")
		p_loc[p_loc == "Folimari"] <- "Falimari"
		p1 <- tolower(trimws(as.character(r10$Product.applied)))
		p2 <- tolower(trimws(as.character(r10$Product.applied.1)))
		p1[p1 == ""] <- NA_character_; p2[p2 == ""] <- NA_character_
		hprod <- ifelse(is.na(p1) & is.na(p2), NA_character_,
			ifelse(is.na(p1), p2, ifelse(is.na(p2), p1, paste(p1, p2, sep = ";"))))

		m1 <- tolower(trimws(as.character(r10$Method.of.application)))
		m2 <- tolower(trimws(as.character(r10$Method.of.application.1)))
		m1[m1 == ""] <- NA_character_; m2[m2 == ""] <- NA_character_
		himp <- ifelse(is.na(m1) & is.na(m2), NA_character_,
			ifelse(is.na(m1), m2, ifelse(is.na(m2), m1, paste(m1, m2, sep = ";"))))

		dt1 <- excel_date(r10$Date.of.application..dd.mm.yy.)
		dt2 <- excel_date(r10$Date.of.application..dd.mm.yy..1)
		hdts <- ifelse(is.na(dt1) & is.na(dt2), NA_character_,
			ifelse(is.na(dt1), dt2, ifelse(is.na(dt2), dt1, paste(dt1, dt2, sep = ";"))))

		a1 <- as.numeric(r10$Rate.of.application..g.or.ml.ha.)
		a2 <- as.numeric(r10$Rate.of.application..g.or.ml.ha..1)
		hamt <- ifelse(is.na(a1) & is.na(a2), NA_real_,
			(ifelse(is.na(a1), 0, a1) + ifelse(is.na(a2), 0, a2)) / 1000)

		pr1 <- as.numeric(r10$Farm.gate.price.of.product.container) / as.numeric(r10$Container.size..g.or.ml.) * 1000
		pr2 <- as.numeric(r10$Farm.gate.price.of.product.container.1) / as.numeric(r10$Container.size..g.or.ml..1) * 1000
		hprc <- ifelse(is.na(pr1) & is.na(pr2), NA_real_,
			ifelse(is.na(pr1), 0, pr1) + ifelse(is.na(pr2), 0, pr2))

		d6 <- data.frame(
			location = p_loc,
			farm_nm = trimws(tolower(as.character(r10$Farmer.s.name))),
			treatment = trimws(as.character(r10$Tmnt)),
			herbicide_product = hprod,
			herbicide_implement = himp,
			herbicide_dates = hdts,
			herbicide_amount = hamt,
			herbicide_price = hprc
		)
		d6 <- unique(d6)
		d <- merge(d, d6, by = c("location", "farm_nm", "treatment"), all.x = TRUE, sort = FALSE)
		stopifnot(nrow(d) == n)

		list(d = d, fl = fl)
	}

	res <- lapply(ff, proc)
	offset <- 0L
	dlist <- list()
	flist <- list()
	for (i in seq_along(res)) {
		di <- res[[i]]$d
		fi <- res[[i]]$fl
		di$record_id <- as.integer(di$plot_idx + offset)
		fi$record_id <- as.integer(fi$plot_idx + offset)
		di$plot_idx <- NULL
		fi$plot_idx <- NULL
		offset <- offset + nrow(di)
		dlist[[i]] <- di
		flist[[i]] <- fi
	}
	d <- do.call(rbind, dlist)
	fert_long <- do.call(rbind, flist)
	# fields with the grain samples of another field
	i <- grepl("^2016", d$year) & (d$site %in% c("642", "645", "650") | (d$site == "612" & grepl("L-ZTJ", d$treatment) & !grepl("UPTPR-ZTL", d$treatment)))
	d <- d[!i, ]
	fert_long <- fert_long[fert_long$record_id %in% d$record_id, ]
	d$year <- d$farm_nm <- d$site <- NULL

	# Standardize management terms
	d$planting_method <- "transplanting"
	P <- carobiner::fix_name(d$land_prep_method)
	P <- gsub("Tillage;Puddling|TILLAGE;Puddling", "conventional;puddled", P)
	P <- gsub("Siggle tillage;NA|Single TILLAGE;-", "conventional", P)
	P <- gsub("Puddling;NA", "puddled", P)
	P <- gsub("Dry tillage;Transplanting", "conventional", P)
	d$land_prep_method <- P

	P <- carobiner::fix_name(d$herbicide_implement)
	P <- gsub("spray;spraying|spraying", "backpack sprayer", P)
	P <- gsub("spray;broadcasting|broadcasting", "broadcast spreader", P)
	d$herbicide_implement <- P
	d$herbicide_used <- !is.na(d$herbicide_product)

	# Approximate coordinates for the 5 SRFSI nodes in Cooch Behar district, West Bengal
	geo <- data.frame(
		location = c("Durganagar", "Falimari", "Ghughumari", "Mansai", "Patchara"),
		longitude = c(89.510, 89.390, 89.470, 89.467, 89.430),
		latitude = c(26.175, 26.190, 26.286, 26.325, 26.290),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)

	d$country <- "India"
	d$adm1 <- "West Bengal"
	d$adm2 <- "Koch Bihar"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- 12   # sun-dried

	stopifnot(!anyDuplicated(d$record_id))
	stopifnot(!anyDuplicated(fert_long[, c("record_id", "order", "variable")]))

	carobiner::write_files(path, meta, d, long = fert_long, issues=issues, notes=notes)
}
