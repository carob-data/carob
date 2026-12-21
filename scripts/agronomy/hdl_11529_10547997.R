# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to existing systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers. "

issues <- "
	RH: perhaps we should capture more management variables
"

notes <- "
	All 8 Excel workbooks are included: Maize-Rabi 2015-16-ACS-Saalbani-Sunsar.xlsx (Trial.Code 3251, sites 57/60/61, kidney bean-maize) is distinct from Maize-Rabi 2015-16-ACS-Saalbani-Sunsari.xlsx (Trial.Code 3252, sites 62/63/64, mustard-maize).
	The two 2015-16 Saalbani maize workbooks report Season = 'Spring' (seeded Dec 2015, harvested May-Jun 2016); kept as 'spring' rather than overwriting.
	land_prep_method ('conventional' vs 'none' for zero-till) and crop_rotation were derived from treatment codes; in Potato 2016-17 Bhokraha, R-P(Machine)-ZTM indicates machine potato planting followed by zero-till maize.
	Gypsum, ZnSO4, and boric acid columns are all NA in the source spreadsheets and were omitted rather than hardcoded to 0.
	Not reported in source: yield_moisture.
	Not processed: sheets other than 4 (Stand counts & Phenology), 6 (Fertilizer amounts), and 14 (Grain Harvest).
"

	uri <- "hdl:11529/10547997"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		project="Rabi (winter) crops-all nodes-Alternative cropping systems trial-Sunsari-Nepal",
		publication=NA,
		data_organization="CIMMYT;NARC",
		data_type="on-farm experiment",
		carob_contributor="Fredy Chimire",
		carob_effort=NA,
		carob_date="2023-10-31",
		carob_modified_by="Robert Hijmans",
		carob_last_modified="2023-11-04",
		treatment_vars="land_prep_method",
		response_vars="yield;fwy_residue;dmy_total;seed_weight"
	)

	ff <- grep("\\.xlsx$", ff, value=TRUE)

	get_raw_data <- function(f) {
		r1 <- carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=2)
		r2 <- carobiner::read.excel.hdr(f, sheet="14 - Grain Harvest ", skip=4, hdr=2)
		r3 <- carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=2)

		nms <- c("Site.No", "Tmnt", "Grain.yield.t.ha", "TGW.g", "Biomass.t.ha", "Straw.yield.t.ha")
		r2 <- r2[, nms]

		colnames(r3) <- gsub("Kg.ha_N.kg.ha", "N.kg.ha", colnames(r3))
		nms <- c("Site.No", "Tmnt", "N.kg.ha", "P2O5.kg.ha", "K2O.kg.ha", grep("Product.used", names(r3), value=TRUE))
		r3 <- r3[, nms]

		r <- merge(r1, r2, by=c("Site.No", "Tmnt"))
		merge(r, r3, by=c("Site.No", "Tmnt"))
	}

	#### about the data #####

	process_data <- function(r) {
		d <- data.frame(
			trial_id=paste(r$Year, r$Trial.Code, tolower(r$Crop), sep="_"),
			season=r$Season,
			crop=tolower(r$Crop),
			variety=r$Variety,
			treatment=r$Tmnt,
			yield=r$Grain.yield.t.ha * 1000,
			seed_weight=r$TGW.g,
			dmy_total=r$Biomass.t.ha * 1000,
			fwy_residue=r$Straw.yield.t.ha * 1000,
			N_fertilizer=r$N.kg.ha,
			P_fertilizer=r$P2O5.kg.ha / 2.29,
			K_fertilizer=r$K2O.kg.ha / 1.2051,
			row_spacing=r$Row.spacing.cm,
			site=paste("site", r$Site.No),
			country="Nepal",
			adm2="Sunsari" # district provided in the excel
		)

		d$irrigated <- TRUE
		d$fertilizer_type <- apply(r[, grep("Product.used", names(r), value=TRUE), drop=FALSE], 1,
			function(i) {
				i <- gsub("Urea.*", "urea", i[!is.na(i)])
				i <- gsub("MOP|Muriate", "KCl", i)
				paste(unique(i), collapse=";")
			})

		i <- grep("Date.of.seeding", names(r))
		d$planting_date <- as.character(as.Date(r[, i]))
		i <- grep("Dat..of.harvest", names(r))
		d$harvest_date <- as.character(as.Date(r[, i]))

		if (is.character(d$row_spacing)) {
			d$row_spacing <- gsub("30-40", "35", d$row_spacing)
			d$row_spacing <- gsub("40-50", "45", d$row_spacing)
			d$row_spacing <- as.numeric(d$row_spacing)
		}

		i <- grep("Date.of.50.anthesis", names(r))
		if (length(i) != 0) {
			d$anthesis_date <- as.character(as.Date(r[, i]))
		}
		d
	}

	fun <- function(f) {
		r <- get_raw_data(f)
		d <- process_data(r)

		if (grepl("Bhokraha", f)) {
			d$latitude <- 26.592 # https://www.gps-coordinates.net/
			d$longitude <- 87.103
			d$location <- "Bhokraha"
			d$geo_source <- "gps-coordinates"
		} else {
			d$latitude <- 26.71904
			d$longitude <- 87.11274
			d$location <- "Saalbani"
			d$geo_source <- "Google Maps"
		}
		d$geo_from_source <- FALSE
		crop <- tolower(strsplit(basename(f), "-")[[1]][1])
		d$crop <- gsub("kidneybean", "kidney bean", crop)
		if (d$crop[1] == "potato") {
			d$yield_part <- "tubers"
		} else if (d$crop[1] %in% c("maize", "kidney bean")) {
			d$yield_part <- "grain"
		} else { # mustard, sunflower
			d$yield_part <- "seed"
		}
		d
	}

	dd <- lapply(ff, fun)
	dd <- do.call(carobiner::bindr, dd)

	dd$season <- gsub("rabi \\(winter\\)", "rabi", tolower(dd$season))
	dd$land_prep_method <- ifelse(grepl("ZT", dd$treatment), "none", "conventional")
	dd$crop_rotation <- ifelse(grepl("KB", dd$treatment), "kidney bean;maize",
		ifelse(grepl("Mustard", dd$treatment), "mustard;maize",
		ifelse(grepl("R-P", dd$treatment), "rice;potato;maize",
		ifelse(grepl("SF", dd$treatment), "rice;sunflower;maize", NA_character_))))
	dd$on_farm <- TRUE
	dd$is_survey <- FALSE

	carobiner::write_files(meta, dd, path=path, issues=issues, notes=notes)
}
