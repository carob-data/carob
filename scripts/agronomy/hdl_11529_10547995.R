# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory alternative cropping systems trials were conducted comparing to existing systems and to find out suitable and more profitable cropping systems, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers."

issues <- "
	Potato on raised beds: many plots have three or more of their five samples in common with other plots. The yields may not be real.
	Mustard in Durgapur: the biomass on raised beds is high for the yield (harvest index of 0.12 to 0.14).
"

notes <- "
	The three plots with mustard in Lakkhitari were not used. Their grain samples are those of three plots in Kolkonda and Durgapur.
	The biomass of potato is the sum of fresh tubers and dry tops, and was not used.
	Grain and biomass are sun-dried. The biomass is therefore fwy_total.
	The coordinates of Borodarga are the median of the farms of the same node in hdl:11529/10548008.
	K.kg.ha in the 2014-15 potato and wheat sheets equals 0.60 * MOP.kg.ha (K2O) and was converted to elemental K by dividing by 1.2051.
	ZnSO4 product rates (6.25-12.5 kg/ha in maize and 2015-16 wheat) were not converted to elemental Zn_fertilizer because the hydrate form is unstated; ZnSO4 is recorded in fertilizer_type and gypsum product rates are stored in gypsum.
	land_prep_method and crop_rotation were derived from the treatment codes (FP/CT = conventional, ST = strip tillage, BP = raised beds).
	Not reported in source: yield_moisture.
	Not processed: sheets 1, 2, 3, 5, 7, 8, 9, 10, 11, 12, 15, 16, 17 (daily rainfall, operations, irrigation, pesticides, prices, soil, notes).
"

	uri <- "hdl:11529/10547995"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		project=NA,
		publication=NA,
		data_organization="CIMMYT;ICAR;RDRS;BARI",
		data_type="on-farm experiment",
		carob_contributor="Mitchelle Njukuya",
		carob_effort=NA,
		carob_date="2024-04-30",
		carob_LLM="Claude Opus 5.6",
		treatment_vars="land_prep_method;crop_rotation",
		response_vars="yield;fwy_residue;fwy_total"
	)

	## process all -Rangpur files
	proc_data <- function(f) {
		r1 <- carobiner::read.excel.hdr(f, sheet="4- Stand counts & Phenology", skip=4, hdr=3)

		d1 <- data.frame(
			treatment=r1$Tmnt,
			trial_id=paste(r1$Trial.Code, r1$Node, r1$Site.No, sep="_"),
			location=r1$Node,
			season="rabi",
			variety=r1$Variety,
			row_spacing=r1$Row.spacing.cm,
			crop=tolower(r1$Types.of.Trial),
			planting_date=as.character(r1$Date.of.seeding.mm.dd.yy),
			harvest_date=as.character(r1$Datw.of.harvest.mm.dd.yy)
		)
		d1$row_spacing[d1$row_spacing == 0] <- NA

		r2 <- carobiner::read.excel.hdr(f, sheet="6 - Fertilizer amounts ", skip=4, hdr=3)
		colnames(r2) <- gsub("K\\.kg\\.ha", "K2O.kg.ha", colnames(r2))
		colnames(r2) <- gsub("Gypsum\\.Kg\\.ha", "Gypsum.kg.ha", colnames(r2))
		gypsum_val <- if ("Gypsum.kg.ha" %in% names(r2)) r2$Gypsum.kg.ha else rep(0, nrow(r2))
		zn_raw <- if ("ZnSO4.kg.ha" %in% names(r2)) r2$ZnSO4.kg.ha else r2$Zn.kg.ha

		d2 <- data.frame(
			treatment=r2$Tmnt,
			location=r2$Node,
			trial_id=paste(r2$Trial.Code, r2$Node, r2$Site.No, sep="_"),
			N_fertilizer=r2$N.kg.ha,
			P_fertilizer=r2$P2O5.kg.ha / 2.29,
			K_fertilizer=r2$K2O.kg.ha / 1.2051,
			gypsum=gypsum_val,
			Zn_fertilizer=ifelse(!is.na(zn_raw) & zn_raw == 0, 0, NA_real_)
		)

		pcols <- grep("Application_Product.used", names(r2), value=TRUE)
		d2$fertilizer_type <- apply(r2[, pcols, drop=FALSE], 1, function(i) {
			i <- unique(stats::na.omit(trimws(as.character(i))))
			i <- i[nzchar(i)]
			if (length(i) == 0) NA_character_ else paste(i, collapse=";")
		})

		r3 <- carobiner::read.excel.hdr(f, sheet="14 - Grain Harvest ", skip=4, hdr=3)
		colnames(r3) <- gsub("Dry\\.Straw\\.yield\\.t\\.ha", "Straw.yield.t.ha", colnames(r3))

		d3 <- data.frame(
			treatment=r3$Tmnt,
			location=r3$Node,
			trial_id=paste(r3$Trial.Code, r3$Node, r3$Site.No, sep="_"),
			yield=r3$Calculation_Grain.yield.t.ha * 1000,
			fwy_residue=r3$Straw.yield.t.ha * 1000,
			fwy_total=r3$Biomass.t.ha * 1000
		)

		## merge all
		dd <- merge(d1, d2, by=c("treatment", "trial_id", "location"), all.x=TRUE)
		merge(dd, d3, by=c("treatment", "trial_id", "location"), all.x=TRUE)
	}

	d <- lapply(grep("\\.xlsx$", ff, value=TRUE), proc_data)
	d <- do.call(rbind, d)

	d$country <- "Bangladesh"
	d$adm1 <- "Rangpur"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$crop <- gsub("rabi maize", "maize", d$crop)
	# mustard in Lakkhitari has the grain samples of other plots
	d <- d[!(d$crop == "mustard" & d$location == "Lakkhitari"), ]
	# fresh tubers and dry tops
	d$fwy_total[d$crop == "potato"] <- NA
	d$yield_part <- "grain"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "mustard"] <- "seed"

	d$fertilizer_type <- gsub("MOP", "KCl", d$fertilizer_type)
	d$fertilizer_type <- gsub("Urea", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("Gypsum", "gypsum", d$fertilizer_type)
	d$fertilizer_type[is.na(d$fertilizer_type)] <- "unknown"

	# Derive tillage/land prep for the focal crop and cropping system rotation from treatment codes
	tmnt_map <- data.frame(
		treatment = c(
			"Aman rice-Maize (FP)", "Aman rice-Maize (ST)-T. Aus (RT)",
			"T.Aman-Mustard-Maize (ST)", "T.Aman-Mustard-Maize (CT)", "T.Aman-Mustard-Maize (BP)",
			"Aman rice-Potato(FP)-Maize(BP)", "Aman rice-Potato (BP)-Maize (FP)",
			"Aman rice-Wheat (CT)-Jute (CT)", "Aman rice-Wheat (ST)-Jute (ST)",
			"Aman rice-Wheat (CT)", "Aman rice-Wheat (ST)-T.Aus (RT)"
		),
		land_prep_method = c(
			"conventional", "strip tillage",
			"strip tillage", "conventional", "raised beds",
			"conventional", "raised beds",
			"conventional", "strip tillage",
			"conventional", "strip tillage"
		),
		crop_rotation = c(
			"rice;maize", "rice;maize;rice",
			"rice;mustard;maize", "rice;mustard;maize", "rice;mustard;maize",
			"rice;potato;maize", "rice;potato;maize",
			"rice;wheat;jute", "rice;wheat;jute",
			"rice;wheat", "rice;wheat;rice"
		)
	)
	d <- merge(d, tmnt_map, by="treatment", all.x=TRUE)

	d$location <- gsub("Borodorgha|Borodargha", "Borodarga", d$location)
	d$location <- gsub("Mohonpur", "Mohanpur", d$location)
	d$location <- gsub("Kolkondo", "Kolkonda", d$location)
	d$location <- gsub("Durgarpur", "Durgapur", d$location)

	geo <- data.frame(
		location=c("Borodarga", "Mohanpur", "Kolkonda", "Lakkhitari", "Durgapur"),
		latitude=c(25.4882, 25.9342, 25.8683, 25.88404, 25.55461),
		longitude=c(89.2608, 88.6928, 89.2044, 89.25188, 89.29195),
		geo_from_source=FALSE,
		geo_source=c("hdl:11529/10548008", NA, NA, NA, NA),
		geo_uncertainty=c(5000, NA, NA, NA, NA)
	)

	d <- merge(d, geo, by="location", all.x=TRUE)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}


