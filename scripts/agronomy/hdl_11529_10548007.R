# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory validation trials were conducted comparing to existing practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	Maize 2015-16: the dates and irrigation are the same as in Rangpur (hdl:11529/10548008), which is probably the original.
	Maize 2015-16: farmers 2 and 3 in Premtoli have nearly the same grain samples for CT.
	Wheat 2015-16: the biomass samples of Nabinagar and Dharampur are the same. It is assumed that those of Nabinagar are the original.
"

notes <- "
	CT: conventional tillage, ST: strip tillage, BP: bed planter.
	Values that are copies were removed: the dates of maize, and the biomass of 14 plots with maize and 9 with wheat.
	Biomass was also removed for two plots with a harvest index above 0.6.
	Coordinates of Premtoli and Nabinagar are the mean of the farms. Most are in degrees and decimal minutes (24.32023 is 24 degrees 32.023 minutes).
	The workbook of wheat 2014-15 has coordinates of Nabinagar for Baduria. They were not used.
	Dharmapur and Dharampur are the same place (they have the same farmers).
	K.kg.ha is K2O (60% of KCl). The ZnSO4 rate was not used for Zn_fertilizer because the hydrate is not given.
	Sun-dry biomass and straw yield (Biomass - air/sun-dry grain) are mapped to y_total and y_residue (not oven-dry).
	irrigated set to TRUE based on irrigation records in sheet 7 - Irrigation.
	Grain yield is air/sun-dry weight with exact moisture unreported (yield_isfresh = TRUE).
"

	uri <- "hdl:11529/10548007"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project=NA, 
		publication= NA, 
		data_organization = "CIMMYT;BARI;BRRI", 
		data_type="on-farm experiment", 
		carob_contributor="Mitchelle Njukuya", 
		carob_effort = NA,
		carob_date="2023-08-17", 
		carob_LLM="Claude Opus 5.6",
		carob_modified_by="Cedric Ngakou, Robert Hijmans",
		carob_last_modified="2023-11-03",
		treatment_vars="land_prep_method", 
		response_vars="yield"
	)


	ff <- ff[grep("Rajshahi", basename(ff))]

	## process Rabi maize 2015-16-DS&BP-all nodes Rajshahi files
	proc <- function(f) {
		r1 <- carobiner::read.excel.hdr(f, sheet ="2 - Site information", skip=5, hdr=3)
		d1 <- data.frame(
				season= gsub("Rabi \\(winter\\)", "rabi", r1$Season), location=r1$Node, 
				trial_id=r1$Site.No.Unique.farmer.ID,
				treatment=r1$Tmnt.Short.abbreviation.as.mentioned.in.protocol,
				soil_type=r1$Soil.texture.sand.silt.clay.etc)
		
		r2 <- carobiner::read.excel.hdr(f, sheet ="4- Stand counts & Phenology", skip=4, hdr=2)
		d2 <- data.frame(
				treatment=r2$Tmnt, trial_id=r2$Site.No, 
				variety=r2$Variety,
				row_spacing=r2$Row.spacing.cm,
				crop=tolower(r2$Types.of.Trial),
				planting_date=as.character(r2$Date.of.seeding.dd.mm.yy),
				harvest_date=as.character(r2$Datw.of.harvest.dd.mm.yy))
		
		r3 <- carobiner::read.excel.hdr(f, sheet ="6 - Fertilizer amounts ", skip=4, hdr=2)

		d3 <- data.frame(
				treatment=r3$Tmnt, trial_id=r3$Site.No,
				N_fertilizer=r3$N.kg.ha, 
				P_fertilizer=r3$P2O5.kg.ha / 2.29, #!
				gypsum=r3$Gypsum.Kg.ha) 

		if (!is.null(r3$K2O.kg.ha)) {
			d3$K_fertilizer <- r3$K2O.kg.ha / 1.2051
		} else { # assuming this is also K2O
			d3$K_fertilizer=r3$K.kg.ha / 1.2051
		}
	
		d3$fertilizer_type <- apply(r3[, grep("Application_Product.used", names(r3))], 1, 
									\(i) paste(unique(i), collapse="; "))



		r4 <- carobiner::read.excel.hdr(f, sheet ="14 - Grain Harvest ", skip=4, hdr=2)	
		colnames(r4) <- gsub("Calculation_", "", colnames(r4))
		d4 <- data.frame(
				treatment=r4$Tmnt, trial_id=r4$Site.No, 
				yield=r4$Grain.yield.t.ha * 1000,
				# Sun-dry biomass and straw (Biomass - air/sun-dry grain), not 0% oven-dry
				y_residue=r4$Straw.yield.t.ha * 1000,
				y_total=r4$Biomass.t.ha * 1000)

		## merge all 
		dd <- merge(d1, d2, by=c("treatment", "trial_id"), all.x=TRUE)
		dd <- merge(dd, d3, by=c("treatment", "trial_id"), all.x=TRUE)
		dd <- merge(dd, d4, by=c("treatment", "trial_id"), all.x=TRUE)
		#dd <- unique(dd) if you need this, something is wrong
		dd$year <- r1$Year[1]
		dd
	}

	d <- lapply(ff, proc)
	d <- do.call(rbind, d)

	#add columns
	
	d$country <- "Bangladesh"
	d$adm1 <- "Rajshahi"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	# All plots have irrigation dates/hours in sheet "7 - Irrigation "
	d$irrigated <- TRUE
	d$yield_part <- "grain" 
	d$land_prep_method <- c(CT="conventional", ST="strip tillage", BP="raised beds")[d$treatment]
	d$location <- gsub("Dharmapur", "Dharampur", d$location)
	d$trial_id <- paste(d$location, d$crop, d$year, d$trial_id, sep="_")

	## remove values that are copies
	maize <- d$crop == "maize"
	d$planting_date[maize] <- "2015"
	d$harvest_date[maize] <- NA
	# the biomass of maize in Dharampur, and some in Premtoli, is that of another plot
	copied <- maize & (d$location == "Dharampur" | (d$location == "Premtoli" & round(d$y_total) %in% round(d$y_total[maize][duplicated(round(d$y_total[maize]))])))
	copied <- copied | (d$crop == "wheat" & d$year == "2015-16" & d$location == "Dharampur")
	# a harvest index above 0.6 is not likely; the biomass must be wrong
	copied <- copied | (d$yield / d$y_total > 0.6)
	d$y_total[copied] <- NA
	d$y_residue[copied] <- NA
	d$year <- NULL

	d$fertilizer_type <- gsub("MOP", "KCl", d$fertilizer_type)
	d$fertilizer_type <- gsub("Urea", "urea", d$fertilizer_type)
	d$fertilizer_type <- gsub("Gypsum", "gypsum", d$fertilizer_type)
	
	geo= data.frame(
		location=c("Nabinagar", "Premtoli", "Baduria", "Dharampur", "Laxmipur"), 
		latitude=c(24.537, 24.401, 24.336, 24.459, 24.404), 
		longitude=c(88.450, 88.442, 88.713, 88.803, 88.439),
		geo_from_source=c(TRUE, TRUE, FALSE, FALSE, FALSE),
		geo_uncertainty=c(3000, 3000, 3000, 3000, 3000),
		geo_source=c(NA, NA, "hdl:11529/10548071", "hdl:11529/10548071", "hdl:11529/10548071")
	)
	
	d <- merge(d, geo, by="location", all.x = TRUE)  # do not use "T"
	
	d$row_spacing[d$row_spacing == 0] <- NA
	
	# air/sun-dry grain; exact moisture not reported
	d$yield_isfresh <- TRUE

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)	
}


