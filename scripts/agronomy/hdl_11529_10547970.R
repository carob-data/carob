# R script for "carob"
# license: GPL (>=3)


carob_script <- function(path) {

"Farmers’ participatory researchers managed long-term trails aimed to improve the productivity, profitability, and sustainability of smallholder agriculture in the EGP by activities carried out to address the objectives: 1. Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation. 2. Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders. 3. Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems. (2018-02-18)]"

issues <- "
	Three fields have the same grain samples as another field in the same village and year. These ten plots are not used:
	site 770 in Mahadipur (as 763) and site 790 in Urgitola (as 787, three plots) for 2014-15, and site 744 in Kalinagar (as 742, three plots) for 2015-16.
"

notes <- "
	Sun-dry biomass and straw yield (Biomass - air-dry grain) are fwy_total and fwy_residue (not oven-dry).
	Grain is sun-dried. The moisture content is not in the data; 12% is given in the paper of the project (doi:10.1016/j.fcr.2019.04.005). It is not known for maize.
	Site coordinates were geocoded (geo_from_source = FALSE). Bidyanandapur, Gaurangapur and Kalinagar have the coordinates of the district, because the ones that were found are not in Malda.
"

	uri <- "hdl:11529/10547970"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project=NA,
		publication= NA,
		data_organization = "CIMMYT;UBKV",
		data_type="experiment", 
		carob_contributor="Mitchelle Njukuya",
		carob_LLM = "Claude Opus 5.6",
		carob_effort = NA,
		carob_date="2023-10-10",
		response_vars= "yield",
		treatment_vars="land_prep_method;crop_rotation"
	)


	ff <- grep("xlsx$", ff, value=TRUE)

	get_raw_data <- function(f) {
		if (basename(f) == "Rabi Maize 2016-17-LT-all nodes-Malda.xlsx") {
			skip1 = 3
		} else {
			skip1=4
		}
		r1 <- carobiner::read.excel.hdr(f, sheet ="4- Stand counts & Phenology", skip=skip1, hdr=2)
		r2 <- carobiner::read.excel.hdr(f, sheet ="14 - Grain Harvest ", skip=4, hdr=2)
		r3 <- carobiner::read.excel.hdr(f, sheet ="6 - Fertilizer amounts ", skip=4, hdr=2)

		colnames(r2) <- gsub("Calculation_", "", colnames(r2))
		colnames(r2) <- gsub("Straw.Stover.yield.t.ha" , "Straw.yield.t.ha" , colnames(r2))
		
		nms <- c("Site.No", "Tmnt", "Grain.yield.t.ha", "TGW.g", "Biomass.t.ha", "Straw.yield.t.ha")
		r2 <- r2[, nms]
		
		colnames(r3) <- gsub("Kg.ha_N.kg.ha", "N.kg.ha", colnames(r3))
		nms <- c("Site.No", "Tmnt", "N.kg.ha", "P2O5.kg.ha", "K2O.kg.ha", "Gypsum.kg.ha", "ZnSO4.kg.ha", "Boric.acid.kg.ha", grep("Product.used", names(r3), value=TRUE))
		r3 <- r3[, nms]

		r <- merge(r1, r2, by=c("Site.No", "Tmnt"))
		# fields with the grain samples of another field
		if (grepl("Mustard 2014-15", f)) {
			r <- r[!(r$Site.No == 770 | (r$Site.No == 790 & !grepl("ZTDSR", r$Tmnt))), ]
		} else if (grepl("Mustard 2015-16", f)) {
			r <- r[!(r$Site.No == 744 & !grepl("ZTDSR", r$Tmnt)), ]
		}
		merge(r, r3, by=c("Site.No", "Tmnt"))
	}


### 4- Stand counts & Phenology #####

	process_data <- function(r) {

		## do not do this and then subset
		#	d <- r
		# rather start a new data.frame
	   d <- data.frame(
			trial_id = as.character(r$Trial.Code), 
			treatment = r$Tmnt,
			# the second part of the treatment is for the crop in the data
			land_prep_method = ifelse(grepl("^[A-Z]+-CT", r$Tmnt), "conventional", "none"),
			crop=tolower(r$Crop), variety= r$Variety, 
			season=r$Season, 
			# Sun dry biomass and straw (Biomass - air-dry grain), not 0% oven-dry
			fwy_total = r$Biomass.t.ha * 1000,
			fwy_residue = r$Straw.yield.t.ha * 1000,
			yield = r$Grain.yield.t.ha * 1000,
			emergence_days = r$X100pct.emergence.DAS,
			anthesis_days = r$X50pct.anthesis.DAS,
			maturity_days = r$X80pct.physiological.maturity.DAS,
			N_fertilizer = r$N.kg.ha,
			P_fertilizer = r$P2O5.kg.ha / 2.29,
			K_fertilizer = r$K2O.kg.ha / 1.2051,
			B_fertilizer = r$Boric.acid.kg.ha * 0.1748,
			S_fertilizer = 0,
			Zn_fertilizer = 0,
			lime = 0,
			gypsum = 0
		)

		i <- grep("Date.of.seeding", names(r))
		d$planting_date = as.character(as.Date(r[,i]))
		i <- grep("Dat..of.harvest", names(r))
		d$harvest_date = as.character(as.Date(r[,i]))			

		d$on_farm <- TRUE
		d$is_survey <- FALSE 
		d$irrigated <- TRUE
		d$inoculated <- FALSE
		d$yield_part <- "grain"

		d$country <- "India"
		d$adm1 <- "West Bengal"
		d$adm2 <- "Malda"
		d$location <- r$Node
		
	##### Fertilizer ########
		frp <- apply(r[, grep("Product.used", names(r), value=TRUE)], 1, 
			function(i) paste(unique(i[!is.na(i)]), collapse="; "))
		
		# the excel file has encoded 10:26:26 as "time"!
		frp <- gsub("1899-12-31 10:26:26", "NPK", frp)
		frp <- gsub("UREA", "urea", frp)
		frp <- gsub("Urea", "urea", frp)
		frp <- gsub("MoP", "KCl", frp)
		frp <- gsub("Boron 20%", "Borax", frp) #?
		frp <- gsub("Borax 21", "Borax", frp)
		frp <- gsub("Boron", "Borax", frp) #?
		frp[frp == ""] <- NA
		d$fertilizer_type <- frp
		d
	}


	fun <- function(f) {
		r <- get_raw_data(f)
		process_data(r)
	}
	
	d <- lapply(ff, fun)
	d <- do.call(rbind, d)

	# Bidyanandapur, Gaurangapur and Kalinagar: centroid of the district
	d$longitude <- 88.141
	d$latitude <- 25.011
	d$geo_uncertainty <- 30000
	i <- d$location == "Mahadipur"
	d$longitude[i] <- 88.1265
	d$latitude[i] <- 24.8501
	i <- d$location %in% c("Mahadipur", "Urgitola")
	d$geo_uncertainty[i] <- NA
	d$geo_from_source <- FALSE

	# one field in Urgitola (wheat, 2016-17) was sown, but nothing else was recorded; the yields are formulas with empty cells
	d <- d[!(d$yield == 0 & is.na(d$harvest_date)), ]

	d$crop <- gsub("kidneybean", "kidney bean", d$crop)
	d$season <- "rabi"
	d$crop_rotation <- c(maize="rice;maize", wheat="rice;wheat;mung bean", lentil="rice;lentil;mung bean", mustard="rice;mustard;maize")[d$crop]

	# sun-dried grain
	d$yield_isfresh <- TRUE
	d$yield_moisture <- ifelse(d$crop == "maize", NA, 12)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}

