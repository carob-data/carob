# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tillage_system: conventional (CT) or one of the three levels of conservation agriculture (CA1, CA2, CA3) of Jat et al. (2020)

carob_script <- function(path) {

"
Conservation agriculture for sustainable intensification in South Asia

Agriculture’s contribution to the Sustainable Development Goals requires climate-smart and profitable farm innovations. In the past decade, attention has been given to conservation agriculture as a ‘sustainable intensification’ strategy, although a lack of evidence-based consensus on the merits of conservation agriculture prevails in the context of intensive smallholder farming in South Asia. A meta-analysis using 9,686 paired site–year comparisons representing different indicators of cropping-system performance suggest significant (P < 0.05) benefits when conservation agriculture was implemented.
"

issues <- "
	Location is wrong for some of the on-farm records from publications (e.g. Taraori in 2018 with districts Sirsa and Karnal). The values are as in the sheet.
	Wheat records with location Sheikhupura and Sialkot are listed under Haryana. They are from Pakistan.
	Rice yield of 130 kg per ha for one record (SN 890, Singh Y. et al. 2011) may be a typing error (5410 with conventional tillage).
	Maize yields of 12 to 15 t per ha in Parihar C.M. et al. (2016, 2017) may be maize equivalent yields.
	Growing year is not given for the on-station records.
	Some on-station studies may also be in Carob as separate datasets. These were not compared.
"

notes <- "
	Compilation of paired yields with conventional tillage (CT) and conservation agriculture (CA).
	A conventional yield is repeated in the sheet for each CA treatment it is compared with. It is kept once.
	Each trial_id has one conventional treatment and the CA treatments that are compared with it.
	NOT PROCESSED: 826 on-farm pairs of the SRFSI project (8 districts, 2015-2016). Most are means of plots that are in Carob, in 15 other datasets (e.g. hdl:11529/10547966).
	For 421 of the pairs, the CA yield is the same as a mean of these plots. The others are means that include other plots, or for which there are no plots in Carob.
	CA1: zero tillage in one of the crops. CA2: zero tillage in both crops, residue kept in at least one. CA3: zero tillage in all crops, residue kept in both.
	Yields are means of several farmers or replicates.
	Costs and net returns are in USD per ha.
	MISSING: coordinates, fertilizer, variety, planting and harvest dates.
	NOT PROCESSED: standard deviations (many are not measured, but derived from the number of observations).
	NOT PROCESSED: number of observations, protein yield, and total water (irrigation and rain).
"

	uri <- "hdl:11529/10548707"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT; IARI; UCD; IRRI; CU",
		publication = "doi:10.1038/s41893-020-0500-2",
		project = NA,
		design = NA,
		data_type = "compilation",
		treatment_vars = "tillage_system",
		response_vars = "yield;variable_cost;net_benefit",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "Jat et al-CA based SI in South Asia-Nature Sustainability (2020) data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="OF_Data_yld", fix_names=TRUE)
	r1 <- r1[!is.na(r1$Crop), ]
	# leave out the SRFSI means, see notes. Only these records have a treatment code
	r1 <- r1[is.na(r1$trtcode), ]

	r2 <- carobiner::read.excel(f, sheet="OS_Data_YLD", fix_names=TRUE)
	r2 <- r2[!is.na(r2$Crop), ]

	d1 <- data.frame(
		country = r1$country,
		adm1 = trimws(r1$State),
		adm2 = trimws(r1$district),
		location = trimws(r1$Location),
		planting_date = as.character(r1$Yr),
		on_farm = TRUE,
		crop = r1$Crop,
		crop_rotation = r1$system,
		soil_texture = r1$Soil.texture.17,
		treatment = r1$trt,
		tillage_system = paste0("CA", r1$CA_Code.22),
		yield = r1$CA_GY,
		variable_cost = r1$CA_Cost,
		net_benefit = r1$CA_NR,
		ct_yield = r1$CT_GY,
		ct_cost = r1$CT_Cost,
		ct_net = r1$CT_NR
	)
	d1$study <- paste("OF", d1$adm1, d1$adm2, d1$location, d1$planting_date, d1$crop_rotation)

	d2 <- data.frame(
		country = r2$Country,
		location = gsub("[[:space:]]+", " ", trimws(r2$Location)),
		on_farm = FALSE,
		crop = r2$Crop,
		crop_rotation = r2$CS,
		soil_texture = r2$Soil_texture,
		treatment = gsub("[[:space:]]+", " ", trimws(r2$Treatment)),
		tillage_system = paste0("CA", r2$CA_code.10),
		reference = paste0(trimws(r2$Reference), " (", r2$Yr_publ, ")"),
		yield = r2$GY_CA,
		ct_yield = r2$GY_C
	)
	d2$study <- paste("OS", r2$Stud_No, d2$reference, d2$location, d2$crop_rotation)

	d <- carobiner::bindr(d1, d2)
	d$crop <- tolower(trimws(d$crop))
	d$crop[d$crop == "mb"] <- "mungbean"
	d$crop <- gsub("mungbean", "mung bean", d$crop)
	d$crop <- gsub("pigeonpea", "pigeon pea", d$crop)

	# three on-station pairs are in the sheet twice
	d <- unique(d)

	# one trial for each conventional yield
	d$trial_id <- as.character(as.integer(as.factor(paste(d$study, d$crop, d$ct_yield, d$ct_cost))))

	ct <- d[!duplicated(d$trial_id), ]
	ct$treatment <- "conventional"
	ct$tillage_system <- "CT"
	ct$yield <- ct$ct_yield
	ct$variable_cost <- ct$ct_cost
	ct$net_benefit <- ct$ct_net
	d <- rbind(d, ct)
	d$ct_yield <- d$ct_cost <- d$ct_net <- d$study <- NULL
	d$treatment[is.na(d$treatment)] <- "conservation agriculture"

	d$yield <- d$yield * 1000
	d$currency <- ifelse(is.na(d$variable_cost), NA, "USD")
	d$yield_part <- ifelse(d$crop %in% c("rice", "wheat", "maize"), "grain", "seed")
	d$yield_isfresh <- NA
	d$yield_moisture <- as.numeric(NA)

	rot <- gsub("[-–]", ";", tolower(d$crop_rotation))
	rot <- gsub("fellow", "none", rot)
	rot <- gsub("pigeonpea", "pigeon pea", rot)
	d$crop_rotation <- gsub("cluster bean", "guar", rot)

	tex <- tolower(trimws(d$soil_texture))
	tex <- gsub("^silt ", "silty ", tex)
	tex <- gsub("clya", "clay", tex)
	d$soil_texture <- gsub("clayey", "clay", tex)

	# correct the names of the states
	pak <- grepl("Sheikhupura", d$location) | grepl("Sheikhupura", d$adm1)
	d$country[pak] <- "Pakistan"
	d$adm1[pak] <- "Punjab"
	d$adm2[pak] <- NA
	d$adm1[d$adm1 == "UP"] <- "Uttar Pradesh"
	d$adm1[d$adm1 == "UK"] <- "Uttarakhand"
	d$adm1[d$adm1 == "WB" | grepl("Jalpaiguri", d$adm2)] <- "West Bengal"
	d$adm1[grepl("Karnataka", d$adm1)] <- "Karnataka"
	d$adm1[grepl("Haryana", d$adm1)] <- "Haryana"
	d$adm1[grepl("^Raj|^Ran|^Com", d$adm1)] <- NA
	d$adm2 <- gsub(", (Punjab|WB)$| Punjab$| Uttar Pradesh$", "", d$adm2)
	d$location[is.na(d$location)] <- d$adm2[is.na(d$location)]

	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
