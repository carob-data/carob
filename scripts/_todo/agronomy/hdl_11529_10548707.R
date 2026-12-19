# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tillage_system: conventional vs conservation agriculture comparison group

carob_script <- function(path) {

"
Conservation agriculture for sustainable intensification in South Asia

Agriculture’s contribution to the Sustainable Development Goals requires climate-smart and profitable farm innovations. In the past decade, attention has been given to conservation agriculture as a ‘sustainable intensification’ strategy, although a lack of evidence-based consensus on the merits of conservation agriculture prevails in the context of intensive smallholder farming in South Asia. A meta-analysis using 9,686 paired site–year comparisons representing different indicators of cropping-system performance suggest significant (P < 0.05) benefits when conservation agriculture was implemented.
"

	issues <- "
	Compilation workbook has no coordinates across 266 locations (left without coordinates).
	Cotton yield is stored with yield_part = \"seed\" because the sheet does not specify lint vs seed cotton.
	"

	notes <- "
	Meta-analysis of paired conventional and conservation-agriculture yields in South Asia (Jat et al. 2020, Nature Sustainability).
	Each pair produces two rows sharing plot_id; OF_Data_yld is on-farm and OS_Data_YLD is on-station; yield converted from t/ha to kg/ha.
	CT_N and CA_N are study sample sizes, not nitrogen rates; Sheikhupura and Sialkot corrected from India to Pakistan.
	MISSING: latitude, longitude, N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture, harvest_date (not in compilation workbook).
	NOT PROCESSED: partial-factor productivity, water, cost, net return, standard deviations, treatment/soil-texture codes, on-station publication year.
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
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 35,
		carob_effort = 0
	)

	texture_name <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[!nzchar(x)] <- NA_character_
		x[x == "silt loam"] <- "silty loam"
		x[x == "silt clay loam"] <- "silty clay loam"
		x[x == "silty clya loam"] <- "silty clay loam"
		x[x == "clayey"] <- "clay"
		x
	}

	crop_name <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[x %in% c("mb", "mungbean", "mung bean")] <- "mung bean"
		x[x == "pigeonpea"] <- "pigeon pea"
		x
	}

	pair <- function(country, adm1, location, crop, texture, year, on_farm, y_ct, y_ca, id, pid) {
		ct <- data.frame(
			country = country,
			adm1 = adm1,
			location = location,
			crop = crop,
			soil_texture = texture,
			planting_date = year,
			on_farm = on_farm,
			treatment = "conventional",
			yield = as.numeric(y_ct) * 1000,
			trial_id = id,
			plot_id = pid
		)
		ca <- ct
		ca$treatment <- "conservation agriculture"
		ca$yield <- as.numeric(y_ca) * 1000
		rbind(ct, ca)
	}

	f <- ff[basename(ff) == "Jat et al-CA based SI in South Asia-Nature Sustainability (2020) data.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="OF_Data_yld", fix_names=TRUE)
	r1 <- r1[!is.na(r1$Crop), ]
	texture <- texture_name(r1$Soil.texture.17)
	d1 <- pair(
		carobiner::fix_name(r1$country, "title"),
		carobiner::fix_name(r1$State, "title"),
		carobiner::fix_name(r1$Location, "title"),
		crop_name(r1$Crop),
		texture,
		as.character(r1$Yr),
		TRUE,
		r1$CT_GY,
		r1$CA_GY,
		paste(r1$country, r1$Location, r1$Yr, r1$Sty.No, r1$Crop),
		paste0("OF_", seq_len(nrow(r1)))
	)

	r2 <- carobiner::read.excel(f, sheet="OS_Data_YLD", fix_names=TRUE)
	r2 <- r2[!is.na(r2$Crop), ]
	d2 <- pair(
		carobiner::fix_name(r2$Country, "title"),
		NA_character_,
		carobiner::fix_name(r2$Location, "title"),
		crop_name(r2$Crop),
		texture_name(r2$Soil_texture),
		NA_character_,
		FALSE,
		r2$GY_C,
		r2$GY_CA,
		paste("OS", r2$Country, r2$Location, r2$Stud_No, r2$Crop),
		paste0("OS_", seq_len(nrow(r2)))
	)

	d <- rbind(d1, d2)
	d <- d[!is.na(d$yield), ]
	d$tillage_system <- d$treatment
	d$country[grepl("Sheikhupura|Sialkot", d$location, ignore.case=TRUE)] <- "Pakistan"
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$yield_part <- ifelse(d$crop %in% c("rice", "wheat", "maize"), "grain", "seed")
	d$trial_id <- as.character(as.integer(as.factor(d$trial_id)))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
