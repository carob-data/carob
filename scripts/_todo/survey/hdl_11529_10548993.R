# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None.

## NEW VALUES
# season: "aus" (checked: early wet, kharif)

carob_script <- function(path) {

"
Analysis of Household-Level Survey Data: Farm Characteristics and Resource Allocation in Three Regions of Bangladesh (2023)

Dataset processed from a household-level survey to describe the main farm characteristics, production, and resource allocation in two municipalities across three regions of Bangladesh: North (Dinajpur, Nilphamari, Rangpur), West (Nawabganj, Rajshahi), and South (Barguna, Barisal, Patuakhali). Data was collected between December 2022 and June 2023.
"

issues <- "
	The area of each crop is rounded to 0.1 ha, so that yields of small fields are not accurate (up to 25 percent for 0.2 ha).
	Yields for an area of 0.1 ha (0.05 to 0.15) or 0 are NA (1054 records).
	The yields in the data (e.g. aman_rice_yield) do not match production and area and were not used.
	The metadata say that the data were collected from December 2022 to May 2023; it is not clear if boro rice was harvested in 2022 or 2023.
	The district of ten households did not match their coordinates and village; corrected.
"

notes <- "
	Main crops of 1639 households in the north, west and south of Bangladesh, for the seasons aman, boro (or rabi) and aus.
	yield is the total harvest of the household divided by the total area of the crop in that season.
	Yields above 14 t/ha for rice, 15 for maize, 10 for wheat, 5 for pulses, oilseeds and jute, and 60 for others are not possible and are NA.
	Harvests of 0 are NA (47 records).
	The file for the country has the same data as the three regional files.
	crop_price is the income from the crop divided by the amount sold.
	Three household heads of 2, 3 and 5 years old were set to NA.
	NOT PROCESSED: income, food security, gender, perception of the climate, trees, livestock, fodder and aquaculture.
	NOT PROCESSED: labour per crop (some values are negative and the unit is not clear).
	MISSING: names of varieties, amounts of fertilizer (only the number of types used), planting and harvest dates.
"

	uri <- "hdl:11529/10548993"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT;IRRI",
		publication = "hdl:10568/138994",
		project = "SI-MFS",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "BD Bangladesh Houshold processed survey 2023 CIMMYT.xlsx"]
	r <- carobiner::read.excel(f, sheet="DB", na=c("", "NA", "-"), guess_max=2000)

	## district, from the village and coordinates
	district <- r$distric_cor
	district[r$village == "Kalapukur"] <- "Dinajpur"
	district[r$village == "Shibdeb"] <- "Rangpur"
	district[r$village == "Sonkair"] <- "Dinajpur"

	dh <- data.frame(
		hhid = r$ID_typ_orig,
		trial_id = r$ID_typ_orig,
		country = "Bangladesh",
		adm1 = c(Barguna="Barisal", Barisal="Barisal", Patuakhali="Barisal", Nawabganj="Rajshahi", Rajshahi="Rajshahi",
			Dinajpur="Rangpur", Nilphamari="Rangpur", Rangpur="Rangpur")[district],
		adm2 = district,
		location = carobiner::fix_name(r$village, "title"),
		latitude = r[["_geopoint_latitude"]],
		longitude = r[["_geopoint_longitude"]],
		geo_from_source = TRUE,
		planting_date = "2022",
		sex = c("male", "female")[r$hh_h_gender + 1],
		age = ifelse(r$hh_h_age < 12, NA, r$hh_h_age),
		hh_size = r$fam_members_c,
		market_distance = r$nearest_market_distance_input_purchase,
		farmland = r$t_land,
		farmland_rentedin = r$leasedin,
		farmland_rentedout = ifelse(r$leasedgout > 50, NA, r$leasedgout),
		OM_used = r$sys_manure == 1,
		currency = "BDT",
		on_farm = TRUE,
		is_survey = TRUE
	)

	## crop, name of the crop in the data, yield_part, highest possible yield
	crops <- rbind(
		c("rice", "rice", "grain", 14000),
		c("maize", "maize", "grain", 15000),
		c("wheat", "wheat", "grain", 10000),
		c("jute", "jute", "stems", 5000),
		c("lentil", "lentil", "seed", 5000),
		c("mung bean", "mungbean", "seed", 5000),
		c("mustard", "mustard", "seed", 5000),
		c("groundnut", "groundnut", "seed", 5000),
		c("sunflower", "sunflower", "seed", 5000),
		c("cumin", "cumin", "seed", 5000),
		c("tomato", "tomato", "fruit", 70000),
		c("chili pepper", "chili", "fruit", 60000),
		c("vegetable", "gourds", "fruit", 60000),
		c("potato", "potato", "tubers", 60000),
		c("sweetpotato", "sweetpotato", "roots", 60000),
		c("onion", "onion", "bulbs", 60000),
		c("garlic", "garlic", "bulbs", 60000),
		c("tumeric", "tumeric", "rhizome", 60000),
		c("ginger", "ginger", "rhizome", 60000),
		c("cabbage", "cabbage", "leaves", 60000),
		c("coriander", "coriander", "leaves", 60000)
	)

	## some names of columns have different spellings
	names(r) <- gsub("lentils", "lentil", gsub("tomaton|tomate", "tomato", gsub("sunfloer", "sunflower", names(r))))

	getcrop <- function(i, s) {
		v <- paste0(s, "_", crops[i, 2], c("_kg", "_ta", "_sell", "_income", "_variety_type"))
		if (!all(v %in% names(r))) return(NULL)
		x <- r[, v]
		names(x) <- c("kg", "ha", "sold", "income", "type")
		yield <- x$kg / x$ha
		yield[(x$ha < 0.15) | (yield < 10) | (yield > as.numeric(crops[i, 4]))] <- NA
		data.frame(
			hhid = r$ID_typ_orig,
			crop = crops[i, 1],
			season = ifelse(s == "boro" & crops[i, 1] != "rice", "rabi", s),
			variety_type = c("0.1"="local", "0.5"="improved", "1"="hybrid")[as.character(x$type)],
			field_size = ifelse(x$ha > 0, x$ha, NA),
			yield = yield,
			yield_part = crops[i, 3],
			yield_isfresh = TRUE,
			crop_amount_sold = x$sold,
			crop_price = ifelse(x$sold > 0 & x$income > 0, 1000 * x$income / x$sold, NA)
		)[which(x$kg > 0 | x$ha > 0), ]
	}
	i <- 1:nrow(crops)
	dc <- do.call(rbind, c(lapply(i, getcrop, "aman"), lapply(i, getcrop, "boro"), lapply(i, getcrop, "aus")))
	d <- merge(dh, dc, by="hhid")

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
