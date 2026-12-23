# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
An integrated approach for understanding the factors that facilitate or constrain the adoption of soil carbon enhancing practices in East Africa, specifically Western Kenya

The survey data on soil carbon enhancing practices in western Kenya is systematically organized in Microsoft Excel tables. The data entails general household characteristics, plot characteristics, practices implemented, yield, inputs, livestock ownership, social capital, access to credit, access to extension services and sources of income.

The survey was carried out in Western Kenya in Kakamega and Vihiga counties. The counties are characterized as high agricultural area but are of low agricultural productivity as a result of poor farming techniques, low soil fertility, soil erosion and degradation. The snowballing technique was used to generate a sample of 334 farmers.
"

issues <- "
	Fertilizer amounts in Input_Usage.dta are total plot quantities divided equally across reported fertilizer types when estimating N/P/lime rates; exact per-product weights are not reported.
	Some plots report high per-ha yields or marketable yields (marketing quantities lack plot IDs and are divided by total household crop area); kept as reported.
"

notes <- "
	YieldS1 and YieldS2 in Crop_Output.dta are already in kg/acre and are converted to kg/ha (x 2.471053), fixing double-division by plot area.
	Anonymous household KEY is used as hhid instead of personal names (Household_Names).
	Sub-location coordinates were assigned externally (geo_from_source = FALSE); three off-county lookup entries (Munganga, Imanda, Eluanga) were replaced with Kakamega/Vihiga county centroids.
	Not processed: household livestock, social capital, credit, extension, and income modules outside the 7 processed crop/plot/demographic tables.
"

	uri <- "doi:10.7910/DVN/HE6CEM"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIAT;UONBI",
		publication = NA,
		project = NA,
		carob_date = "2026-03-12",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Crop_Output.dta"]
	f2 <- ff[basename(ff) == "Demographic.dta"]
	f3 <- ff[basename(ff) == "Input_Usage.dta"]
	f4 <- ff[basename(ff) == "Main_File.dta"]
	f5 <- ff[basename(ff) == "Marketing.dta"]
	f6 <- ff[basename(ff) == "Plot_Information.dta"]
	f7 <- ff[basename(ff) == "Residue_Use.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)

	clean_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- carobiner::replace_values(x,
			c("beans", "ground nuts", "bananas", "sweat potatoes", "irish potatoes",
			  "cow peas", "african leafy vegetables", "fruit trees", "sukuma wiki",
			  "nappier grass", "cabbages"),
			c("common bean", "groundnut", "banana", "sweetpotato", "potato",
			  "cowpea", "vegetable", "fruit", "kale",
			  "napier grass", "cabbage"),
			must_have = FALSE
		)
		x[x == ""] <- NA_character_
		x
	}

	# Crop output per plot and season (YieldS1/YieldS2 are already kg/acre -> * 2.471053 = kg/ha)
	acre_to_ha <- 0.404686
	d1 <- data.frame(
		hhid = as.character(r1$KEY),
		plot_id = as.character(r1$Plot_ID),
		crop = clean_crop(r1$Crop),
		yields1 = as.numeric(r1$YieldS1) / acre_to_ha,
		yields2 = as.numeric(r1$YieldS2) / acre_to_ha
	)
	dd <- reshape(d1, varying = c("yields1", "yields2"), v.names = "yield",
		direction = "long", timevar = "season", times = c("long rains", "short rains"))
	dd$id <- NULL
	dd <- dd[!is.na(dd$crop), ]

	# Household head demographics and household size (Demographic.dta; use anonymous KEY as hhid)
	hh_n <- aggregate(Age ~ KEY, data = r2, FUN = length)
	names(hh_n) <- c("hhid", "hh_size")
	hh_n$hhid <- as.character(hh_n$hhid)

	r2_h <- r2[!is.na(r2$HH_Relation) & trimws(as.character(r2$HH_Relation)) == "Household Head", ]
	r2_h <- r2_h[!duplicated(r2_h$KEY), ]
	d2 <- data.frame(
		hhid = as.character(r2_h$KEY),
		sex = tolower(trimws(as.character(r2_h$Gender))),
		is_head = TRUE,
		age = as.numeric(r2_h$Age),
		education = tolower(trimws(as.character(r2_h$Education_Level)))
	)
	d2 <- merge(d2, hh_n, by = "hhid", all = TRUE)

	# Plot characteristics (Plot_Information.dta)
	d6 <- data.frame(
		hhid = as.character(r6$KEY),
		plot_id = as.character(r6$Plot_ID),
		field_size = as.numeric(r6$Plot_Size) * acre_to_ha,
		land_tenure = tolower(trimws(as.character(r6$Tenure))),
		land_form = tolower(trimws(as.character(r6$Plot_Slope))),
		soil_texture = gsub("sandy", "sand", tolower(trimws(as.character(r6$Soil_Type))))
	)
	d6$field_size[!is.na(d6$field_size) & d6$field_size <= 0] <- NA_real_
	d6 <- d6[!duplicated(d6[, c("hhid", "plot_id")]), ]

	# Plot fertilizer and manure inputs (Input_Usage.dta; convert plot totals to kg/ha using field_size)
	ft_mat <- cbind(as.character(r3$Typ_Fertilizer1), as.character(r3$Typ_Fertilizer2),
		as.character(r3$Typ_Fertilizer3), as.character(r3$Typ_Fertilizer4))
	ft_clean <- apply(ft_mat, 1, function(row) {
		row <- trimws(row)
		row <- row[!is.na(row) & nzchar(row) & !(row %in% c("NA", "Dont Know"))]
		row <- carobiner::replace_values(row, c("Urea", "Liming"), c("urea", "lime"), must_have = FALSE)
		row <- unique(row)
		if (length(row) == 0) NA_character_ else paste(row, collapse = ";")
	})
	f_kg <- as.numeric(r3$TT_Fertilizer_Used)
	f_cost <- as.numeric(r3$TT_Cost_Fertilizer)
	om_kg <- as.numeric(r3$Manure_Used)
	om_pr <- as.numeric(r3$Manure_Price)

	d3 <- data.frame(
		hhid = as.character(r3$KEY),
		plot_id = as.character(r3$Plot_ID),
		fertilizer_used = grepl("Yes", as.character(r3$Use_Inorganic), ignore.case = TRUE),
		fertilizer_type = ft_clean,
		fert_kg = f_kg,
		fertilizer_price = ifelse(!is.na(f_cost) & !is.na(f_kg) & f_kg > 0, f_cost / f_kg, NA_real_),
		OM_used = grepl("Yes", as.character(r3$Manure_USe), ignore.case = TRUE),
		om_kg = om_kg,
		OM_price = om_pr
	)
	d3 <- d3[!duplicated(d3[, c("hhid", "plot_id")]), ]
	d3 <- merge(d3, d6[, c("hhid", "plot_id", "field_size")], by = c("hhid", "plot_id"), all.x = TRUE)

	ok_f <- !is.na(d3$field_size) & d3$field_size > 0
	d3$fertilizer_amount <- ifelse(ok_f & !is.na(d3$fert_kg), d3$fert_kg / d3$field_size, NA_real_)
	d3$OM_amount <- ifelse(ok_f & !is.na(d3$om_kg), d3$om_kg / d3$field_size, NA_real_)
	# Estimate elemental N, P, and lime per ha assuming equal weight split across listed types
	n_ft <- ifelse(is.na(d3$fertilizer_type), 0L, lengths(strsplit(d3$fertilizer_type, ";")))
	w_each <- ifelse(n_ft > 0 & !is.na(d3$fertilizer_amount), d3$fertilizer_amount / n_ft, NA_real_)
	d3$N_fertilizer <- ifelse(is.na(w_each) | grepl("NPK", d3$fertilizer_type), NA_real_,
		(grepl("urea", d3$fertilizer_type) * 0.46 + grepl("CAN", d3$fertilizer_type) * 0.26 + grepl("DAP", d3$fertilizer_type) * 0.18) * w_each)
	d3$P_fertilizer <- ifelse(is.na(w_each) | grepl("NPK", d3$fertilizer_type), NA_real_,
		grepl("DAP", d3$fertilizer_type) * 0.201 * w_each)
	d3$lime_used <- grepl("lime", d3$fertilizer_type)
	d3$lime <- ifelse(d3$lime_used & !is.na(w_each), w_each, NA_real_)
	d3$fert_kg <- d3$om_kg <- d3$field_size <- NULL

	# Household location and farm-level practices (Main_File.dta)
	d4 <- data.frame(
		hhid = as.character(r4$KEY),
		interview_date = substr(as.character(r4$Date), 1, 10),
		adm1 = trimws(as.character(r4$County)),
		adm2 = trimws(as.character(r4$Sub_county)),
		adm3 = trimws(as.character(r4$Location)),
		location = trimws(as.character(r4$Sub_location)),
		residue_prevcrop_used = grepl("Yes", as.character(r4$Use_Residue), ignore.case = TRUE),
		land_prep_method = ifelse(grepl("Yes", r4$Minimum_Tillage) & !grepl("Yes", r4$Grass_Strips), "minimum tillage",
			ifelse(grepl("Yes", r4$Grass_Strips) & !grepl("Yes", r4$Minimum_Tillage), "strip tillage",
			ifelse(grepl("Yes", r4$Grass_Strips) & grepl("Yes", r4$Minimum_Tillage), "minimum tillage; strip tillage", "none"))),
		OM_type = ifelse(grepl("Yes", r4$CompostManure) & !grepl("Yes", r4$FarmYardManure), "compost",
			ifelse(grepl("Yes", r4$FarmYardManure) & !grepl("Yes", r4$CompostManure), "farmyard manure",
			ifelse(grepl("Yes", r4$FarmYardManure) & grepl("Yes", r4$CompostManure), "compost; farmyard manure", "none")))
	)
	d4 <- d4[!duplicated(d4$hhid), ]

	# Crop marketing (Marketing.dta; Income_Crops / Sold_Quantity = KES/kg)
	sq <- as.numeric(r5$Sold_Quantity)
	inc <- as.numeric(r5$Income_Crops)
	d5 <- data.frame(
		hhid = as.character(r5$KEY),
		crop = clean_crop(r5$Crop_Sold),
		crop_amount_sold = ifelse(!is.na(sq) & sq >= 0, sq, NA_real_),
		crop_price = ifelse(!is.na(inc) & !is.na(sq) & sq > 0 & inc > 0, inc / sq, NA_real_)
	)
	d5 <- d5[!is.na(d5$crop), ]
	d5 <- d5[!duplicated(d5[, c("hhid", "crop")]), ]

	# Residue proportion left on field (Residue_Use.dta)
	d7 <- data.frame(
		hhid = as.character(r7$KEY),
		previous_crop_residue_perc = as.numeric(r7$Proportion_Left)
	)
	d7 <- d7[!duplicated(d7$hhid), ]

	# Assemble main table
	d <- merge(dd, d6, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)
	d <- d[!is.na(d$adm1), ]

	# Marketable yield using total household area for that crop
	hh_crop_a <- aggregate(field_size ~ hhid + crop, data = unique(d[, c("hhid", "plot_id", "crop", "field_size")]),
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(hh_crop_a)[3] <- "crop_ha"
	d <- merge(d, hh_crop_a, by = c("hhid", "crop"), all.x = TRUE)
	d$yield_marketable <- ifelse(!is.na(d$crop_amount_sold) & !is.na(d$crop_ha) & d$crop_ha > 0, d$crop_amount_sold / d$crop_ha, NA_real_)
	d$crop_ha <- NULL

	# Sub-location coordinates in Kakamega and Vihiga counties (excluding 3 off-county lookups)
	geo <- data.frame(
		location = c("Mayoni", "Shieywe", "Ivola", "Makale", "Ebukhala", "Chagenda", "Tombo", "Kamasha", "Kidundu",
			"Bukulunya", "Ekomero", "Eshirombe", "Mambai", "Emusutswi", "Masana", "Emukaya", "Emmutsa", "Ebusiralo",
			"Kamoi", "Chepkwekwen", "Maraba", "Matioli", "Mukaya", "Malekha", "Matungu", "Shikomoli", "Gisambayi",
			"Ikumba", "Makunga", "Shivanga", "Sirungai", "Ebusundi", "Wodanga", "Eluche", "Ebukutenga", "Shianda",
			"Galona", "Municipality", "Khaimba", "Shibiriri", "Emusonga", "Wekhomo", "Hamutua", "Izava north"),
		longitude = c(34.4433, 34.7491, 34.7819, 34.6303, 34.6070, 34.6777, 34.8270, 34.5060, 34.7064,
			34.7420, 34.8700, 34.5854, 34.7847, 34.6703, 34.7089, 34.6210, 34.6110, 34.6080,
			35.2520, 35.4520, 34.8700, 34.6141, 34.6810, 34.7890, 34.4620, 34.7840, 34.7494,
			34.7300, 34.6006, 34.8380, 34.9300, 34.6350, 34.7884, 34.5296, 34.5199, 34.5690,
			34.7615, 34.7500, 34.6096, 34.4877, 34.7518, 34.6320, 34.8301, 34.7407),
		latitude = c(0.3815, 0.3035, 0.0415, 0.2540, 0.0075, 0.0004, 0.5610, 0.2927, 0.0489,
			0.1070, 0.5202, 0.1834, 0.0910, 0.1168, -0.0030, 0.2329, 0.0196, 0.0303,
			1.0782, 1.0301, 0.0035, 0.2052, 0.0563, 0.4580, 0.3890, 0.0518, 0.0525,
			0.0551, 0.2913, 0.5520, 0.5495, 0.0288, 0.1103, 0.3346, 0.1301, 0.3215,
			0.0485, 0.2969, 0.3320, 0.3334, 0.2830, 0.0311, 0.5702, 0.1021)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	i_k <- is.na(d$longitude) & grepl("Kakamega", d$adm1)
	d$longitude[i_k] <- 34.7510
	d$latitude[i_k] <- 0.2823
	i_v <- is.na(d$longitude) & grepl("Vihiga", d$adm1)
	d$longitude[i_v] <- 34.6950
	d$latitude[i_v] <- 0.0404

	# Assign yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "finger millet")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "groundnut", "cowpea", "soybean", "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop %in% c("banana", "fruit", "tomato", "avocado", "mango")] <- "fruit"
	d$yield_part[d$crop %in% c("kale", "cabbage", "vegetable", "tea")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "napier grass"] <- "aboveground biomass"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Kenya"
	d$currency <- "KES"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- ifelse(!is.na(d$yield), TRUE, NA)
	d$trial_id <- paste(d$hhid, d$plot_id, gsub(" ", "_", d$season), sep = "_")
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
