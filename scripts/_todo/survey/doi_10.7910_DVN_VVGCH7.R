# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# submergence_damage: crop damage by submergence reported by the farmer (%)
# submergence_days: number of days that the crop was fully submerged
# drought_damage: crop damage by drought reported by the farmer (%)
# salinity_damage: crop damage by salinity reported by the farmer (%)

carob_script <- function(path) {

"
Varietal tracking and impact assessment (Phase II) under the Stress-tolerant Rice in Africa and South Asia

(1)To investigate the farmer-to-farmer seed distribution, we conducted a neighbor survey of farmers who have adopted Swarna-Sub1 rice seeds in Eastern India (Odisha and Uttar Pradesh (2) To analyze the factors that determine the adoption of Swarna-Sub1 (3) To understand the perception of farmers regarding the characteristics of Swarna-Sub1
"

issues <- "
	The year is not in the plot tables. It is taken as 2011 for India (2011 in variable names) and 2012 for Bangladesh ('irrigated_2012').
	Unit codes 13 (Uttar Pradesh, 207 plots) and 16 (guntha, 510 plots) have no size in the coding manual, see the notes.
	Irrigation in Bangladesh ('irrigated_2012', number of times?) is not documented.
	Villages in Odisha and Bangladesh have names and could be georeferenced.
"

notes <- "
	Survey of users of Swarna-Sub1 and their neighbors in Odisha and Uttar Pradesh, and of users of BRRI dhan51 and BRRI dhan52 and their neighbors in Bangladesh.
	The Nepal files are the same as those of doi:10.7910/DVN/0VPRGD (Rice Monitoring Survey) and are only used in that script.
	India: one record for each plot. Bangladesh: one record for each parcel with rice; the sales table also has the production.
	Land unit codes are the size in 0.001 ha (4 = decimal, 405 = acre, 1000 = ha). Accordingly, guntha (16) is 1/25 acre, as is usual in Odisha.
	Unit 13 is 'Bisswa (32 Bisswa=1 acre)' in the coding manual of 0VPRGD.
	The median rice yield is 3.3 t/ha for guntha and for unit 13, as with decimals and acres.
	A reported harvest of 0 has a yield of 0, as the survey is about crop loss by submergence (315 of these are in Bangladesh). Missing harvests are NA.
	Yield set to NA: rice below 100 kg/ha (but not 0) or above 14 t/ha, sugarcane above 200 t/ha.
	Rice above 14 t/ha is mostly from Uttar Pradesh, where production in kg seems to have been given the unit '100 kg'.
	In India, age, sex and education are those of the household head, in Bangladesh those of the respondent.
	NOT PROCESSED: second crop on 30 intercropped plots, seed transfers, animals, assets, seed sources and opinions on varieties.
"

	uri <- "doi:10.7910/DVN/VVGCH7"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IRRI",
		publication = NA,
		project = "STRASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "overlaps:doi_10.7910_DVN_0VPRGD",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "INDIA_2011_Household_Odisha.xls"]
	f2 <- ff[basename(ff) == "INDIA_2011_Individual list_Odisha.xls"]
	f3 <- ff[basename(ff) == "INDIA_2011_Parcel list_Odisha.xls"]
	f4 <- ff[basename(ff) == "INDIA_2011_Plot list_Odisha.xls"]
	f5 <- ff[basename(ff) == "INDIA_2011_Household_UP.xls"]
	f6 <- ff[basename(ff) == "INDIA_2011_Individual_list_UP.xls"]
	f7 <- ff[basename(ff) == "INDIA_2011_Parcel_List_UP.xls"]
	f8 <- ff[basename(ff) == "INDIA_2011_Plot_list_UP.xls"]
	f9 <- ff[basename(ff) == "BANGLADESH_2011_Household_BD.xls"]
	f10 <- ff[basename(ff) == "BANGLADESH_2011_Rice sales_BD.xls"]

	r1 <- carobiner::read.excel(f1, guess_max=100000)
	r2 <- carobiner::read.excel(f2, guess_max=100000)
	r3 <- carobiner::read.excel(f3, guess_max=100000)
	r4 <- carobiner::read.excel(f4, guess_max=100000)
	r5 <- carobiner::read.excel(f5, guess_max=100000)
	r6 <- carobiner::read.excel(f6, guess_max=100000)
	r7 <- carobiner::read.excel(f7, guess_max=100000)
	r8 <- carobiner::read.excel(f8, guess_max=100000)
	r9 <- carobiner::read.excel(f9, guess_max=100000)
	r10 <- carobiner::read.excel(f10, guess_max=100000)

	## India. The tables of the two states have the same variables
	r1$state <- r2$state <- r3$state <- r4$state <- "Odisha"
	r5$state <- r6$state <- r7$state <- r8$state <- "Uttar Pradesh"
	hh <- carobiner::bindr(r1, r5)
	people <- carobiner::bindr(r2, r6)
	parcels <- carobiner::bindr(r3, r7)
	plots <- carobiner::bindr(r4, r8)

	land_units <- data.frame(plot_unit = c(4, 13, 16, 405, 1000), unit_ha = c(1/247.1, 1/(32 * 2.471), 1/(25 * 2.471), 1/2.471, 1))
	weight_units <- data.frame(unit_prod = c(1, 2, 40, 75, 80, 100), unit_kg = c(1, 2.5, 40, 75, 80, 100))
	crops <- data.frame(crop_id = 1:5, crop = c("rice", "maize", "sugarcane", "pigeon pea", "forage crop"), yield_part = c("grain", "grain", "stems", "seed", "aboveground biomass"))
	varieties <- data.frame(rice_variety = 1:18, variety = c("Swarna", "Swarna-Sub1", "CSR36", "Sarju-52", "Sambha Mahsuri", "Pant-4", "Pant-11", "NDR-359", "NDR-97", "Saket-4",
		"Golden Mahsuri", "Sarbati", "Kalanamak", "Kastori", "Samba-Sub1", "IR64-Sub1", "Sahbhagi Dhan", "Sosku Sumarat"))

	x <- merge(plots, land_units, by="plot_unit", all.x=TRUE)
	x <- merge(x, weight_units, by="unit_prod", all.x=TRUE)
	x <- merge(x, crops, by="crop_id", all.x=TRUE)
	x <- merge(x, varieties, by="rice_variety", all.x=TRUE)
	x <- x[!is.na(x$crop), ]
	x$variety <- ifelse(x$rice_variety %in% 90, trimws(x$unlisted_variety_name), x$variety)
	x <- merge(x, parcels[, c("state", "HHID", "Parcel_ID", "tenure", "land_type", "irrigation_source")], by=c("state", "HHID", "Parcel_ID"), all.x=TRUE)

	sold_kg <- x$q_sold * ifelse(x$unit_sold == 1, 1, x$unit_sold)
	d1 <- data.frame(
		country = "India",
		adm1 = x$state,
		HHID = x$HHID,
		hhid = paste(x$state, x$HHID, sep="-"),
		field_id = paste(x$Parcel_ID, x$Plot_ID, sep="-"),
		season = "kharif",
		planting_date = "2011",
		crop = x$crop,
		yield_part = x$yield_part,
		intercropped = x$intercropped == "Y",
		variety = x$variety,
		type = x$variety_type,
		planting_method = c("transplanting", "direct seeding", NA)[x$planting_method],
		field_size = x$plot_size * x$unit_ha,
		production = x$q_prod * x$unit_kg,
		crop_amount_sold = sold_kg,
		crop_price = x$price_sold,
		currency = "INR",
		submergence = x$yes_submerged == 1,
		submergence_damage = x$damage_submergence,
		submergence_days = x$days_fully_submerged,
		drought = x$yes_drought == 1,
		drought_damage = x$damage_drought,
		stress = ifelse(x$salinity_2011 == 1, "soil salinity", NA),
		salinity_damage = x$damage_salinity,
		tenure = x$tenure,
		land_type = c("lowland", "medium", "upland")[x$land_type],
		source = x$irrigation_source
	)

	districts <- data.frame(
		state = rep(c("Odisha", "Uttar Pradesh"), c(2, 6)),
		district = c(1:2, 1:6),
		adm2 = c("Puri", "Khordha", "Gorakhpur", "Maharajganj", "Siddharth Nagar", "Basti", "Sant Kabir Nagar", "Mau"),
		longitude = c(85.627, 85.498, 83.357, 83.481, 82.847, 82.565, 83.036, 83.437),
		latitude = c(19.825, 20.046, 26.61, 27.186, 27.21, 26.784, 26.73, 26.044),
		geo_uncertainty = c(79000, 63000, 51000, 46000, 47000, 43000, 37000, 40000)
	)
	villages <- data.frame(state = "Odisha", village = 1:16, location = c("Dekheta", "Bhuan", "Bada Machhapur", "Ghodasalia", "Seulakhala", "Hansapada", "Lambilo", "Janapur 2",
		"Asanpur", "Pampalo", "Jhinti", "Danapada", "Bisuniapada", "Panikata", "Guapur", "Buddhipada"))
	hh <- merge(hh, districts, by=c("state", "district"), all.x=TRUE)
	hh <- merge(hh, villages, by=c("state", "village"), all.x=TRUE)
	size <- aggregate(data.frame(hh_size=people$Indiv_ID), people[, c("state", "HHID")], length)
	hh <- merge(hh, size, by=c("state", "HHID"), all.x=TRUE)
	head <- people[people$Relationship_head %in% 0, ]
	hh <- merge(hh, head[, c("state", "HHID", "gender", "age_member", "edu_mem")], by=c("state", "HHID"), all.x=TRUE)
	h1 <- data.frame(
		hhid = paste(hh$state, hh$HHID, sep="-"),
		adm2 = hh$adm2,
		location = hh$location,
		longitude = hh$longitude,
		latitude = hh$latitude,
		geo_uncertainty = hh$geo_uncertainty,
		interview_date = as.character(as.Date(substr(hh$starting_time, 1, 10), "%d/%m/%Y")),
		hh_size = hh$hh_size,
		is_head = TRUE,
		age = hh$age_member,
		sex = c("male", "female")[hh$gender],
		education_years = hh$edu_mem,
		religion = c("hindu", "muslim")[hh$religion],
		electricity = hh$electricity == 1
	)
	# "Higher"
	h1$education_years[h1$education_years > 16] <- NA
	d1 <- merge(d1, h1, by="hhid", all.x=TRUE)
	d1$HHID <- NULL

	## Bangladesh. A parcel is repeated if two varieties were sold
	r10 <- r10[!is.na(r10$plot_list), ]
	sold <- aggregate(r10["sold_kg"], r10[, c("household", "plot_list")], sum, na.rm=TRUE)
	sold$sold_kg[sold$sold_kg == 0] <- NA
	price <- aggregate(r10["price_kg"], r10[, c("household", "plot_list")], mean, na.rm=TRUE)
	y <- unique(r10[, c("household", "plot_list", "plot_are_dec", "tenure", "irrigation_source", "variety", "type_variety", "planting_method", "yes_submerged", "damaged_submergence", "days_fully_submerged", "prod_kg")])
	y <- merge(y, sold, by=c("household", "plot_list"), all.x=TRUE)
	y <- merge(y, price, by=c("household", "plot_list"), all.x=TRUE)
	varieties <- data.frame(variety = 1:6, name = c("BRRI dhan51", "BRRI dhan52", "BR11", "BR23", "Paijam", "Swarna"))
	y <- merge(y, varieties, by="variety", all.x=TRUE)
	d2 <- data.frame(
		country = "Bangladesh",
		adm1 = "Rangpur",
		hhid = paste("Bangladesh", y$household, sep="-"),
		field_id = as.character(y$plot_list),
		season = "aman",
		planting_date = "2012",
		crop = "rice",
		yield_part = "grain",
		intercropped = FALSE,
		variety = y$name,
		type = y$type_variety,
		planting_method = c("transplanting", "direct seeding")[y$planting_method],
		field_size = y$plot_are_dec / 247.1,
		production = y$prod_kg,
		crop_amount_sold = y$sold_kg,
		crop_price = y$price_kg,
		currency = "BDT",
		submergence = y$yes_submerged == 1,
		submergence_damage = y$damaged_submergence,
		submergence_days = y$days_fully_submerged,
		tenure = ifelse(y$tenure == 7, 8, y$tenure),
		source = y$irrigation_source
	)

	upazilas <- data.frame(
		district = rep(1:3, c(6, 5, 2)),
		upazila = c(1:6, 1:5, 1:2),
		adm2 = rep(c("Kurigram", "Rangpur", "Lalmonirhat"), c(6, 5, 2)),
		adm3 = c("Bhurungamari", "Nageshwari", "Rajarhat", "Raumari", "Kurigram Sadar", "Ulipur", "Badarganj", "Gangachara", "Kaunia", "Pirgachha", "Rangpur Sadar", "Aditmari", "Lalmonirhat Sadar"),
		longitude = c(89.683, 89.736, 89.53, 89.832, 89.702, 89.648, 89.064, 89.203, 89.391, 89.442, 89.2, 89.375, 89.469),
		latitude = c(26.131, 25.959, 25.801, 25.58, 25.833, 25.687, 25.646, 25.884, 25.762, 25.655, 25.744, 25.948, 25.892),
		geo_uncertainty = c(15000, 17000, 11000, 15000, 13000, 23000, 16000, 16000, 11000, 17000, 15000, 12000, 15000)
	)
	villages <- data.frame(
		district = rep(1:3, c(20, 9, 2)),
		village = c(1:20, 1:9, 1:2),
		location = c("Agri Polashbari", "Baushmari", "Belgacha", "Char Kawniarchar", "Gatiasham", "Gobordhondola", "Hudordoba", "Kamarpara", "Khaliatari", "Madhupur", "Monnearper", "Mulbanga",
			"Satropur Purbopara", "Shobandhoho", "South Madhupur", "Soverkuti", "Tapurchar", "Utter Ghony Shampur", "West Debotter", "West Keder",
			"Baroawlia", "Dushmara", "Gopalpur", "Prannatchhar", "Sotorupai", "Sadar, Gangachara", "Sutrapur", "Sutrapur", "Shebdeb", "Kanteshorpara", "Ramdas")
	)
	r9$upazila <- rowSums(r9[, c("upazila_kurigram", "upazila_rangpur", "upazila_lalmonirhat")], na.rm=TRUE)
	r9$village <- rowSums(r9[, c("village_kurigram", "village_rangpur", "village_lalmonirhat")], na.rm=TRUE)
	r9 <- merge(r9, upazilas, by=c("district", "upazila"), all.x=TRUE)
	r9 <- merge(r9, villages, by=c("district", "village"), all.x=TRUE)
	h2 <- data.frame(
		hhid = paste("Bangladesh", r9$household, sep="-"),
		adm2 = r9$adm2,
		adm3 = r9$adm3,
		location = r9$location,
		longitude = r9$longitude,
		latitude = r9$latitude,
		geo_uncertainty = r9$geo_uncertainty,
		interview_date = as.character(as.Date(substr(r9$time_start, 1, 10), "%d/%m/%Y")),
		hh_size = r9$household_size,
		age = r9$age,
		sex = c("male", "female")[r9$gender],
		education_years = r9$education,
		religion = c("muslim", "hindu")[r9$religion],
		farmland = r9$total_land / 247.1,
		electricity = r9$electricity == 1
	)
	# 17 and 18: did not pass any class; 16: religious school
	h2$education_years[h2$education_years %in% c(17, 18)] <- 0
	h2$education_years[h2$education_years == 16] <- NA
	d2 <- merge(d2, h2, by="hhid", all.x=TRUE)

	d <- carobiner::bindr(d1, d2)
	d$variety <- gsub("^([a-z])", "\\U\\1", d$variety, perl=TRUE)

	d$yield <- ifelse(d$field_size > 0, d$production / d$field_size, NA)
	d$field_size[d$field_size == 0] <- NA
	# a harvest of 0 is kept, as it is mostly rice that was lost by submergence
	d$yield[d$crop == "rice" & ((d$yield > 0 & d$yield < 100) | d$yield > 14000)] <- NA
	d$yield[d$yield > 200000] <- NA
	d$yield_isfresh <- TRUE
	# more was sold than produced: error in the unit
	d$crop_amount_sold[d$crop_amount_sold > d$production] <- NA
	d$production <- NULL

	d$variety_type <- c("traditional", "hybrid", "improved", "submergence tolerant", "drought tolerant", "salinity tolerant", "other")[ifelse(d$type %in% 1:7, d$type, NA)]
	d$land_tenure <- c("owned", "rented-in", "sharecrop", "rented-out", "sharecropped-out", "public land", "other", "mortgaged-in")[d$tenure]
	d$type <- d$tenure <- NULL

	irrigation <- data.frame(
		source = c(0:5, 90),
		irrigation_source = c("none", "groundwater", "groundwater", "groundwater", "groundwater", "canal", "unknown"),
		irrigation_lifting = c(NA, "electric pump", "electric pump", "diesel pump", "diesel pump", NA, NA)
	)
	d <- merge(d, irrigation, by="source", all.x=TRUE)
	d$source <- NULL
	d$irrigated <- d$irrigation_source != "none"

	d$geo_from_source <- FALSE
	d$geo_source <- "GADM"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
