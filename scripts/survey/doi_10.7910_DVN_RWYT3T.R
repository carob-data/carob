# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# variety_other: other varieties that the farmer uses (second and third choice)
# cropping_system: rice cropping system (number of crops per year)
# farm_size_class: size of the farm in classes
# scheme_member: does the farmer participate in a scheme, standard or certification?
# n_equipment: number of types of farm equipment used

carob_script <- function(path) {

"
Replication Data for: SRP Survey Data for multiple sub-Saharan African Countries

Data are from surveys conducted by Africa Rice Center (AfricaRice) and National Agricultural Research and Extension Services (NARES) partners after the 2020/2021 rice harvest period across ten countries in SSA. The surveyed countries include Burkina Faso, Burundi, Democratic Republic of Congo, Kenya, Madagascar, Nigeria, Rwanda, Sierra Leone, Tanzania, and Uganda. Data were collected from 3,081 rice farming households using the SRP survey tool (RiceGap Finder) and covered all 46 requirements of the Sustainable Rice Platform (SRP) Standard and 12 Performance Indicators (SRP version 2.2). Farmers were randomly selected with the assistance of NARES partners in irrigated lowland, rainfed lowland, and rainfed upland systems. Individual interviews were conducted with the head farmers or the farm manager.
"

issues <- "
	There is no location for Nigeria (709 records), Tanzania (397) and Burkina Faso (305) in the source. These records have no coordinates.
	The net profit in Sierra Leone is, at the median, 3.2 per kg of rice, versus 0.09 to 0.25 in the other countries. It is probably not in USD but in thousands of Leones. net_benefit is NA for Sierra Leone.
	Sierra Leone has large plots (up to 100 ha) with very low yields (as low as 10 kg/ha). Kept as reported.
	The labour productivity in the source does not match yield and labour in some countries (3 times lower in Sierra Leone, 2 times lower in Tanzania, 2 times higher in DR Congo), so yield or labour may not be per ha there.
	Labour is more than 2500 person-days/ha for 31 fields (16 in Kenya). Kept as reported.
	Most village coordinates have no recorded source.
	The start date of the interview is empty in the source; planting dates are not known. The survey was done after the 2020/2021 harvest.
"

notes <- "
	hhid is the farmer ID in the source. There is one record for each farmer, which is also the trial.
	Irrigated: all irrigated lowland, and rainfed fields if they were irrigated at least once.
	The irrigation variable has the source of the water (surface water, groundwater), not the method. Codes 1 to 4 (only in Sierra Leone) are none, surface, ground and both, in the order of the labels; fields with code 1 were nearly all not irrigated.
	The farm size codes are 1 (less than 1 ha), 2 (1 to 4 ha) and 3 (more than 4 ha), from the labels used in DR Congo and the plot sizes.
	P in the source is elemental P: the values are multiples of 0.43668 (P2O5 to P). K was not reported.
	Village coordinates that are more than 10 km outside the province in the source (64 villages with a common name) were replaced with those of the province. That was also done for villages that were not found.
	Set to NA: N_fertilizer above 600 kg/ha (SLE018 1010; SLE049 454744; SLE084 76522652; SLE097 3745; SLE109 189091439; SLE177 76522676; SLE194 1137; NGA146 880; NGA257 720; NGA400 664).
	Set to NA: P_fertilizer above 350 kg/ha (SLE109 8175; SLE161 882; SLE177 33417444.75; SLE194 827; SLE236 99269).
	Set to NA: labour of COD187 (1692500) and COD192 (1175000 person-days/ha).
	A report on these data: https://cgspace.cgiar.org/server/api/core/bitstreams/e34af66e-e9d0-4482-bc21-aa1b2e930863/content
	NOT PROCESSED
	SRPS_*: scores for the requirements of the Sustainable Rice Platform (SRP) Standard, and the overall score (SRPS_final_score).
	labprod, PFPN, PFPP: labour productivity and partial factor productivity of N and P are computed from other variables.
"

	uri <- "doi:10.7910/DVN/RWYT3T"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "AfricaRice; IRRI",
		publication = NA,
		project = NA,
		carob_date = "2026-06-09",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;net_benefit;labour",
		carob_contributor = "Cedric Ngakou; Kora Simperegui",
		carob_completion = 100,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "data.xls"]
	r <- carobiner::read.excel(f, sheet="Data")
	names(r) <- trimws(names(r))

	# the second and third choice, if different from the first choice
	v2 <- ifelse(r$variety_2ndchoice %in% c(NA, "") | r$variety_2ndchoice == r$variety_firstchoice, NA, r$variety_2ndchoice)
	v3 <- ifelse(r$variety_3rdchoice %in% c(NA, "") | r$variety_3rdchoice == r$variety_firstchoice, NA, r$variety_3rdchoice)
	v3[which(v3 == v2)] <- NA

	d <- data.frame(
		hhid = as.character(r$UID),
		trial_id = as.character(r$UID),
		country = ifelse(r$country == "DRC", "Democratic Republic of the Congo", r$country),
		adm1 = r$states,
		location = r$village,
		farmer_gender = tolower(r$gender),
		farm_size_class = c("1"="less than 1 ha", "2"="1 to 4 ha", "3"="more than 4 ha", "less than 1 ha"="less than 1 ha", "Between 1 to 4 ha"="1 to 4 ha")[as.character(r$farmsize)],
		field_size = r$SRPPI_pp_plotsize,
		cropping_system = c("1"="single rice", "2"="double rice", "3"="rice and another crop", "z"="three crops, at least one rice")[substr(r$farmsystem, 1, 1)],
		scheme_member = tolower(r$scheme_member) == "yes",
		season = tolower(r$riceseason),
		variety = r$variety_firstchoice,
		variety_other = ifelse(is.na(v2), v3, ifelse(is.na(v3), v2, paste(v2, v3, sep=";"))),
		# IL: irrigated lowland, RL: rainfed lowland, RU: rainfed upland
		landscape_position = ifelse(r$SRPPI_pp_system == "RU", "upland", "lowland"),
		irrigated = r$SRPPI_pp_system == "IL" | (r$SRPPI_irrig_times %in% 1:100),
		irrigation_source = c("1"="none", "2"="surface water", "3"="groundwater", "4"="surface water;groundwater", "Surface"="surface water", "Ground"="groundwater", "Both"="surface water;groundwater", "Surface and ground"="surface water;groundwater")[as.character(r$irrigation)],
		irrigation_number = as.integer(r$SRPPI_irrig_times),
		N_fertilizer = r$SRPPI_N_applied,
		P_fertilizer = r$SRPPI_P_applied,
		fertilizer_used = (r$SRPPI_N_applied > 0) | (r$SRPPI_P_applied > 0),
		# t/ha to kg/ha
		yield = r$SRPPI_yield_tha * 1000,
		net_benefit = r$SRPPI_profit_usdha,
		currency = "USD",
		labour = r$SRPPI_labour_mandayha,
		n_equipment = as.integer(r$SRPPI_nb_equipment),
		on_farm = TRUE,
		is_survey = TRUE,
		crop = "rice",
		yield_part = "grain",
		yield_moisture = as.numeric(NA),
		# paddy yield as reported by the farmer
		yield_isfresh = TRUE
	)
	# water source "none", or not irrigated
	d$irrigation_source[!d$irrigated] <- "none"
	d$irrigation_source[d$irrigated & d$irrigation_source %in% "none"] <- NA

	# clear errors, see notes
	d$N_fertilizer[which(d$N_fertilizer > 600)] <- NA
	d$P_fertilizer[which(d$P_fertilizer > 350)] <- NA
	d$labour[which(d$labour > 1000000)] <- NA
	# probably not in USD, see issues
	d$net_benefit[d$country == "Sierra Leone"] <- NA

	# spelling variants of the names of villages
	d$location <- trimws(gsub(" +", " ", d$location))
	kim <- c("Kimorigo4", "Kimorigo Block C", "Kimorigho", "Kimorigho4", "Komorigo_Block4", "Kimorigo 4", "Kimorigo Block 4", "Kimorigo_Block 4", "Kimorigo C")
	d$location[d$location %in% kim] <- "Kimorigo"
	d$location[d$location %in% "Mandarasa"] <- "Madarasani"
	d$location[d$location %in% c("Ndindiroku", "Ndidiroku")] <- "Ndindiruku"
	d$location[d$location %in% c("Gachaaru", "Kariti_Gacharu")] <- "Gacharu"
	d$location[d$location %in% "Kadongu"] <- "Kandongu"
	d$location <- carobiner::fix_name(d$location, "title")

	# coordinates of villages
	geo <- data.frame(
	  country = c(rep("Rwanda", 15), rep("Madagascar", 6),rep("Burundi", 7),rep("Kenya", 8), rep("Burundi", 4),rep("Kenya", 7),rep("Madagascar", 3),rep("Burundi", 4),rep("Uganda", 15),rep("Burundi", 20),rep("Madagascar", 12),rep("Burundi", 10),rep("Sierra Leone", 41),rep("Burundi", 10),rep("Democratic Republic of the Congo", 8), rep("Sierra Leone", 8), rep("Rwanda", 15), rep("Madagascar", 2)),
	  location = c("Akarambo", "Bushishi", "Karambo", "Kigarama", "Kivumu", "Kiyanza", "Mpinga", "Mubuga", "Nyabitare", "Rugarama", "Rwabuye", "Taba", "Kamuhoza", "Karama", "Gitwa", "Ilaka  Centre", "Soavina", "Tsaramandroso", "Andramena", "Vohimasy", "Tsararano", "Gahwazi 1", "Nyamabere", "Mpanda", "Mwiruzi", "Kibimba", "Twinkwavu", "Gisoro", "Gacharu", "Kangai", "Kiaga", "Kimathi", "Marura", "Githuri", "Ndindiruku", "Kandongu", "Ndava Village", "Nyamitanga", "Munyika", "Nyamitanga Village", "Kimorigo 4", "Kimorigo Block 4", "Madarasani", "Kimorigo", "Kimorigo_Block 4", "Kimorigo C", "Gategi", "Andriana", "Marofarihy", "Ambila", "Mutaho", "Ruhanza", "Kibogoye", "Rutegama", "Alii A", "Bira", "katikati A", "Katikati A", "Lacic", "lodi", "Lodi", "Lumule", "luyam", "Luyam", "Olony", "Ongai", "Pakuma", "Parubanga", "Perecu", "Ngugo", "Gasasa", "Rubuga", "Bugenyuzi", "Gitaramuka", "Mwenya", "Rwimbogo", "Rambo", "Nyakibingo", "Ramba", "Gatwe", "Gikuyo", "Gitwenzi", "Rutabo", "Burara", "Gasaka", "Mayengo", "Gisenyi", "Makamba Ii", "Muyange", "Ampanasana", "Befotaka", "Andranofotsy", "Andranomainty", "Androhibe", "Ankilizato", "Ankotrofotsy", "Antanimainty", "Antaninarenina", "Morarano", "Bemarivo Atsimo", "Bevoay", "Burambira", "Burima", "Ndava", "Gasave", "Gitwa", "Camugani", "Gahororo", "Kiremba", "Kibuye", "Ruhama", "Barbara", "Gbainty", "Gbainty  Wallah", "Gbainty wallah", "Gbaneh", "Kalangba", "Kamem", "Rosinor", "Koya", "Lokomasama", "magboka", "Magboka", "Malia", "Maloko", "masama", "Royark", "Royeama", "Koinadugu Village", "Kondembaia", "makeh", "makump", "Makump", "mamanso", "Mamanso", "Mabang", "Madina", "magbass", "Makakura", "moria", "Moria", "Musaia", "Robis", "Rochen", "Mamanso Kafla", "marunia", "Marunia", "Masang", "Masoko", "Kabala Town", "Kagbasia", "Yomadugu", "Bukemba", "Mukazye", "Nkurye", "Butezi", "Kabingo", "Kinyinya", "Rusange", "Nyamunazi", "Gisuru", "Gacokwe", "Kiliba", "Bwegera", "Kawizi", "Kavimvira", "kavimvira", "Luberizi", "Rugenge", "Luvungi", "Mando", "Mattru", "mattru", "Mamie", "Torma Bum", "Mokombo", "Tissana", "Torma  Bum", "Kabeza", "Kabuye", "Agatare", "Nyange", "Nyarubande", "Rugina", "Rugogwe", "Runyinya", "Rwankuba", "Kiyoro", "Murehe", "Nyakabungo", "Nyakariba", "Kigabiro", "kamatamu", "Ankarimaso", "Amboraka"),
	  longitude = c(29.473, 29.375, 29.840, 30.699, 29.318, 30.066, 29.049, 29.316, 28.995, 30.399, 29.753, 29.704, 30.050, 29.641, 28.885, 47.140, 46.734, 47.045, 47.765, 47.749, 47.527, 29.792, 29.407, 29.370, 30.804, 29.596, 30.655, 30.624, 37.217, 37.300, 37.267, 36.079, 36.202, 36.439, 37.433, 37.283, 30.433, 29.264, 29.081, 29.264, 37.690, 37.690, 37.594, 37.690, 37.690, 37.690, 37.425, 48.016, 47.969, 48.009, 29.866, 30.025, 29.562, 29.749, 32.894, 30.944, 32.257, 32.257, 33.434, 31.876, 31.876, 33.476, 31.941, 31.941, 30.847, 31.994, 32.107, 32.108, 32.114, 30.101, 30.433, 30.041, 30.064, 30.173, 30.137, 30.048, 30.060, 30.062, 29.344, 29.991, 30.074, 30.036, 29.269, 30.224, 29.794, 29.522, 30.169, 29.805, 29.999, 48.489, 48.024, 49.803, 46.226, 47.466, 45.046, 45.529, 47.400, 47.525, 47.313, 44.774, 47.047, 30.149, 29.404, 29.811, 30.426, 29.803, 29.821, 29.726, 30.024, 29.509, 29.935, -12.773, -13.108, -13.108, -13.108, -12.953, -12.696, -13.201, -12.997, -11.006, -13.104, -13.096, -13.096, -11.229, -13.165, -11.933, -12.996, -12.912, -11.369, -11.220, -12.114, -12.206, -12.206, -11.886, -11.886, -12.173, -12.672, -12.004, -11.575, -11.934, -12.203, -11.571, -12.644, -12.284, -12.142, -12.255, -12.255, -11.886, -13.053, -11.550, -11.778, -11.439, 30.062, 30.270, 30.254, 30.155, 30.571, 30.343, 30.503, 30.375, 30.498, 30.553, 29.201, 29.052, 29.161, 29.164, 29.164, 29.063, 29.155, 29.023, -11.803, -11.376, -11.376, -11.206, -12.007, -12.558, -12.203, -12.007, 30.433, 30.082, 29.891, 29.636, 29.942, 29.937, 30.123, 29.606, 29.360, 29.863, 30.544, 29.504, 30.417, 30.448, 29.593, 47.611, 47.621)	, 
	  latitude = c(-2.704, -1.846, -1.626, -2.346, -1.779, -1.760, -2.644, -2.137, -2.610, -1.701, -2.586, -1.632, -1.959, -2.607, -2.546, -20.327, -19.795, -16.363, -22.629, -22.816, -22.950, -2.906, -3.229, -3.194, -3.102, -3.433, -3.262, -3.275, -0.633, -0.617, -0.600, -0.304, -0.348, -0.777, -0.717, -0.650, -2.558, -3.065, -2.818, -3.065, -3.461, -3.461, -3.447, -3.461, -3.461, -3.461, -0.749, -22.137, -22.025, -21.967, -3.144, -3.575, -3.248, -3.304, 1.596, 3.118, 2.765, 2.765, 3.031, 2.604, 2.604, 2.731, 2.584, 2.584, 2.505, 2.736, 2.975, 3.064, 3.056, -3.266, -2.720, -2.381, -3.094, -2.981, -2.573, -2.621, -2.585, -2.632, -3.509, -4.220, -2.614, -2.591, -2.729, -2.514, -4.209, -4.127, -2.550, -4.135, -3.522, -20.450, -14.531, -15.428, -19.597, -18.997, -20.409, -19.800, -19.017, -18.910, -18.906, -21.726, -24.501, -2.730, -3.495, -3.742, -2.953, -2.776, -2.917, -3.027, -2.830, -3.392, -2.830, 8.706, 8.806, 8.806, 8.806, 9.080, 9.087, 8.594, 8.971, 8.899, 8.688, 8.952, 8.952, 8.461, 8.588, 8.967, 8.934, 8.940, 9.536, 9.161, 8.814, 8.401, 8.401, 8.788, 8.788, 8.565, 9.288, 8.679, 9.516, 8.758, 8.379, 9.760, 8.520, 8.667, 8.493, 8.654, 8.654, 8.559, 8.391, 9.588, 9.325, 9.573, -4.007, -3.772, -3.784, -3.394, -3.375, -3.657, -3.425, -3.703, -3.458, -3.431, -3.262, -2.904, -3.284, -3.350, -3.350, -3.020, -3.351, -2.858, 7.286, 7.874, 7.874, 7.863, 7.416, 7.782, 7.572, 7.416, -2.185, -1.875, -2.573, -1.429, -2.017, -1.921, -1.557, -1.789, -2.165, -1.509, -1.876, -2.423, -1.947, -1.979, -2.490, -21.302, -21.319)
	)
	geo$location <- carobiner::fix_name(trimws(gsub(" +", " ", geo$location)), "title")
	geo <- unique(geo)
	# there are two places with this name
	geo <- geo[geo$location != "Moria", ]
	d <- merge(d, geo, by=c("country", "location"), all.x=TRUE)

	# these coordinates are more than 10 km outside the province that the village is in
	wrong <- data.frame(
		adm1 = c("Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amajyepfo", "Amoron'i Mania", "Amoron'i Mania", "Bubanza", "Cankuzo", "Cibitoke", "Gitega", "Gulu", "Gulu", "Gulu", "Gulu", "Gulu", "Karuzi", "Karuzi", "Kirundo", "Kirundo", "Kirundo", "Makamba", "Makamba", "Makamba", "Menabe", "Menabe", "Menabe", "Menabe", "Menabe", "Menabe", "Menabe", "Menabe", "Menabe", "Menabe", "Muyinga", "Muyinga", "Muyinga", "Ngozi", "North West", "North West", "Rutana", "Rutana", "Southern", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Umujyi wa Kigali", "Central"),
		location = c("Kivumu", "Mpinga", "Mubuga", "Karambo", "Nyabitare", "Kiyanza", "Kigarama", "Bushishi", "Gitwa", "Taba", "Rugarama", "Soavina", "Tsaramandroso", "Gahwazi 1", "Kibimba", "Ndava Village", "Kibogoye", "Alii A", "Bira", "Lacic", "Lumule", "Olony", "Rubuga", "Gasasa", "Gatwe", "Ramba", "Rutabo", "Gisenyi", "Kibimba", "Muyange", "Ampanasana", "Bevoay", "Andranofotsy", "Andranomainty", "Bemarivo Atsimo", "Androhibe", "Antanimainty", "Antaninarenina", "Morarano", "Befotaka", "Ndava", "Burima", "Gitwa", "Kibuye", "Malia", "Koya", "Butezi", "Kabingo", "Mamie", "Nyakabungo", "Nyange", "Kamatamu", "Agatare", "Kabeza", "Mubuga", "Murehe", "Kigabiro", "Taba", "Kiyoro", "Nyakariba", "Runyinya", "Rugogwe", "Rwankuba", "Kimathi")
	)
	i <- paste(d$adm1, d$location) %in% paste(wrong$adm1, wrong$location)
	d$longitude[i] <- NA
	d$latitude[i] <- NA
	d$geo_source <- ifelse(is.na(d$longitude), NA, "source not recorded")

	# coordinates of provinces for villages without coordinates.
	# geo_uncertainty is the distance from the center to the farthest point of the province (Natural Earth)
	geo1 <- data.frame(
		adm1 = c("Ngozi", "Karuzi", "Rutana", "Muyinga", "Kirundo", "Ruyigi", "Bubanza", "Makamba", "Cankuzo", "Gitega", "Cibitoke", "South Kivu", "Coast", "Central", "Eastern", "Menabe", "Fitovinany", "Vatovavy", "Atsimo Atsinanana", "Amoron'i Mania", "Umujyi wa Kigali", "Amajyepfo", "Southern", "Northern", "North West", "Gulu"),
		lon = c(29.8249, 30.1625, 29.990, 30.338, 30.0961, 30.248, 29.393, 29.803, 30.551, 29.922, 29.127, 27.704, 39.787, 36.970, 37.247, 45.3106, 48.187, 47.910, 47.258, 46.576, 30.059, 29.645, -12.187, -11.629, -12.465, 32.287),
		lat = c(-2.9108, -3.1039, -3.9283, -2.846, -2.584, -3.476, -3.083, -4.138, -3.218, -3.426, -2.910, -2.551, -2.353, -0.590, -1.373, -19.914, -21.640, -21.028, -23.184, -20.359, -1.944, -2.323, 8.079, 9.327, 9.339, 2.77),
		unc = c(37, 31, 38, 47, 36, 36, 26, 55, 34, 47, 35, 227, 295, 102, 494, 238, 134, 134, 123, 125, 21, 72, 124, 158, 158, 113) * 1000,
		src = "source not recorded"
	)
	geo1$src[geo1$adm1 %in% c("Coast", "Central")] <- "Natural Earth 1:10m, adm1"

	d <- merge(d, geo1, by="adm1", all.x=TRUE)
	i <- is.na(d$longitude) & !is.na(d$lon)
	d$longitude[i] <- d$lon[i]
	d$latitude[i] <- d$lat[i]
	d$geo_source[i] <- d$src[i]
	d$geo_uncertainty <- ifelse(i, d$unc, NA)
	d$geo_from_source <- ifelse(is.na(d$longitude), NA, FALSE)
	d$lon <- d$lat <- d$unc <- d$src <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
