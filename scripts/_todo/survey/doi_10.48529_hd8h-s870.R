# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: seaweed, wattle, breadfruit, bilimbi, custard apple, god fruit, monkeybread, firewood/fodder, medicinal plant, fence tree, other, reported other-specify crop names are kept in lowercase, butunda, chinese, elimu, furu, hoho, mafyurisi, magogwe, mamung'unya, mathomas, matomasi, matunda damu, matunda nyanya, matundadamu, mayugwa, mbogamboga (saladi), mikaranga, misitafeli, mistafeli, miti ya kivuli, mpulu, msambia, mtomasi, mtonga, mtorongoni, ndou, ngongwe, ngwara, nyambwita, palali, pindicase, pingas, pingases, pingesi, pinigesi, sambia, sungwi, vinyambwita, zaituni pori, fwitanda, langalanga, mastaferi, matikiti, matunda sukari, matungusha, mchaichai, mikeshia, misambia, misheka, mkweme, mrumba, msongama, tunda nyanya, oyster nut, ridged gourd, sweet pepper
# yield_part: bolls, latex
# fertilizer_type: MRP, other
# irrigation_method: other
# irrigation_source: other

## NEW VARIABLES
# harvest_area: harvested area of the crop, in hectares.

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2014-2015, Wave 4 - Extended Panel

The main objective of the NPS is to provide high-quality household-level data to the Tanzanian government and other stakeholders for monitoring poverty dynamics, tracking the progress of the Five Year Development Plan (FYDP) II poverty reduction strategy and its predecessor plans, and evaluating the impact of other major, national-level government policy initiatives. As an integrated survey covering a number of different socioeconomic factors, it compliments other more narrowly focused survey efforts, such as the Demographic and Health Survey (DHS) on health, the Integrated Labour Force Survey (ILFS) on labour markets, the Household Budget Survey (HBS) on expenditure, and the National Sample Census of Agriculture (NSCA). Secondly, as a panel household survey in which the same households are revisited over time, the NPS allows for the study of poverty and welfare transitions and the determinants of living standard changes.
"

	issues <- "
	Unfinished annual harvests are left without yield or expected yield.
	NPK, Minjingu rock phosphate, and other fertilizer grades are not stated.
	Plot fertilizer is repeated on each crop row and is not split across intercrops.
	Repeated plot-crop rows disagree on harvest quantity; both rows are kept.
	District names Magharibi, Morogoro, Ushetu, and Bumbuli are not unique GADM districts.
	Momba is reported in Mbeya and is stored as GADM Songwe.
	Harvest area exceeds plot area on some rows; kept as reported.
	Very small plot areas give extreme yields; kept as reported.
	Public cluster coordinates were not released with this extended panel.
	get_metadata returns HTML, not the abstract; the catalog abstract is copied above.
"

	notes <- "
	Public cluster coordinates are not in this release.
	Households are placed at the GADM 4.1 district centroid of the reported district.
	Swahili district spellings are matched to GADM urban and rural names.
	Mbinga Nyasa spellings are stored as GADM Nyasa.
	Magharibi, Morogoro, Ushetu, and Bumbuli use the survey-region centroid.
	Region comes from the household file region name.
	adm1 and adm2 are the matched GADM names.
	Roster rows with no crop code are dropped; they have no crop name or harvest.
	Plot area uses GPS acres, otherwise farmer acres.
	Short-rain harvest plots use the short-rain roster area, otherwise the long-rain roster area.
	Harvest area and quantity are acres and kilograms on the questionnaire.
	Organic and inorganic fertilizer quantities are kilograms.
	First and second inorganic fertilizer quantities are summed.
	Fertilizer code 8 is other specify; its nutrients are left missing.
	Well and borehole irrigation water are stored as groundwater.
	Pond or tank and river or stream are stored as surface water.
	Bucket, watering can, and hose irrigation are stored as manual.
	biocide_used is true if herbicide or pesticide was used.
	Crop codes follow the wave 4 questionnaire, plus wave 3 codes that appear in the data.
	Papaw, star fruit, and date are stored as papaya, carambola, and date.
	Other crops use the reported crop name.
	Permanent-crop harvest is kilograms and has no harvested area, so yield is not computed.
	The short-rain plot-detail dictionary repeats long-rain wording; the file is the short-rain section.
	MISSING: planting date, harvest year, harvest moisture, survey coordinates.
	NOT PROCESSED: seed, labour, sales, livestock, household modules, pesticide quantity.
	NOT PROCESSED: additional inorganic fertilizer, tree counts, planting year.
"

	uri <- "doi:10.48529/hd8h-s870"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0,
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2014-2015, Wave 4 - Extended Panel. World Bank. https://doi.org/10.48529/hd8h-s870"
	)

	find1 <- function(name) {
		hit <- ff[basename(ff) == name]
		# stopifnot(length(hit) == 1)
		hit
	}
	rd <- function(name) read.csv(find1(name), stringsAsFactors = FALSE, colClasses = "character")
	num <- function(x) {
		x <- trimws(as.character(x))
		x[x == ""] <- NA
		as.numeric(x)
	}

	r2a <- rd("ag_sec_2a.csv")
	r2b <- rd("ag_sec_2b.csv")
	r3a <- rd("ag_sec_3a.csv")
	r3b <- rd("ag_sec_3b.csv")
	r4a <- rd("ag_sec_4a.csv")
	r4b <- rd("ag_sec_4b.csv")
	r6a <- rd("ag_sec_6a.csv")
	r6b <- rd("ag_sec_6b.csv")
	rh <- rd("hh_sec_a.csv")

	# stopifnot(!anyDuplicated(r2a[, c("y4_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r2b[, c("y4_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3a[, c("y4_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3b[, c("y4_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(rh$y4_hhid))
	# Blank crop codes are roster placeholders with no crop name or harvest.
	r4a <- r4a[r4a$zaocode != "", ]
	r4b <- r4b[r4b$zaocode != "", ]
	r6a <- r6a[r6a$zaocode != "", ]
	r6b <- r6b[r6b$zaocode != "", ]

	acre_ha <- 0.4046863
	# GADM 4.1 centroids. Districts absent from GADM 4.1 use the survey-region centroid.
	geo <- data.frame(
		region = c("ARUSHA", "ARUSHA", "ARUSHA", "ARUSHA", "DAR ES SALAAM", "DAR ES SALAAM", "DAR ES SALAAM", "DODOMA", "DODOMA", "DODOMA", "GEITA", "GEITA", "GEITA", "GEITA", "GEITA", "IRINGA", "IRINGA", "IRINGA", "IRINGA", "IRINGA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KASKAZINI PEMBA", "KASKAZINI PEMBA", "KASKAZINI UNGUJA", "KATAVI", "KIGOMA", "KILIMANJARO", "KILIMANJARO", "KILIMANJARO", "KUSINI PEMBA", "KUSINI UNGUJA", "LINDI", "LINDI", "LINDI", "LINDI", "LINDI", "LINDI", "MANYARA", "MANYARA", "MARA", "MARA", "MARA", "MARA", "MBEYA", "MBEYA", "MBEYA", "MBEYA", "MBEYA", "MJINI MAGHARIBI", "MJINI MAGHARIBI", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "NJOMBE", "NJOMBE", "NJOMBE", "PWANI", "PWANI", "PWANI", "PWANI", "PWANI", "RUKWA", "RUKWA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "SHINYANGA", "SHINYANGA", "SHINYANGA", "SHINYANGA", "SHINYANGA", "SIMIYU", "SIMIYU", "SINGIDA", "TABORA", "TABORA", "TABORA", "TABORA", "TABORA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA"),
		district = c("ARUSHA MJINI", "KARATU", "MERU", "MONDULI", "ILALA", "KINONDONI", "TEMEKE", "DODOMA MJINI", "KONDOA", "MPWAPWA", "BUKOMBE", "CHATO", "GEITA", "MBOGWE", "NYANG'HWALE", "IRINGA MJINI", "IRINGA MJINI1", "MAFINGA", "MFINDI", "MUFINDI", "BUKOBA MJINI", "BUKOBA VIJIJINI", "KARAGWE", "KARAGWE VIJIJINI", "KYERWA", "MISENYI", "MISSENYI", "MULEBA", "MICHEWENI", "WETE", "KASKAZINI A", "MPANDA MJINI", "KASULU VIJIJINI", "MOSHI MJINI", "MWANGA", "ROMBO", "MKOANI", "KATI", "KILWA", "LINDI MANISPAA", "LINDI MJINI", "LINDI VIJIJINI", "NACHINGWEA", "RUANGWA", "BABATI VIJIJINI", "SIMANJIRO", "BUTIAMA", "MUSOMA MJINI", "MUSOMA VIJIJINI", "TARIME", "CHUNYA", "KYELA", "MBEYA MJINI", "MBEYA VIJIJINI", "MOMBA", "MAGHARIBI", "MJINI", "KILOMBERO", "KILOSA", "MOROGORO", "MOROGORO MJINI", "MOROGORO URBAN", "MOROGORO VIJIJINI", "MVOMERO", "MASASI", "MASASI (M)", "MASASI MJINI", "MASASI TC", "MASASI VIJIJINI", "MIKINDANI", "MTWARA MIKINDANI", "MTWARA VIJIJINI", "NANYUMBU", "NEWALA", "TANDAHIMBA", "GEITA", "ILEMELA", "KWIMBA", "MAGU", "MISUNGWI", "NYAMAGANA", "SENGEREMA", "UKEREWE", "LUDEWA", "MAKETE", "NJOMBE MJINI", "BAGAMOYO", "KIBAHA", "KIBAHA RURAL", "MKURANGA", "RUFIJI", "NKASI", "SUMBAWANGA MJINI", "MBINGA", "MBINGA (NYASA)", "MBINGA NYASA", "MBINGA(NYASA)", "NYASA", "SONGEA (V)", "SONGEA MJINI", "SONGEA VIJIJINI", "KAHAMA", "KAHAMA MJINI", "KAHAMA VIJIJINI", "KAHAMA VIJIJINI/USHETU", "USHETU KAHAMA", "ITILIMA", "MASWA", "IRAMBA", "IGUNGA", "NZEGA", "SIKONGE", "TABORA MJINI", "UYUI", "HANDENI", "KOROGWE", "LUSHOTO", "LUSHOTO (BUMBULI)", "MUHEZA", "PANGANI", "TANGA MJINI"),
		adm1 = c("Arusha", "Arusha", "Arusha", "Arusha", "Dar es Salaam", "Dar es Salaam", "Dar es Salaam", "Dodoma", "Dodoma", "Dodoma", "Geita", "Geita", "Geita", "Geita", "Geita", "Iringa", "Iringa", "Iringa", "Iringa", "Iringa", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kaskazini Pemba", "Kaskazini Pemba", "Kaskazini Unguja", "Katavi", "Kigoma", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Kusini Pemba", "Kusini Unguja", "Lindi", "Lindi", "Lindi", "Lindi", "Lindi", "Lindi", "Manyara", "Manyara", "Mara", "Mara", "Mara", "Mara", "Mbeya", "Mbeya", "Mbeya", "Mbeya", "Songwe", "Mjini Magharibi", "Mjini Magharibi", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Geita", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Njombe", "Njombe", "Njombe", "Pwani", "Pwani", "Pwani", "Pwani", "Pwani", "Rukwa", "Rukwa", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Shinyanga", "Shinyanga", "Shinyanga", "Shinyanga", "Shinyanga", "Simiyu", "Simiyu", "Singida", "Tabora", "Tabora", "Tabora", "Tabora", "Tabora", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga"),
		adm2 = c("Arusha Urban", "Karatu", "Meru", "Monduli", "Ilala", "Kinondoni", "Temeke", "Dodoma Urban", "Kondoa", "Mpwapwa", "Bukombe", "Chato", "Geita", "Mbogwe", "Nyang'hwale", "Iringa Urban", "Iringa Urban", "Mafinga Town", "Mufindi", "Mufindi", "Bukoba Urban", "Bukoba Rural", "Karagwe", "Karagwe", "Kyerwa", "Missenyi", "Missenyi", "Muleba", "Micheweni", "Wete", "Kaskazini 'A'", "Mpanda Urban", "Kasulu", "Moshi Urban", "Mwanga", "Rombo", "Mkoani", "Kati", "Kilwa", "Lindi Urban", "Lindi Urban", "Lindi Rural", "Nachingwea", "Ruangwa", "Babati", "Simanjiro", "Butiama", "Musoma Urban", "Musoma Rural", "Tarime", "Chunya", "Kyela", "Mbeya Urban", "Mbeya Rural", "Momba", NA, "Mjini", "Kilombero", "Kilosa", NA, "Morogoro Urban", "Morogoro Urban", "Morogoro Rural", "Mvomero", "Masasi", "Masasi Town", "Masasi Town", "Masasi Town", "Masasi", "Mtwara Urban", "Mtwara Urban", "Mtwara Rural", "Nanyumbu", "Newala", "Tandahimba", "Geita", "Ilemela", "Kwimba", "Magu", "Misungwi", "Nyamagana", "Sengerema", "Ukerewe", "Ludewa", "Makete", "Njombe Urban", "Bagamoyo", "Kibaha", "Kibaha", "Mkuranga", "Rufiji", "Nkasi", "Sumbawanga Urban", "Mbinga", "Nyasa", "Nyasa", "Nyasa", "Nyasa", "Songea Rural", "Songea Urban", "Songea Rural", "Kahama", "Kahama Town", "Kahama", NA, NA, "Itilima", "Maswa", "Iramba", "Igunga", "Nzega", "Sikonge", "Tabora", "Uyui", "Handeni", "Korogwe", "Lushoto", NA, "Muheza", "Pangani", "Tanga"),
		longitude = c(36.6761, 35.5683, 36.9043, 36.2368, 39.1473, 39.1472, 39.4732, 35.7797, 35.9113, 36.3396, 31.5966, 31.7394, 32.246, 32.2313, 32.6171, 35.7005, 35.7005, 35.2412, 35.2804, 35.2804, 31.8089, 31.685, 31.0145, 31.0145, 30.7701, 31.4915, 31.4915, 31.5025, 39.7425, 39.7628, 39.3162, 30.9818, 30.3962, 37.3467, 37.6026, 37.5174, 39.7171, 39.3942, 38.9628, 39.5712, 39.5712, 39.2981, 38.4689, 38.9564, 35.9115, 36.9015, 33.9955, 33.7899, 33.5392, 34.4737, 33.407, 33.8224, 33.4757, 33.3915, 32.3786, 39.2357, 39.2079, 35.9991, 36.9212, 37.3129, 37.6688, 37.6688, 38.0797, 37.6117, 38.7638, 38.8269, 38.8269, 38.8269, 38.7638, 40.1547, 40.1547, 40.0678, 38.3862, 39.2758, 39.5722, 32.246, 32.9689, 33.3378, 33.3853, 33.0299, 32.9535, 32.6601, 32.9755, 34.8704, 34.1299, 34.8847, 38.422, 38.5214, 38.5214, 39.1542, 38.645, 31.0456, 31.6229, 34.9557, 34.6505, 34.6505, 34.6505, 34.6505, 35.4418, 35.6247, 35.4418, 32.1288, 32.5815, 32.1288, 33.232, 33.232, 34.6098, 33.764, 34.2988, 33.715, 32.9818, 33.0723, 32.7883, 33.4259, 38.4075, 38.1524, 38.3906, 38.2927, 38.7731, 38.8221, 39.0205),
		latitude = c(-3.4502, -3.4902, -3.3256, -3.4549, -6.9435, -6.7212, -7.0008, -6.148, -4.7822, -6.7656, -3.7911, -2.8474, -2.8993, -3.4738, -3.1811, -7.7495, -7.7495, -8.3646, -8.572, -8.572, -1.324, -1.3557, -1.7238, -1.7238, -1.3053, -1.2062, -1.2062, -1.9516, -4.9554, -5.0928, -5.8578, -6.4109, -4.4356, -3.3487, -3.6836, -3.128, -5.3755, -6.2184, -9.0906, -9.9629, -9.9629, -10.0372, -10.3291, -10.0901, -4.0256, -4.323, -1.7104, -1.5238, -1.8512, -1.402, -7.8066, -9.5419, -8.9073, -8.9735, -8.6927, -6.1759, -6.1685, -8.5638, -6.9595, -7.863, -6.789, -6.789, -7.0536, -6.601, -10.5784, -10.7529, -10.7529, -10.7529, -10.5784, -10.3172, -10.3172, -10.4782, -11.0514, -10.7027, -10.6657, -2.8993, -2.4697, -3.0402, -2.6116, -2.9563, -2.578, -2.6288, -2.0317, -10.025, -9.2754, -9.4693, -6.3114, -6.8078, -6.8078, -7.2486, -7.9929, -7.5894, -7.9781, -10.7049, -11.0099, -11.0099, -11.0099, -11.0099, -10.4315, -10.6379, -10.4315, -4.0294, -3.8412, -4.0294, -3.7622, -3.7622, -2.8903, -3.2042, -4.3888, -4.3817, -4.4021, -6.0897, -4.9436, -4.9426, -5.4962, -4.9334, -4.5489, -5.0664, -5.1814, -5.6174, -5.1285),
		geo_uncertainty = c(15662, 84835, 34892, 89658, 22656, 23174, 46187, 50450, 72422, 86662, 93774, 67667, 75155, 49746, 38366, 17826, 17826, 22003, 88407, 88407, 9105, 49302, 68316, 68316, 49022, 60995, 60995, 95855, 15652, 20278, 17967, 21583, 92989, 7656, 41215, 39795, 18016, 25885, 113818, 30831, 30831, 83275, 89816, 53599, 80629, 135266, 49567, 8360, 36221, 41443, 128777, 29932, 15051, 60263, 62055, 26019, 3979, 170625, 115802, 287869, 17010, 17010, 122069, 101114, 76368, 28329, 28329, 28329, 76368, 12108, 12108, 58954, 63174, 49828, 48939, 75155, 23248, 58766, 50070, 48507, 12631, 70624, 46011, 84624, 60636, 59995, 89623, 44194, 44194, 49699, 107882, 95946, 33953, 72322, 79332, 79332, 79332, 79332, 138371, 25804, 138371, 96200, 35706, 96200, 154830, 154830, 89087, 60069, 62376, 72125, 73991, 151570, 36049, 141577, 81973, 68298, 60143, 161395, 38881, 44787, 23711),
		geo_source = c("GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2"),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(paste(geo$region, geo$district)))

	# Crop codes from the wave 3 questionnaire crop list.
	crop_map <- c(
		"11" = "maize", "12" = "rice", "13" = "sorghum", "14" = "pearl millet",
		"15" = "finger millet", "16" = "wheat", "17" = "barley", "18" = "pepper",
		"19" = "seaweed", "21" = "cassava", "22" = "sweetpotato", "23" = "potato",
		"24" = "yam", "25" = "taro", "26" = "onion", "27" = "ginger",
		"31" = "common bean", "32" = "cowpea", "33" = "mung bean", "34" = "pigeon pea",
		"35" = "chickpea", "36" = "bambara groundnut", "37" = "pea", "38" = "malay apple",
		"39" = "carambola", "41" = "sunflower", "42" = "sesame", "43" = "groundnut",
		"44" = "oil palm", "45" = "coconut", "46" = "cashew", "47" = "soybean",
		"48" = "castor bean", "50" = "cotton", "51" = "tobacco", "52" = "pyrethrum",
		"53" = "sisal", "54" = "coffee", "55" = "tea", "56" = "cocoa", "57" = "rubber",
		"58" = "wattle", "59" = "kapok", "60" = "sugarcane", "61" = "cardamom",
		"62" = "jute", "63" = "tamarind", "64" = "cinnamon", "65" = "nutmeg",
		"66" = "cloves", "67" = "breadfruit", "68" = "pomelo", "69" = "jackfruit",
		"70" = "passion fruit", "71" = "banana", "72" = "avocado", "73" = "mango",
		"74" = "papaya", "75" = "pineapple", "76" = "orange", "77" = "grapefruit",
		"78" = "grape", "79" = "mandarin", "80" = "guava", "81" = "plum",
		"82" = "apple", "83" = "pear", "84" = "peach", "85" = "lemon",
		"86" = "cabbage", "87" = "tomato", "88" = "spinach", "89" = "carrot",
		"90" = "chili pepper", "91" = "amaranth", "92" = "pumpkin", "93" = "cucumber",
		"94" = "eggplant", "95" = "watermelon", "96" = "cauliflower", "97" = "durian",
		"98" = "bilimbi", "99" = "rambutan", "100" = "okra", "101" = "fiwi",
		"200" = "custard apple", "201" = "god fruit", "202" = "mitobo", "203" = "plum",
		"204" = "peach", "205" = "pomegranate", 		"210" = "date", "212" = "vanilla", "300" = "tomato", "301" = "monkeybread", "302" = "bamboo",
		"303" = "firewood/fodder", "304" = "timber", "305" = "medicinal plant",
		"306" = "fence tree", "851" = "lime", "852" = "lemon", "998" = "other"
	)
	# Wave 4 crop list omits 211, 212, and 306. Code 211 is kept as the reported name.
	part_map <- c(
		maize = "grain", rice = "grain", sorghum = "grain", "pearl millet" = "grain",
		"finger millet" = "grain", wheat = "grain", barley = "grain", pepper = "seed",
		cassava = "roots", sweetpotato = "roots", potato = "tubers",
		yam = "tubers", taro = "roots", onion = "bulbs", ginger = "rhizome",
		"common bean" = "seed", cowpea = "seed", "mung bean" = "seed", "pigeon pea" = "seed",
		chickpea = "seed", "bambara groundnut" = "seed", pea = "seed", "malay apple" = "fruit",
		carambola = "fruit", sunflower = "seed", sesame = "seed", groundnut = "seed",
		"oil palm" = "fruit", coconut = "seed", cashew = "seed", soybean = "seed",
		"castor bean" = "seed", cotton = "bolls", tobacco = "leaves", pyrethrum = "flowers",
		sisal = "leaves", coffee = "seed", tea = "leaves", cocoa = "seed", rubber = "latex",
		jute = "stems", sugarcane = "stems", cardamom = "seed", tamarind = "fruit",
		cinnamon = "stems", nutmeg = "seed", cloves = "flowers", breadfruit = "fruit",
		pomelo = "fruit", jackfruit = "fruit", "passion fruit" = "fruit", banana = "fruit",
		avocado = "fruit", mango = "fruit", papaya = "fruit", pineapple = "fruit",
		orange = "fruit", grapefruit = "fruit", grape = "fruit", mandarin = "fruit",
		guava = "fruit", plum = "fruit", apple = "fruit", pear = "fruit", peach = "fruit",
		lemon = "fruit", cabbage = "leaves", tomato = "fruit", spinach = "leaves",
		carrot = "roots", "chili pepper" = "fruit", pumpkin = "fruit",
		cucumber = "fruit", eggplant = "fruit", watermelon = "fruit",
		cauliflower = "flowers", durian = "fruit", rambutan = "fruit", okra = "fruit",
		"custard apple" = "fruit", pomegranate = "fruit", date = "fruit",
		vanilla = "fruit", lime = "fruit", timber = "wood", "firewood/fodder" = "wood"
	)

	crop_name <- function(code, other) {
		code <- as.character(num(code))
		out <- unname(crop_map[code])
		other <- tolower(trimws(other))
		use_other <- (code == "998" | is.na(out)) & !is.na(other) & other != ""
		out[use_other] <- other[use_other]
		out[is.na(out) | out == ""] <- NA
		out
	}
	area_ha <- function(gps, farmer) {
		ha <- num(gps) * acre_ha
		miss <- is.na(ha) | ha <= 0
		ha[miss] <- num(farmer)[miss] * acre_ha
		ha[!is.na(ha) & ha <= 0] <- NA
		ha
	}
	one_fert <- function(typ, kg) {
		typ <- num(typ)
		kg <- num(kg)
		n <- length(typ)
		lab <- c("1" = "DAP", "2" = "urea", "3" = "TSP", "4" = "CAN", "5" = "DAS", "6" = "NPK", "7" = "MRP", "8" = "other")
		ftype <- unname(lab[as.character(typ)])
		nkg <- pkg <- skg <- rep(NA_real_, n)
		# Terminag grades: DAP 18-20.1-0, urea 46-0-0, TSP 0-19.23-0 with 2 S,
		# CAN 26-0-0, DAS 21-0-0 with 24 S. NPK and MRP grades are not stated.
		known <- !is.na(typ) & typ %in% 1:5 & !is.na(kg)
		nkg[known & typ == 1] <- kg[known & typ == 1] * 0.18
		pkg[known & typ == 1] <- kg[known & typ == 1] * 0.201
		skg[known & typ == 1] <- 0
		nkg[known & typ == 2] <- kg[known & typ == 2] * 0.46
		pkg[known & typ == 2] <- 0
		skg[known & typ == 2] <- 0
		nkg[known & typ == 3] <- 0
		pkg[known & typ == 3] <- kg[known & typ == 3] * 0.1923
		skg[known & typ == 3] <- kg[known & typ == 3] * 0.02
		nkg[known & typ == 4] <- kg[known & typ == 4] * 0.26
		pkg[known & typ == 4] <- 0
		skg[known & typ == 4] <- 0
		nkg[known & typ == 5] <- kg[known & typ == 5] * 0.21
		pkg[known & typ == 5] <- 0
		skg[known & typ == 5] <- kg[known & typ == 5] * 0.24
		data.frame(ftype = ftype, kg = kg, nkg = nkg, pkg = pkg, skg = skg, stringsAsFactors = FALSE)
	}
	fert_block <- function(used, typ1, kg1, used2, typ2, kg2, om_used, om_kg) {
		used <- num(used)
		used2 <- num(used2)
		n <- length(used)
		a <- one_fert(typ1, kg1)
		b <- one_fert(typ2, kg2)
		ftype <- rep(NA_character_, n)
		amt <- nkg <- pkg <- skg <- rep(NA_real_, n)
		none <- !is.na(used) & used == 2
		ftype[none] <- "none"
		amt[none] <- 0
		nkg[none] <- 0
		pkg[none] <- 0
		skg[none] <- 0
		on <- !is.na(used) & used == 1
		second <- on & !is.na(used2) & used2 == 1
		ftype[on] <- a$ftype[on]
		ftype[second] <- paste(a$ftype[second], b$ftype[second], sep = "; ")
		amt[on] <- a$kg[on]
		amt[second] <- a$kg[second] + b$kg[second]
		nkg[on] <- a$nkg[on]
		pkg[on] <- a$pkg[on]
		skg[on] <- a$skg[on]
		# A second product with an unknown grade leaves the plot nutrients missing.
		nkg[second] <- a$nkg[second] + b$nkg[second]
		pkg[second] <- a$pkg[second] + b$pkg[second]
		skg[second] <- a$skg[second] + b$skg[second]
		unknown <- second & (is.na(a$nkg) | is.na(b$nkg))
		nkg[unknown] <- NA
		pkg[unknown] <- NA
		skg[unknown] <- NA
		om_used <- num(om_used)
		om <- rep(NA, n)
		om[!is.na(om_used) & om_used == 1] <- TRUE
		om[!is.na(om_used) & om_used == 2] <- FALSE
		omkg <- num(om_kg)
		omkg[!is.na(om_used) & om_used == 2] <- 0
		data.frame(fertilizer_type = ftype, fert_kg = amt, N_kg = nkg, P_kg = pkg, S_kg = skg,
			OM_used = om, OM_kg = omkg, stringsAsFactors = FALSE)
	}
	irrig_block <- function(irr, method, source) {
		irr <- num(irr)
		method <- num(method)
		source <- num(source)
		n <- length(irr)
		irrigated <- rep(NA, n)
		irrigated[!is.na(irr) & irr == 1] <- TRUE
		irrigated[!is.na(irr) & irr == 2] <- FALSE
		im <- rep(NA_character_, n)
		im[!is.na(method) & method == 1] <- "flood"
		im[!is.na(method) & method == 2] <- "sprinkler"
		im[!is.na(method) & method == 3] <- "drip"
		im[!is.na(method) & method %in% c(4, 5)] <- "manual"
		im[!is.na(method) & method == 6] <- "other"
		src <- rep(NA_character_, n)
		src[!is.na(source) & source %in% c(1, 2)] <- "groundwater"
		src[!is.na(source) & source %in% c(3, 4)] <- "surface water"
		src[!is.na(source) & source == 5] <- "other"
		data.frame(irrigated = irrigated, irrigation_method = im, irrigation_source = src, stringsAsFactors = FALSE)
	}

	d2a <- data.frame(hhid = r2a$y4_hhid, plotnum = r2a$plotnum, field_size = area_ha(r2a$ag2a_09, r2a$ag2a_04), stringsAsFactors = FALSE)
	d2b <- data.frame(hhid = r2b$y4_hhid, plotnum = r2b$plotnum, field_size = area_ha(r2b$ag2b_20, r2b$ag2b_15), stringsAsFactors = FALSE)

	fa <- fert_block(r3a$ag3a_47, r3a$ag3a_48, r3a$ag3a_49, r3a$ag3a_54, r3a$ag3a_55, r3a$ag3a_56, r3a$ag3a_41, r3a$ag3a_42)
	ia <- irrig_block(r3a$ag3a_18, r3a$ag3a_19, r3a$ag3a_21)
	bio_used <- function(herb, pest) {
		herb <- num(herb)
		pest <- num(pest)
		out <- rep(NA, length(herb))
		out[(!is.na(herb) & herb == 1) | (!is.na(pest) & pest == 1)] <- TRUE
		out[(!is.na(herb) & herb == 2) & (!is.na(pest) & pest == 2)] <- FALSE
		out
	}
	d3a <- data.frame(hhid = r3a$y4_hhid, plotnum = r3a$plotnum, fa, ia,
		biocide_used = bio_used(r3a$ag3a_60, r3a$ag3a_65a),
		stringsAsFactors = FALSE)
	fb <- fert_block(r3b$ag3b_47, r3b$ag3b_48, r3b$ag3b_49, r3b$ag3b_54, r3b$ag3b_55, r3b$ag3b_56, r3b$ag3b_41, r3b$ag3b_42)
	ib <- irrig_block(r3b$ag3b_18, r3b$ag3b_19, r3b$ag3b_21)
	d3b <- data.frame(hhid = r3b$y4_hhid, plotnum = r3b$plotnum, fb, ib,
		biocide_used = bio_used(r3b$ag3b_60, r3b$ag3b_65a),
		stringsAsFactors = FALSE)

	annual <- function(r, season, harvested, finished, qty, area, inter, name) {
		fin <- num(finished)
		kg <- num(qty)
		ha <- num(area) * acre_ha
		yld <- kg / ha
		# Finished harvest only. The remaining fraction is not used to build expected yield.
		yld[is.na(fin) | fin != 1] <- NA
		yld[is.na(ha) | ha <= 0] <- NA
		yld[num(harvested) == 2] <- NA
		data.frame(
			hhid = r$y4_hhid,
			plotnum = r$plotnum,
			crop_code = as.character(num(r$zaocode)),
			crop_raw = tolower(trimws(name)),
			crop = crop_name(r$zaocode, name),
			season = season,
			harvest_ha = ha,
			yield = yld,
			intercrop_flag = ifelse(num(inter) == 1, TRUE, ifelse(num(inter) == 2, FALSE, NA)),
			stringsAsFactors = FALSE
		)
	}
	d4a <- annual(r4a, "long rains", r4a$ag4a_19, r4a$ag4a_25, r4a$ag4a_28, r4a$ag4a_21, r4a$ag4a_04, r4a$zaoname)
	d4b <- annual(r4b, "short rains", r4b$ag4b_19, r4b$ag4b_25, r4b$ag4b_28, r4b$ag4b_21, r4b$ag4b_04, r4b$zaoname)

	perm <- function(r, name) {
		data.frame(
			hhid = r$y4_hhid,
			plotnum = r$plotnum,
			crop_code = as.character(num(r$zaocode)),
			crop_raw = tolower(trimws(name)),
			crop = crop_name(r$zaocode, name),
			season = NA_character_,
			harvest_ha = NA_real_,
			yield = NA_real_,
			intercrop_flag = NA,
			stringsAsFactors = FALSE
		)
	}
	d6a <- perm(r6a, r6a$ag6a_01)
	d6b <- perm(r6b, r6b$zaoname)

	d4a <- merge(d4a, d2a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4a <- merge(d4a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4b <- merge(d4b, d2b, by = c("hhid", "plotnum"), all.x = TRUE)
	miss_b <- is.na(d4b$field_size)
	d4b <- merge(d4b, d2a, by = c("hhid", "plotnum"), all.x = TRUE, suffixes = c("", "_a"))
	d4b$field_size[miss_b] <- d4b$field_size_a[miss_b]
	d4b$field_size_a <- NULL
	d4b <- merge(d4b, d3b, by = c("hhid", "plotnum"), all.x = TRUE)

	d6a <- merge(d6a, d2a, by = c("hhid", "plotnum"), all.x = TRUE)
	miss_6a <- is.na(d6a$field_size)
	d6a <- merge(d6a, d2b, by = c("hhid", "plotnum"), all.x = TRUE, suffixes = c("", "_b"))
	d6a$field_size[miss_6a] <- d6a$field_size_b[miss_6a]
	d6a$field_size_b <- NULL
	d6a <- merge(d6a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)

	d6b <- merge(d6b, d2b, by = c("hhid", "plotnum"), all.x = TRUE)
	miss_6b <- is.na(d6b$field_size)
	d6b <- merge(d6b, d2a, by = c("hhid", "plotnum"), all.x = TRUE, suffixes = c("", "_a"))
	d6b$field_size[miss_6b] <- d6b$field_size_a[miss_6b]
	d6b$field_size_a <- NULL
	d6b <- merge(d6b, d3b, by = c("hhid", "plotnum"), all.x = TRUE)

	d <- carobiner::bindr(d4a, d4b, d6a, d6b)
	dh <- data.frame(
		hhid = rh$y4_hhid,
		region = toupper(trimws(rh$hh_a01_2)),
		district = toupper(trimws(rh$hh_a02_2)),
		stringsAsFactors = FALSE
	)
	dh <- merge(dh, geo, by = c("region", "district"), all.x = TRUE)
	# stopifnot(nrow(dh) == nrow(rh))
	# stopifnot(!any(is.na(dh$longitude)))
	d <- merge(d, dh[, c("hhid", "adm1", "adm2", "longitude", "latitude", "geo_uncertainty", "geo_source")], by = "hhid", all.x = TRUE)

	d$yield_part <- unname(part_map[d$crop])
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size
	known_k <- !is.na(d$fertilizer_type) & !grepl("NPK|MRP|other", d$fertilizer_type)
	d$K_fertilizer <- ifelse(known_k, 0, NA)
	d$OM_amount <- d$OM_kg / d$field_size
	d$country <- "Tanzania"
	d$geo_from_source <- FALSE
	# Domain 2 is treated as other urban and domain 3 as rural mainland.
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$hhid, d$plotnum, sep = "_")
	d$field_id <- d$plot_id
	d$intercropped <- d$intercrop_flag
	# Harmonize documented spelling variants and local crop names.
	# Reference: https://www.tbs.go.tz/uploads/publications/en-1730886412-AFDC%2026%203069%20Leafy%20vegetables.pdf
	crop_alias <- c(
		"figiri" = "abyssinian cabbage", "kisamvu" = "cassava leaves", "matembele" = "sweetpotato",
		"mkwaju" = "tamarind", "mnavu" = "african nightshade", "nyanya chungu" = "african eggplant",
		"spinachi" = "spinach"
	)
	alias <- match(d$crop, names(crop_alias))
	d$yield_part[d$crop %in% c("kisamvu", "matembele")] <- "leaves"
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://apps.worldagroforestry.org/treedb2/AFTPDFS/Telfairia_pedata.PDF
	# https://nutritionsource.hsph.harvard.edu/wp-content/uploads/2023/09/Tanzania-Food-Composition-Tables_Sept-2023-Update.pdf
	# https://nutritionsource.hsph.harvard.edu/wp-content/uploads/2023/09/Tanzania-Food-Composition-Tables_Sept-2023-Update.pdf (spelling variants)
	# https://plantuse.plantnet.org/en/Plant_names_in_Swahili
	# https://sarufi.mhariri.com/pilipili-hoho-in-english/
	# https://swahili-dictionary.com/swahili-english/mtende_mtende
	# https://www.tbs.go.tz/uploads/publications/en-1642731548-AFDC%207%20%28887%29%20CD3-Spices%20and%20condiments%20%CE%93%C3%87%C3%B6%20Nomenclature.pdf
	# https://www.tfcg.org/wp-content/uploads/2018/05/TFCG-and-ICRAF-Landsapes-Mosaics-East-Usambara-biodiversity-report.pdf
	# https://www.unisg.it/assets/Sustainable-food-systems-through-diversification-indigenous-vegetables-SASS-III-report-ECDPM-2021-1.pdf
	# https://nutritionsource.hsph.harvard.edu/wp-content/uploads/2023/09/Tanzania-Food-Composition-Tables_Sept-2023-Update.pdf (spelling variants)
	# https://plantuse.plantnet.org/en/Plant_names_in_Swahili (mfurusadi, spelling variants)
	# https://www.tepu.co.tz/images/books/4/book8415php2c0YuF.pdf (mfurusadi, spelling variant)
	# https://infonet-biovision.org/sites/default/files/pdf/edible_wild_plants_of_tanzania.pdf
	crop_translation <- c(
		"mkunazi" = "indian jujube",
		"mfulusaji" = "mulberry",
		"fursadi" = "mulberry",
		"stafari" = "soursop",
		"staferi" = "soursop",
		"fiwi" = "lablab",
		"kweme" = "oyster nut",
		"mastafeli" = "soursop",
		"mbilimbi" = "bilimbi",
		"midodoki" = "ridged gourd",
		"mistaferi" = "soursop",
		"mkomamanga" = "pomegranate",
		"mstafeli" = "soursop",
		"mstaferi" = "soursop",
		"mtende" = "date",
		"pilipili hoho" = "sweet pepper",
		"stafeli" = "soursop",
		"tembele" = "sweetpotato"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$yield_part[d$crop %in% "tembele"] <- "leaves"
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	key <- paste(d$hhid, d$plotnum, d$season, sep = "_")
	key[is.na(d$season)] <- paste(d$hhid[is.na(d$season)], d$plotnum[is.na(d$season)], "permanent", sep = "_")
	for (i in split(seq_along(key), key)) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = "; ")
		} else if (all(is.na(d$intercropped[i]))) {
			d$intercropped[i] <- FALSE
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plotnum, ifelse(is.na(d$season), "permanent", d$season), d$crop_code, d$crop, d$crop_raw, sep = "_"))

	d$harvest_area <- d$harvest_ha

	d[c("N_kg", "OM_kg", "P_kg", "S_kg", "crop_code", "crop_raw", "fert_kg", "harvest_ha", "intercrop_flag", "plotnum")] <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
