# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_yield: yield of all potato varieties on the field together (kg/ha, fresh tubers)
# variety_seed_fraction: share of the variety in the weight of the potato seed planted on the field (0-1)
# frost_damage: did severe frost damage the potato crop of the household? (TRUE/FALSE)
# extension_contact: did the household have contact with an extension worker or researcher? (TRUE/FALSE)

## NEW VALUES
# crop: ulluco (Ullucus tuberosus), oca (Oxalis tuberosa), mashua (Tropaeolum tuberosum), canihua (Chenopodium pallidicaule), arracacha (Arracacia xanthorrhiza)
# fertilizer_type: phosphate, nitrate, sulphate, potash, micronutrients (type known, product not known)
# OM_type: sheep manure, guinea pig manure, alpaca manure, donkey manure
# animal: alpaca, llama

carob_script <- function(path) {

"
Replication data for: Adoption and diffusion of potato varieties in Peru

For more than 40 years CIP has worked with the potato breeding program of the National Institute of Agriculture Innovation (INIA) in Peru to develop new genetic material. More than 34 improved varieties have been released in the country under this collaborative framework. Canchan (released in 1990) and Amarilis (1993) are amongst the most popular. Recently released varieties such as Unica (1998) and Serranita (2006) seem to be increasing their adoption rates. Besides meeting market needs, these varieties have higher yields and reduce production costs, increasing farmers' income and reducing the environmental footprint through lower pesticide use. Estimates of adoption of these varieties have been obtained in the past from expert opinions, or are only partial approximations based on local level studies. Lack of a nationally representative sample has constrained the validity of these estimations and the ability of drawing rigorous conclusions about farmers' drivers of adoption. These estimates and conclusions are a crucial feedback to adjust breeding strategies while developing new varieties. This database collected during the 2013 growing season were conducted from a nationally representative sample of 1098 potato farmers in 120 communities. The objectives of these database were to quantify adoption and diffusion of improved potato varieties in the most representative production regions of Peru; and to identify adoption determinants of improved potato varieties in Peru and estimate their impacts.
"

issues <- "
	Yields may be too low where only a part of the parcel was planted; the planted area is not recorded.
	Maize, oats, pea and faba bean may be dry or green (or forage); the questionnaire does not say.
	Parcels 0726-2 and 0726-3, and 1062-5 and 1062-6, have swapped potato harvests in the two harvest tables.
	For 17 other parcels the potato harvest differs between the two harvest tables; the variety table was used.
	The labour table does not name the parcel; the largest potato parcel is assumed.
	Pachani (Asuncion, Cajamarca) has coordinates 18 km east of the district center; kept as reported.
"

notes <- "
	A record is a crop, or a potato variety, on a parcel. field_id is the household and parcel number.
	Communities, districts and provinces are from Annex 1 of the report (publication), linked with the first five characters of CodigoGeog.
	Codes of 17 households with a typing error were corrected with the coordinates and numbers of households in the report.
	In the report, the names of Huacachi and San Marcos, and of Macate and San Juan de Chullin, are swapped (GPS).
	Coordinates are of the community. Those such as 08d07.2'40'' are degrees and decimal minutes (7.240').
	No or wrong coordinates (Ayacucho, Huancavelica, Cochas, La Libertad (Ambo), Huaman, Choras): center of the district.
	Units of area and weight were converted with the sizes that are in the data for each record.
	yield is for parcels with a single crop, and for potato a single variety. Other harvests have no known area.
	field_yield is all potato on the parcel / area; it is repeated for each variety (use one record per field_id).
	Impossible or far too low yields are NA (potato < 500 or > 80,000 kg/ha; others: see 'crops'): 97 of 945 for potato, 82 of 528 for other crops.
	Yield and amounts per ha are NA for parcels < 0.01 ha, and if the seed rate is < 100 or > 10,000 kg/ha.
	Fertilizer rates > 3500 kg/ha and labour > 2000 person-days/ha are NA.
	The Yungay harvests of household 0345 were moved from parcel 1 to parcels 2 and 3 (see the harvest table).
	Fertilizer, manure, pesticides, land preparation, irrigation and labour are for the largest potato parcel only.
	Fertilizer code 6 is 'phosphate', often DAP; N and P are NA if it was used. Brands are 'unknown'.
	insecticide_times and fungicide_times are for the product that was used most often.
	planting_date: the questionnaire refers to seed used in 2011. harvest_date is NA for November and December (2011 or 2012).
	variety_type follows Annex 3 of the report; it is only given for the main varieties.
	The report has mean potato yields of 10.9 and 11.1 t/ha; the mean field_yield is 10.8 t/ha.
	seed_rate and yield limits also remove parcels that were only partly planted with potato.
	crop_price is what the household got for the variety (mean weighted by amount), not specific to a parcel.
	livestock is in long, by hhid.
	NOT PROCESSED
	Harvests of the 1645 variety records on parcels with several varieties, and 643 on parcels with other crops: no area.
	Names of people, rental and irrigation costs, wages, fertilizer cost, farm tools, household goods, housing.
	Pesticide products and doses: codes 1 to 9 are not explained in the dictionary.
	Social capital, knowledge and scores of varieties, seed shortage, constraints, credit, purchase of potato for food.
"

	uri <- "doi:10.21223/P3/MDNLI6"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = "doi:10.4160/9789290602118",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;field_yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "STC_Survey_2017_Febrero09-2018.accdb"]

	tabs <- c(general="Pag02DatosGenerales", people="Pag02ComposicionHogar", land="Pag04Tenencia de Tierra",
		harvest="Pag05EstimacionesCosecha", potato="Pag07-08ProduccionDePapa", inputs="Pag10UsoInsumos",
		pesticide="Pag11ControlQuimico", labour="Pag11UsoManoObra", constraint="Pag12LimitantesCultivoPapa",
		market="Pag13ParticipacionMercado", assets="Pag14CaracteristicasBienesHogar", extension="Pag15Extension&Credito")
	ch <- RODBC::odbcConnectAccess2007(f)
	# as.is=TRUE because the text codes and dates should not be converted.
	# The driver can return text as windows-1252; names with an accent lose that letter (P1EduAos)
	r <- lapply(tabs, function(tab) {
		x <- RODBC::sqlQuery(ch, paste0("SELECT * FROM [", tab, "]"), as.is=TRUE, stringsAsFactors=FALSE)
		names(x) <- gsub("[^A-Za-z0-9_]", "", iconv(names(x), "", "ASCII", sub=""))
		i <- sapply(x, is.character)
		x[i] <- lapply(x[i], function(v) {
			v <- trimws(ifelse(validUTF8(v), v, iconv(v, "windows-1252", "UTF-8")))
			ifelse(v == "", NA, v)
		})
		# text or number, depending on the driver
		x$hhid <- sprintf("%04d", as.integer(x$CodigoEnc))
		x
	})
	RODBC::odbcClose(ch)

	r1 <- r$general
	r2 <- r$people
	r3 <- r$land
	r4 <- r$harvest
	r5 <- r$potato
	r6 <- r$inputs
	r7 <- r$pesticide
	r8 <- r$labour
	r9 <- r$constraint
	r10 <- r$market
	r11 <- r$assets
	r12 <- r$extension

	## households
	d1 <- data.frame(
		hhid = r1$hhid,
		community = substr(toupper(r1$CodigoGeog), 1, 5),
		# date, or text such as 2013-03-07 00:00:00
		interview_date = substr(as.character(r1$P0FechaEnt), 1, 10),
		elevation = as.numeric(r1$P0Altitud),
		n_fields = as.integer(r1$P3ATotalParcelas)
	)
	# the survey was from November 2012 to July 2013
	d1$interview_date[which(d1$interview_date < "2012-11-01" | d1$interview_date > "2013-07-31")] <- NA
	d1$elevation[which(d1$elevation == 0)] <- NA

	# typing errors in the code
	codes <- data.frame(
		hhid = c("0108", "0213", "0220", "0221", "0253", "0279", "0280", "0347", "0475", "0541", "0543", "0545", "0599", "0688", "0935", "1092", "1095"),
		fixed = c("CU323", "AP112", "AP112", "AP112", "LL523", "LL434", "LL434", "LL111", "HC111", "HC412", "HC412", "HC412", "HC511", "JU132", "PU611", "HV211", "HV211")
	)
	d1 <- merge(d1, codes, by="hhid", all.x=TRUE)
	d1$community <- ifelse(is.na(d1$fixed), d1$community, d1$fixed)
	d1$fixed <- NULL

	# Annex 1 of the report. uncertainty: radius of the district, if the coordinates are its center
	geo <- matrix(c(
		"CU114", "Cusco", "Anta", "Anta", "Chacan", -72.1334, -13.4372, NA,
		"CU223", "Cusco", "Canas", "Kunturkanki", "Descanso", -71.3077, -14.5347, NA,
		"CU323", "Cusco", "Chumbivilcas", "Colquemarca", "Charamuray", -72.0561, -14.2453, NA,
		"CU411", "Cusco", "Espinar", "Pallpata", "Antacama", -71.2096, -14.8905, NA,
		"CU421", "Cusco", "Espinar", "Pichigua", "Mamanocca", -71.4091, -14.7291, NA,
		"CU443", "Cusco", "Espinar", "Coporaque", "Apachaco", -71.5349, -14.8723, NA,
		"CU513", "Cusco", "Paucartambo", "Colquepata", "Inka Paucar", -71.5752, -13.4159, NA,
		"CU524", "Cusco", "Paucartambo", "Paucartambo", "Sunchubamba", -71.6195, -13.2647, NA,
		"CU612", "Cusco", "Quispicanchi", "Ccatca", "Pampacamara", -71.5186, -13.6403, NA,
		"CU621", "Cusco", "Quispicanchi", "Marcapata", "Ccollana", -70.9845, -13.6043, NA,
		"CU711", "Cusco", "Urubamba", "Chinchero", "Huatata", -72.0876, -13.3764, NA,
		"AP112", "Apurímac", "Abancay", "Abancay", "Quisapata", -72.8708, -13.6797, NA,
		"AP121", "Apurímac", "Abancay", "Curahuasi", "Concacha", -72.7955, -13.5509, NA,
		"AP211", "Apurímac", "Andahuaylas", "Pacobamba", "Pumararcco", -73.1181, -13.6270, NA,
		"AP221", "Apurímac", "Andahuaylas", "Pacucha", "Santa Elena", -73.3260, -13.5978, NA,
		"AP231", "Apurímac", "Andahuaylas", "Talavera", "Pampamarca", -73.4614, -13.7056, NA,
		"AP241", "Apurímac", "Andahuaylas", "Turpo", "Paragua", -73.4871, -13.7703, NA,
		"LL111", "La Libertad", "Julcán", "Carabamba", "San Carlos", -78.5665, -8.1111, NA,
		"LL211", "La Libertad", "Otuzco", "Otuzco", "Allacday", -78.5259, -7.9339, NA,
		"LL411", "La Libertad", "Sánchez Carrión", "Huamachuco", "Urpay", -78.0724, -7.7994, NA,
		"LL421", "La Libertad", "Sánchez Carrión", "Marcabal", "Tayanga", -77.9874, -7.7128, NA,
		"LL433", "La Libertad", "Sánchez Carrión", "Sarin", "Atumpampa", -77.8748, -7.8944, NA,
		"LL434", "La Libertad", "Sánchez Carrión", "Sarin", "Cebada Pampa", -77.9096, -7.8887, NA,
		"LL511", "La Libertad", "Santiago de Chuco", "Sitabamba", "Chagapampa", -77.7943, -8.0220, NA,
		"LL523", "La Libertad", "Santiago de Chuco", "Cachicadan", "Algallama", -78.1178, -8.1207, NA,
		"CA111", "Cajamarca", "Cajamarca", "Asunción", "Pachani", -78.3611, -7.3712, NA,
		"CA121", "Cajamarca", "Cajamarca", "Encañada", "Huaytorco", -78.3525, -7.0849, NA,
		"CA131", "Cajamarca", "Cajamarca", "Namora", "Sulluscocha", -78.3662, -7.1938, NA,
		"CA211", "Cajamarca", "Celendín", "Sucre", "La Laguna", -78.1569, -6.9575, NA,
		"CA311", "Cajamarca", "Chota", "Chiguirip", "Chiguirip", -78.7210, -6.4282, NA,
		"CA321", "Cajamarca", "Chota", "Llama", "Callampampa", -79.0927, -6.5314, NA,
		"CA322", "Cajamarca", "Chota", "Llama", "La Colmena", -79.0651, -6.5148, NA,
		"CA331", "Cajamarca", "Chota", "Tacabamba", "Chucmar", -78.5592, -6.4083, NA,
		"CA411", "Cajamarca", "San Marcos", "José Manuel Quiroz", "Quinuamayo", -78.0399, -7.3141, NA,
		"CA421", "Cajamarca", "San Marcos", "José Sabogal", "Agua Blanca", -78.0565, -7.2414, NA,
		"HC111", "Huánuco", "Ambo", "Conchamarca", "Yaurin", -76.1622, -10.0225, NA,
		"HC112", "Huánuco", "Ambo", "Conchamarca", "La Libertad", -76.2205, -10.0482, 5600,
		"HC211", "Huánuco", "Dos de Mayo", "Marías", "Guenayhuilca", -76.6814, -9.6070, NA,
		"HC212", "Huánuco", "Dos de Mayo", "Marías", "Marías", -76.7066, -9.6070, NA,
		"HC311", "Huánuco", "Huamalíes", "Jacas Grande", "Pamparruay", -76.7113, -9.5401, NA,
		"HC312", "Huánuco", "Huamalíes", "Jacas Grande", "Jacas Grande", -76.7347, -9.5375, NA,
		"HC321", "Huánuco", "Huamalíes", "Punchao", "Punchao", -76.8204, -9.4624, NA,
		"HC331", "Huánuco", "Huamalíes", "Puños", "Puños", -76.8839, -9.5005, NA,
		"HC341", "Huánuco", "Huamalíes", "Tantamayo", "Tantamayo", -76.7189, -9.3892, NA,
		"HC342", "Huánuco", "Huamalíes", "Tantamayo", "San Pedro de Pariarca", -76.7199, -9.3925, NA,
		"HC411", "Huánuco", "Huánuco", "Quisqui", "San Pablo de Mitotambo", -76.4270, -9.8879, NA,
		"HC412", "Huánuco", "Huánuco", "Quisqui", "Punchao Chico", -76.4113, -9.8997, NA,
		"HC421", "Huánuco", "Huánuco", "Yacus", "Yacus", -76.5055, -9.9862, NA,
		"HC422", "Huánuco", "Huánuco", "Yacus", "Huanchán", -76.5812, -9.8850, NA,
		"HC511", "Huánuco", "Pachitea", "Panao", "Panao", -75.9578, -9.8922, NA,
		"HC512", "Huánuco", "Pachitea", "Panao", "Huaman", -75.8968, -10.1481, 22700,
		"HC521", "Huánuco", "Pachitea", "Chaglla", "Chaglla", -75.9030, -9.8449, NA,
		"HC611", "Huánuco", "Yarowilca", "Choras", "Choras", -76.5747, -9.9147, 4800,
		"HC612", "Huánuco", "Yarowilca", "Choras", "San José de Tashga", -76.5747, -9.9147, 4800,
		"JU111", "Junín", "Concepción", "Cochas", NA, -75.1463, -11.6087, 5100,
		"JU112", "Junín", "Concepción", "Cochas", NA, -75.1463, -11.6087, 5100,
		"JU121", "Junín", "Concepción", "Heroínas Toledo", "La Libertad", -75.3030, -11.8417, NA,
		"JU131", "Junín", "Concepción", "Comas", "Layannio", -75.0820, -11.7179, NA,
		"JU132", "Junín", "Concepción", "Comas", "Pomamanta", -75.1020, -11.6654, NA,
		"JU211", "Junín", "Huancayo", "San Agustín", "Bellavista", -75.2172, -11.9761, NA,
		"JU212", "Junín", "Huancayo", "San Agustín", "Vista Alegre", -75.2172, -11.9761, NA,
		"JU311", "Junín", "Jauja", "Tunan Marca", "Tunan Marca", -75.5683, -11.7272, NA,
		"JU312", "Junín", "Jauja", "Tunan Marca", "Quishuarcancha", -75.6478, -11.6792, NA,
		"JU411", "Junín", "Tarma", "Huasahuasi", "Caritá", -75.6859, -11.2488, NA,
		"JU412", "Junín", "Tarma", "Huasahuasi", "San Juan de la Libertad", -75.6483, -11.2611, NA,
		"AN111", "Áncash", "Huari", "Huacachi", "Huacachi", -76.9356, -9.3164, NA,
		"AN121", "Áncash", "Huari", "San Marcos", "San Marcos", -77.1575, -9.5250, NA,
		"AN211", "Áncash", "Santa", "Macate", "Macate", -78.0603, -8.7603, NA,
		"AN311", "Áncash", "Sihuas", "San Juan", "San Juan de Chullin", -77.5808, -8.6461, NA,
		"LI111", "Lima", "Barranca", "Barranca", "Vinto Bajo", -77.7571, -10.7539, NA,
		"LI211", "Lima", "Huaral", "Aucallama", "Ex Fundo Miraflores", -77.1775, -11.5633, NA,
		"LI221", "Lima", "Huaral", "Huaral", "Huaral", -77.2042, -11.4908, NA,
		"PU111", "Puno", "Azángaro", "Azángaro", NA, -70.1832, -14.9966, NA,
		"PU121", "Puno", "Azángaro", "Caminaca", NA, -70.0585, -15.3213, NA,
		"PU131", "Puno", "Azángaro", "San Antón", "Recreo", -70.3427, -14.5988, NA,
		"PU141", "Puno", "Azángaro", "Santiago de Pupuja", NA, -70.1810, -15.0561, NA,
		"PU151", "Puno", "Azángaro", "Samán", "Jasana Grande", -70.0229, -15.3285, NA,
		"PU211", "Puno", "Carabaya", "Ayapata", NA, -70.3278, -13.7991, NA,
		"PU221", "Puno", "Carabaya", "Corani", "Isivilla", -70.5430, -13.9167, NA,
		"PU311", "Puno", "Huancané", "Pusi", "Llactamoqo", -70.0002, -15.4198, NA,
		"PU411", "Puno", "Puno", "Amantani", NA, -69.7201, -15.6576, NA,
		"PU421", "Puno", "Puno", "Atuncolla", "Qochella", -70.1634, -15.6544, NA,
		"PU422", "Puno", "Puno", "Atuncolla", "San José Principio", -70.1634, -15.6544, NA,
		"PU431", "Puno", "Puno", "Capachica", "Yancaco Grande", -69.8403, -15.5917, NA,
		"PU511", "Puno", "San Román", "Caracoto", "Paucara de Vizcachani", -70.1213, -15.5970, NA,
		"PU521", "Puno", "San Román", "Juliaca", "Niño San Salvador", -70.1857, -15.3360, NA,
		"PU522", "Puno", "San Román", "Juliaca", "Niño San Salvador", -70.1857, -15.3360, NA,
		"PU611", "Puno", "Sandia", "Limbani", NA, -69.6910, -14.1475, NA,
		"PU621", "Puno", "Sandia", "Patambuco", NA, -69.6893, -14.3848, NA,
		"PU631", "Puno", "Sandia", "Phara", NA, -69.6546, -14.1627, NA,
		"PU711", "Puno", "Yunguyo", "Cuturapi", NA, -69.1958, -16.2712, NA,
		"AY111", "Ayacucho", "Huamanga", "Tambillo", NA, -74.1368, -13.2009, 7400,
		"AY121", "Ayacucho", "Huamanga", "Vinchos", NA, -74.4520, -13.3086, 17400,
		"AY131", "Ayacucho", "Huamanga", "Acocro", NA, -74.0161, -13.3015, 11200,
		"AY132", "Ayacucho", "Huamanga", "Acocro", NA, -74.0161, -13.3015, 11200,
		"AY133", "Ayacucho", "Huamanga", "Acocro", NA, -74.0161, -13.3015, 11200,
		"AY211", "Ayacucho", "Huanta", "Ayahuanco", "Ayahuanco", -74.3571, -12.4063, 18800,
		"HV111", "Huancavelica", "Acobamba", "Rosario", NA, -74.6000, -12.7423, 5600,
		"HV211", "Huancavelica", "Angaraes", "Anchonga", NA, -74.7073, -12.8856, 4600,
		"HV311", "Huancavelica", "Tayacaja", "Ahuaycha", NA, -74.9059, -12.4560, 5300,
		"HV321", "Huancavelica", "Tayacaja", "Colcabamba", "Tocas", -74.6879, -12.3773, 13700,
		"HV331", "Huancavelica", "Tayacaja", "Surcubamba", "Unión Milagro", -74.6545, -12.1546, 9300,
		"HV341", "Huancavelica", "Tayacaja", "Tintay Puncu", "Puerto San Antonio", -74.4857, -12.2034, 11900
	), ncol=8, byrow=TRUE)
	geo <- data.frame(
		community = geo[,1],
		adm1 = geo[,2],
		adm2 = geo[,3],
		adm3 = geo[,4],
		location = geo[,5],
		longitude = as.numeric(geo[,6]),
		latitude = as.numeric(geo[,7]),
		geo_uncertainty = as.numeric(geo[,8])
	)
	geo$geo_from_source <- is.na(geo$geo_uncertainty)
	geo$geo_source <- ifelse(geo$geo_from_source, NA, "https://github.com/juaneladio/peru-geojson")
	d1 <- merge(d1, geo, by="community", all.x=TRUE)
	# the elevation is wrong if the coordinates are
	d1$elevation[which(!d1$geo_from_source)] <- NA

	d2 <- data.frame(
		hhid = r2$hhid,
		person = as.integer(r2$P1CodPers),
		head = r2$P1RelaJefeHogar %in% "1",
		age = as.numeric(r2$P1EdadAo),
		sex = c("male", "female")[as.integer(r2$P1Sexo)],
		education = c("0"="none", "1"="primary", "2"="secondary", "3"="tertiary", "4"="university")[as.character(r2$P1EduCod)]
	)
	d2size <- aggregate(list(hh_size=d2$person), d2["hhid"], length)
	d2 <- d2[d2$head, ]
	d2$age[which(d2$age > 110)] <- NA
	# for 20 households with two heads, the first person
	d2 <- d2[order(d2$hhid, d2$person), ]
	d2 <- d2[!duplicated(d2$hhid), c("hhid", "age", "sex", "education")]
	d1 <- merge(d1, d2size, by="hhid", all.x=TRUE)
	d1 <- merge(d1, d2, by="hhid", all.x=TRUE)

	d9 <- data.frame(hhid=r9$hhid, frost_damage=as.integer(r9$P4EHelada) == 1)
	d1 <- merge(d1, d9, by="hhid", all.x=TRUE)
	d12 <- data.frame(hhid=r12$hhid, extension_contact=as.integer(r12$P8AContacto) == 1)
	d1 <- merge(d1, d12, by="hhid", all.x=TRUE)
	d11 <- data.frame(hhid=r11$hhid, electricity=as.integer(r11$P6TieneElec) == 1)
	d1 <- merge(d1, d11, by="hhid", all.x=TRUE)

	## livestock
	animals <- c("cattle", "cattle", "cattle", "alpaca", "llama", "sheep", "pig", "guinea pig", "chicken", "donkey", "horse")
	long <- lapply(1:11, function(i) data.frame(
		hhid = r11$hhid,
		animal = animals[i],
		heads = as.numeric(r11[[paste0("P7BAniCriCant", i)]])
	))
	long <- do.call(rbind, long)
	long <- long[!is.na(long$heads), ]
	# cows, bulls and calves
	long <- aggregate(heads ~ hhid + animal, long, sum)

	## parcels
	d3 <- data.frame(
		hhid = r3$hhid,
		parcel = as.integer(r3$P3ANroParcela),
		# the size in m2 of the local unit is in the data. Single precision numbers
		field_size = signif(as.numeric(r3$P3ACantidad) * as.numeric(r3$P3AMedida) / 10000, 6),
		land_tenure = c("1"="owned (registered)", "2"="owned (with title)", "3"="owned (without title)", "4"="rented",
			"5"="rented out", "6"="communal (sharecropping)", "7"="communal (collective)")[as.character(r3$P3ATenencia)],
		# minutes
		field_distance = as.numeric(r3$P3ADistancia)
	)
	d3$field_distance[which(d3$field_distance == 99)] <- NA

	## potato varieties
	d5 <- data.frame(
		hhid = r5$hhid,
		parcel = as.integer(r5$P4AParcela),
		crop = "potato",
		variety = r5$P4AVariedadNomb,
		seed = as.numeric(r5$P4ASemCant) * as.numeric(r5$P4ASemMed),
		harvest = as.numeric(r5$P4ACosCant) * as.numeric(r5$P4ACosMed),
		crop_amount_sold = as.numeric(r5$P4ADesVenta),
		seed_source = r5$P4AFuenSem
	)
	# without a parcel: potato that was bought for food
	d5 <- d5[!is.na(d5$parcel), ]
	# see the harvest table
	i <- which(d5$hhid == "0345" & d5$parcel == 1 & d5$variety == "YUNGAY")
	d5$parcel[i] <- ifelse(d5$harvest[i] == 9300, 2L, 3L)
	# varieties that are listed twice for a parcel, without data
	i <- is.na(d5$seed) & is.na(d5$harvest)
	d5 <- d5[order(i), ]
	i <- is.na(d5$seed) & is.na(d5$harvest)
	d5 <- d5[!(i & duplicated(d5[, c("hhid", "parcel", "variety")])), ]

	spelling <- data.frame(
		variety = c("COMPIS", "CUMPIS", "QOMPIS", "CICO", "TOMASA", "RUQUI", "RUKI PAPA", "RUCKI", "RUCKY", "OTRAS"),
		name = c("CCOMPIS", "CCOMPIS", "CCOMPIS", "CICA", "TOMASA CONDEMAYTA", "RUKI", "RUKI", "RUKI", "RUKI", NA)
	)
	i <- match(d5$variety, spelling$variety)
	d5$variety <- ifelse(is.na(i), d5$variety, spelling$name[i])

	d5$seed_source <- c("1"="own", "2"="local market", "3"="commercial supplier", "4"="seed grower group", "5"="friends, neighbors or family",
		"6"="government", "7"="NGO", "8"="CIP", "PROPIA"="own", "MERCADO"="market", "MCDO MAYOR HUANCAYO"="market", "MERCADO HUANUCO"="market",
		"MERCADO JULIACA"="market", "MERCADO CUSCO"="market", "MERCADO HUANTA"="market", "MERCADO JAUJA"="market", "MERCADO-CHICLAYO"="market",
		"REGALO"="gift", "INTERCAMBIO"="exchange", "1,2"="own;local market", "1,5"="own;friends, neighbors or family")[d5$seed_source]

	## all crops
	d4 <- data.frame(
		hhid = r4$hhid,
		parcel = as.integer(r4$P3BParcela),
		name = r4$P3BCultivos,
		unit = r4$P3BCoseUnidad,
		harvest = as.numeric(r4$P3BCoseCant) * as.numeric(r4$P3BCoseMedida),
		month = r4$P3BCoseMes,
		percentage_sold = as.numeric(r4$P3BPorcentaje)
	)
	# minimum and maximum (kg/ha) are the limits of a possible yield
	crops <- matrix(c(
		"PAPA", "potato", "tubers", 500, 80000,
		"MAIZ", "maize", "grain", 100, 12000,
		"MAIZ BLANCO", "maize", "grain", 100, 12000,
		"CHOCLO", "sweet corn", "cob", 500, 30000,
		"CEBADA", "barley", "grain", 100, 8000,
		"AVENA", "oats", "grain", 100, 8000,
		"TRIGO", "wheat", "grain", 100, 8000,
		"QUINUA", "quinoa", "seed", 50, 6000,
		"KIWICHA", "amaranth", "seed", 50, 6000,
		"CAÑIHUA", "canihua", "seed", 50, 4000,
		"KAÑIHUA", "canihua", "seed", 50, 4000,
		"HABAS", "faba bean", "seed", 100, 10000,
		"HABA", "faba bean", "seed", 100, 10000,
		"ARVEJA", "pea", "seed", 100, 10000,
		"FRIJOL", "common bean", "seed", 100, 6000,
		"POROTO", "common bean", "seed", 100, 6000,
		"VAINITA", "green bean", "pod", 100, 20000,
		"TARWI", "tarwi", "seed", 50, 5000,
		"CHOCHO", "tarwi", "seed", 50, 5000,
		"LENTEJA", "lentil", "seed", 50, 5000,
		"MANI", "groundnut", "seed", 100, 6000,
		"LINAZA", "linseed", "seed", 50, 4000,
		"LINO", "linseed", "seed", 50, 4000,
		"OCA", "oca", "tubers", 500, 40000,
		"OLLUCO", "ulluco", "tubers", 500, 40000,
		"MASHUA", "mashua", "tubers", 500, 50000,
		"ISAÑO", "mashua", "tubers", 500, 50000,
		"RACACHA", "arracacha", "roots", 500, 40000,
		"CAMOTE", "sweetpotato", "roots", 500, 60000,
		"AJO", "garlic", "bulbs", 500, 25000,
		"CEBOLLA", "onion", "bulbs", 500, 80000,
		"CULANDRO", "cilantro", "leaves", 500, 40000,
		"COLIFLOR", "cauliflower", "flowers", 500, 60000,
		"TOMATE", "tomato", "fruit", 500, 90000,
		"PEPINILLO", "cucumber", "fruit", 500, 90000,
		"ZAPALLO", "winter squash", "fruit", 500, 60000,
		"CALABAZA", "pumpkin", "fruit", 500, 60000,
		"FRESAS", "strawberry", "fruit", 500, 60000,
		"NARANJA", "orange", "fruit", 500, 60000,
		"CAFÉ", "coffee", "seed", 50, 5000,
		"ALGODÓN", "cotton", "bolls", 100, 8000,
		"ALFALFA FORRAJE", "lucerne", "aboveground biomass", NA, NA,
		"PASTOS", "pasture", "aboveground biomass", NA, NA
	), ncol=5, byrow=TRUE)
	crops <- data.frame(name=crops[,1], crop=crops[,2], yield_part=crops[,3], minimum=as.numeric(crops[,4]), maximum=as.numeric(crops[,5]))
	limits <- unique(crops[, -1])

	# records without a crop, with trees, or with a name that was not identified are removed
	d4 <- merge(d4, crops[, c("name", "crop")], by="name")
	# loads, bales and trucks of oats are forage
	d4$harvest[which(d4$crop == "oats" & !(d4$unit %in% c("KG", "SACO", "ARROBA", "QUINTAL")))] <- NA

	months <- c("ENERO", "FEBRERO", "MARZO", "ABRIL", "MAYO", "JUNIO", "JULIO", "AGOSTO", "SETIEMBRE", "OCTUBRE")
	i <- match(d4$month, months)
	# "campaña grande 2011-2012"
	d4$harvest_date <- ifelse(is.na(i), NA, sprintf("2012-%02d", i))

	d4$field_id <- paste(d4$hhid, d4$parcel, sep="-")
	ncrops <- tapply(d4$crop, d4$field_id, function(i) length(unique(i)))
	d4other <- d4[d4$crop != "potato", c("hhid", "parcel", "crop", "harvest", "percentage_sold", "harvest_date")]

	# potato: total harvest of the parcel, and month if there is only one
	i <- d4$crop == "potato"
	d4pot <- aggregate(list(total=d4$harvest[i]), d4[i, c("hhid", "parcel")], sum)
	d4mon <- aggregate(list(harvest_date=d4$harvest_date[i]), d4[i, c("hhid", "parcel")], function(i) ifelse(length(unique(i)) == 1, i[1], NA))
	d4sold <- aggregate(list(sold=d4$percentage_sold[i]), d4[i, c("hhid", "parcel")], function(i) ifelse(length(i) == 1, i[1], NA))
	d4pot <- merge(d4pot, d4mon, by=c("hhid", "parcel"))
	d4pot <- merge(d4pot, d4sold, by=c("hhid", "parcel"))
	d4pot$crop <- "potato"
	# also keep the parcels that are not in the table with varieties
	d5 <- merge(d5, d4pot, by=c("hhid", "parcel", "crop"), all=TRUE)
	d5$field_id <- paste(d5$hhid, d5$parcel, sep="-")
	d5$nvar <- ave(rep(1, nrow(d5)), d5$field_id, FUN=sum)
	i <- d5$nvar == 1 & is.na(d5$harvest)
	d5$harvest[i] <- d5$total[i]
	# the total of the variety table, unless a variety has no harvest
	sumvar <- ave(d5$harvest, d5$field_id, FUN=sum)
	d5$total <- ifelse(is.na(sumvar), d5$total, sumvar)
	sumseed <- ave(d5$seed, d5$field_id, FUN=sum)
	d5$variety_seed_fraction <- d5$seed / sumseed
	d5$percentage_sold <- 100 * d5$crop_amount_sold / d5$harvest
	d5$percentage_sold[which(d5$percentage_sold > 100)] <- NA
	i <- d5$nvar == 1 & is.na(d5$percentage_sold)
	d5$percentage_sold[i] <- d5$sold[i]
	d5$sumseed <- sumseed
	d5$sold <- NULL

	d <- carobiner::bindr(d5, d4other)
	d$field_id <- paste(d$hhid, d$parcel, sep="-")
	d <- merge(d, limits, by="crop", all.x=TRUE)
	d <- merge(d, d3, by=c("hhid", "parcel"), all.x=TRUE)
	d$n <- as.vector(ncrops[d$field_id])
	d$n[is.na(d$n)] <- 1

	d$nvar[is.na(d$nvar)] <- 1
	# rows for the same crop and parcel
	i <- d$crop != "potato"
	d$nvar[i] <- ave(rep(1, sum(i)), d$field_id[i], d$crop[i], FUN=sum)

	# other crops on the same parcel
	total <- ifelse(d$crop == "potato", d$total, NA)
	single <- d$n == 1
	d$yield <- ifelse(single & d$nvar == 1, d$harvest / d$field_size, NA)
	d$field_yield <- ifelse(single, total / d$field_size, NA)
	d$seed_rate <- ifelse(single & d$nvar == 1, d$seed / d$field_size, NA)

	# the area is wrong if the yield or seed rate of potato is impossible.
	# With less than 100 kg/ha of seed, only a part of the parcel was planted
	rate <- ifelse(single, d$sumseed / d$field_size, NA)
	wrong <- which(d$field_yield > 80000 | rate > 10000 | rate < 100 | d$field_size < 0.01)
	wrong <- d$field_id %in% d$field_id[wrong]
	d$wrong <- wrong
	d$yield[which(wrong | d$yield < d$minimum | d$yield > d$maximum)] <- NA
	d$field_yield[which(wrong | d$field_yield < 500)] <- NA
	d$seed_rate[wrong] <- NA

	## market price of potato
	d10 <- data.frame(
		hhid = r10$hhid,
		variety = r10$P5Variedad,
		amount = as.numeric(r10$P5CantVend),
		# all prices are per kg
		price = as.numeric(r10$P5PrecioSoles)
	)
	d10 <- d10[!is.na(d10$variety) & !is.na(d10$price) & !is.na(d10$amount) & d10$amount > 0, ]
	i <- match(d10$variety, spelling$variety)
	d10$variety <- ifelse(is.na(i), d10$variety, spelling$name[i])
	d10$value <- d10$amount * d10$price
	d10 <- aggregate(cbind(value, amount) ~ hhid + variety, d10, sum)
	d10 <- data.frame(hhid=d10$hhid, variety=d10$variety, crop_price=round(d10$value / d10$amount, 3), currency="PEN")
	d <- merge(d, d10, by=c("hhid", "variety"), all.x=TRUE)

	types <- data.frame(
		variety = c("CANCHAN", "AMARILIS", "UNICA", "ANDINA", "CHASKA", "PERRICHOLI", "SERRANITA", "YUNGAY", "CICA", "CAPIRO", "MARIVA",
			"PERUANITA", "HUAYRO", "CCOMPIS", "YANA IMILLA", "LOMO", "AMARILLA", "HUEVO DE INDIO"),
		variety_type = c(rep("improved", 11), rep("landrace", 7))
	)
	d <- merge(d, types, by="variety", all.x=TRUE)
	d$variety <- carobiner::fix_name(tolower(d$variety), "title")

	## inputs, on the largest potato parcel
	d6 <- data.frame(
		hhid = r6$hhid,
		parcel = as.integer(r6$P4CParcela),
		fertilizer_used = as.integer(r6$P4CFertQuim) == 1,
		irrigation = r6$P4CSisRiego,
		previous = r6$P4CCultivo,
		tractor_amount = as.numeric(r6$P4CTraCant),
		tractor_cost = as.numeric(r6$P4CTraCost),
		oxen_amount = as.numeric(r6$P4CYunCant),
		oxen_cost = as.numeric(r6$P4CYunCost),
		traction = as.integer(r6$P4CTracYun)
	)
	d6 <- d6[!is.na(d6$parcel), ]

	irrigation <- data.frame(
		irrigation = c("0", "00", "SECANO", "Secano", "1", "11", "01", "ASPERSION", "ASPERCION", "ASPERSOR", "ASPESOR", "1-ASPERSION", "ASPERSION-PUQUIO", "1-CAMELLONES", "INUNDACION"),
		irrigated = c(rep(FALSE, 4), rep(TRUE, 11)),
		irrigation_method = c(rep("none", 4), rep("surface", 3), rep("sprinkler", 4), "surface;sprinkler", "sprinkler", "furrow", "flood")
	)
	d6 <- merge(d6, irrigation, by="irrigation", all.x=TRUE)

	previous <- data.frame(
		previous = c("PAPA", "DESCANSO", "MAIZ", "CEBADA", "HABA", "TRIGO", "AVENA", "QUINUA", "ARVEJA", "ALVERJA", "PASTO", "PASTO NATURAL", "PASTOS",
			"OCA", "OLLUCO", "CICA", "CANCHAN", "CAÑIHUA", "CHOCHO", "TARWI", "CHACHO", "DESACANSO", "DESCANSANDO", "CAMPO LIMPIO", "DECANSO", "DESACNSO", "DESCANSADA", "DESCANZO",
			"AMARILIS", "HUAYRO", "UNICA", "PERUANITA", "AMARILLA", "PAPA NATIVA", "CHASKA", "CHASKA-YUNGAY", "CANCHAN-CICA", "CONDEMAYTA", "ALFALFA", "CHOCLO", "REY GRASS", "Avena", "AVENA FORRAJERA", "CEBADA FORRAJE", "CAMOTE",
			"PAPA-MAIZ", "PAPA-AVENA", "OCA-HABA", "QUINUA,CEBADA", "CEBADA-QUINUA", "CEBADA Y QUINUA", "AVENA-CEBADA", "AVENA,CEBADA", "CEBADA-AVENA", "CEBADA-HABAS", "CEBADA Y HABA", "AVENA-QUINUA", "AVENA-KAÑIHUA", "CENTENO", "CENTENO-TRIGO", "COL"),
		previous_crop = c("potato", "none", "maize", "barley", "faba bean", "wheat", "oats", "quinoa", "pea", "pea", rep("pasture", 3),
			"oca", "ulluco", "potato", "potato", "canihua", rep("tarwi", 3), rep("none", 7),
			rep("potato", 10), "lucerne", "sweet corn", "rye grass", "oats", "oats", "barley", "sweetpotato",
			"potato;maize", "potato;oats", "oca;faba bean", rep("quinoa;barley", 3), rep("oats;barley", 3), rep("barley;faba bean", 2), "oats;quinoa", "oats;canihua", "rye", "rye;wheat", "cabbage")
	)
	d6 <- merge(d6, previous, by="previous", all.x=TRUE)

	d6$land_prep_traction <- ifelse(!is.na(d6$tractor_amount) & d6$tractor_amount > 0,
		ifelse(!is.na(d6$oxen_amount) & d6$oxen_amount > 0, "tractor;animal", "tractor"),
		ifelse(!is.na(d6$oxen_amount) & d6$oxen_amount > 0, "animal", ifelse(d6$traction == 0, "manual", NA)))
	# 0: own tractor or oxen; 99: not known
	tcost <- ifelse(is.na(d6$tractor_amount), 0, ifelse(d6$tractor_cost %in% c(0, 99, NA), NA, d6$tractor_amount * d6$tractor_cost))
	ocost <- ifelse(is.na(d6$oxen_amount), 0, ifelse(d6$oxen_cost %in% c(0, 99, NA), NA, d6$oxen_amount * d6$oxen_cost))
	d6$land_prep_cost <- ifelse(grepl("tractor|animal", d6$land_prep_traction), tcost + ocost, NA)

	# fertilizer products. N, P and K in %, NA if not known
	fert <- matrix(c(
		"UREA", "urea", 46, 0, 0,
		"5", "urea", 46, 0, 0,
		"URCA", "urea", 46, 0, 0,
		"6", "phosphate", NA, NA, 0,
		"FOSFATO", "phosphate", NA, NA, 0,
		"DIAMONICO", "DAP", 18, 20.1, 0,
		"DIAMONICA", "DAP", 18, 20.1, 0,
		"DIAMONIACO", "DAP", 18, 20.1, 0,
		"DIAMONIO", "DAP", 18, 20.1, 0,
		"18-46", "DAP", 18, 20.1, 0,
		"18-45", "DAP", 18, 20.1, 0,
		"1846", "DAP", 18, 20.1, 0,
		"SUPERFOSFATO 1846", "DAP", 18, 20.1, 0,
		"7", "KCl", 0, 0, 49.8,
		"CLORURO", "KCl", 0, 0, 49.8,
		"POTASIO", "potash", NA, 0, NA,
		"SULFATO POTASIO", "SOP", 0, 0, 41.5,
		"SULFATO -POTASIO", "SOP", 0, 0, 41.5,
		"SULFATO DE POTASIO", "SOP", 0, 0, 41.5,
		"SULFATO DE AMONIO", "DAS", 21, 0, 0,
		"SULFATO", "sulphate", NA, 0, NA,
		"NITRATO", "nitrate", NA, 0, NA,
		"NITARTO", "nitrate", NA, 0, NA,
		"NITRATO DE AMONIO", "AN", 34, 0, 0,
		"20-20-20", "NPK", 20, 8.73, 16.6,
		"MIXTO 20-20-20", "NPK", 20, 8.73, 16.6,
		"18-18-18", "NPK", 18, 7.86, 14.94,
		"20-20", "NPK", NA, NA, NA,
		"2020", "NPK", NA, NA, NA,
		"20X20", "NPK", NA, NA, NA,
		"20 20", "NPK", NA, NA, NA,
		"NPK", "NPK", NA, NA, NA,
		"MIXTO", "NPK", NA, NA, NA,
		"8", "micronutrients", 0, 0, 0,
		"MICRONUTRIENTE", "micronutrients", 0, 0, 0,
		"FOLIAR", "foliar", 0, 0, 0,
		"8-FOLLAJE", "foliar", 0, 0, 0,
		"8(FOLLAJE)", "foliar", 0, 0, 0,
		"8 FOLLAJE", "foliar", 0, 0, 0,
		"FOLLAJE", "foliar", 0, 0, 0,
		"ABONO FOLIAR-2020", "foliar", 0, 0, 0,
		"BAYOFOLAN", "foliar", 0, 0, 0,
		"9", "none", 0, 0, 0,
		"9-TRIGER", "none", 0, 0, 0,
		"ALDRIN", "none", 0, 0, 0
	), ncol=5, byrow=TRUE)
	fert <- data.frame(product=fert[,1], type=fert[,2], N=as.numeric(fert[,3]), P=as.numeric(fert[,4]), K=as.numeric(fert[,5]))
	d6fert <- lapply(paste0("0", 1:6), function(i) data.frame(
		hhid = r6$hhid,
		product = as.character(r6[[paste0("P4CFerProd", i)]]),
		amount = as.numeric(r6[[paste0("P4CFerCant", i)]]),
		unit = toupper(r6[[paste0("P4CFerUnid", i)]]),
		size = as.character(r6[[paste0("P4CFerUniV", i)]])
	))
	d6fert <- do.call(rbind, d6fert)
	d6fert <- d6fert[!is.na(d6fert$product) & !(d6fert$product %in% c("99", "9", "9-TRIGER", "ALDRIN")), ]
	d6fert <- merge(d6fert, fert, by="product", all.x=TRUE)
	# other names are brands
	d6fert$type[is.na(d6fert$type)] <- "unknown"
	# size: kg in a bag. 99 is not known
	d6fert$size <- as.numeric(ifelse(d6fert$size %in% c("50", "40", "25", "30", "46", "100"), d6fert$size, NA))
	d6fert$kg <- ifelse(d6fert$unit %in% c("KG", "KIG"), d6fert$amount,
		ifelse(d6fert$unit %in% "ARROBA", d6fert$amount * 11.5,
		ifelse(d6fert$unit %in% c("SACO", "SAC0", "BOLSA", "QUINTAL", "QUIUNTAL"), d6fert$amount * d6fert$size,
		# liquids are not included in the amount
		ifelse(d6fert$unit %in% c("LT", "ML", "BOTELLA", "CUCHARA"), 0, NA))))
	# an unknown amount of a product without N has no N
	d6fert$N <- ifelse(d6fert$N %in% 0, 0, d6fert$kg * d6fert$N / 100)
	d6fert$P <- ifelse(d6fert$P %in% 0, 0, d6fert$kg * d6fert$P / 100)
	d6fert$K <- ifelse(d6fert$K %in% 0, 0, d6fert$kg * d6fert$K / 100)
	d6type <- aggregate(list(fertilizer_type=d6fert$type), d6fert["hhid"], function(i) paste(sort(unique(i)), collapse=";"))
	d6sum <- aggregate(d6fert[, c("kg", "N", "P", "K")], d6fert["hhid"], sum)
	names(d6sum) <- c("hhid", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")
	d6 <- merge(d6, d6type, by="hhid", all.x=TRUE)
	d6 <- merge(d6, d6sum, by="hhid", all.x=TRUE)
	d6$fertilizer_used[!is.na(d6$fertilizer_type)] <- TRUE
	i <- which(!d6$fertilizer_used)
	d6$fertilizer_type[i] <- "none"
	d6[i, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0

	# manure
	d6om <- lapply(paste0("0", 1:4), function(i) data.frame(
		hhid = r6$hhid,
		name = r6[[paste0("P4CAboProd", i)]],
		amount = as.numeric(r6[[paste0("P4CAboCant", i)]]),
		unit = toupper(r6[[paste0("P4CAboUnid", i)]]),
		size = as.character(r6[[paste0("P4CAboUniV", i)]])
	))
	d6om <- do.call(rbind, d6om)
	d6om <- d6om[!is.na(d6om$name), ]
	d6om$type <- "farmyard manure"
	d6om$type[grepl("OVEJA|OVINO|CARNERO|BORREGO|OREJA", d6om$name)] <- "sheep manure"
	d6om$type[grepl("VACA|VACUN|GANADO$|^RES$|TORO|HUACHO RES|ESTABLO", d6om$name)] <- "cattle dung"
	d6om$type[grepl("GALLIN|POLLO|AVICOLA|GRANJA|GALLIMAZO", d6om$name)] <- "poultry manure"
	d6om$type[grepl("CUY", d6om$name)] <- "guinea pig manure"
	d6om$type[grepl("^BURROS?$", d6om$name)] <- "donkey manure"
	d6om$type[grepl("^ALPACA$", d6om$name)] <- "alpaca manure"
	d6om$type[grepl("CABALLO", d6om$name)] <- "horse manure"
	d6om$type[grepl("ISLA", d6om$name)] <- "guano"
	d6om$type[grepl("COMPOS|COMPUS", d6om$name)] <- "compost"
	d6om$type[grepl("LOMBRIS", d6om$name)] <- "vermicompost"
	d6om$type[grepl("CENIZA", d6om$name)] <- "wood ashes"
	d6om$type[grepl("PAPA SIERRA|BIOL|CASCARA|^CCOMPIS|CORPAC", d6om$name)] <- "unknown"
	# mixtures
	d6om$type[d6om$name %in% c("VACA-OVEJA", "GUANO DE OVEJA Y VACUNO")] <- "cattle dung;sheep manure"
	d6om$type[d6om$name == "GUANO DE CORRAL(OVEJA-CUYES)"] <- "guinea pig manure;sheep manure"
	d6om$type[d6om$name %in% c("BURRO-VACA", "OVEJA-LLAMA", "GALLINAZO ABONO DE CORRAL")] <- "farmyard manure"
	# size: kg in a bag. 99 is not known, and < 10 and > 100 are prices or errors
	d6om$size <- as.numeric(ifelse(grepl("^[1-9][0-9](\\.[0-9]+)?$|^100$", d6om$size) & d6om$size != "99", d6om$size, NA))
	d6om$kg <- ifelse(d6om$unit %in% "KG", d6om$amount,
		ifelse(d6om$unit %in% c("SACO", "SAACO", "SASCO", "COSTALES", "QUINTAL"), d6om$amount * d6om$size, NA))
	d6om <- merge(aggregate(list(OM_type=d6om$type), d6om["hhid"], function(i) paste(sort(unique(i)), collapse=";")),
		aggregate(list(OM_amount=d6om$kg), d6om["hhid"], sum), by="hhid")
	d6 <- merge(d6, d6om, by="hhid", all.x=TRUE)
	noOM <- r6$hhid[r6$P4CAboNing %in% c("1", "X")]
	d6$OM_used <- ifelse(!is.na(d6$OM_type), TRUE, ifelse(d6$hhid %in% noOM, FALSE, NA))
	i <- which(!d6$OM_used)
	d6$OM_type[i] <- "none"
	d6$OM_amount[i] <- 0

	# pesticides. The number of applications is text or a number
	d7 <- lapply(paste0("0", 1:5), function(i) data.frame(
		hhid = r7$hhid,
		type = toupper(r7[[paste0("P4CTipo", i)]]),
		product = as.character(r7[[paste0("P4CProd", i)]]),
		times = as.character(r7[[paste0("P4CVeces", i)]])
	))
	d7 <- do.call(rbind, d7)
	d7 <- d7[!is.na(d7$type) | !is.na(d7$product), ]
	d7$times <- as.integer(ifelse(d7$times %in% as.character(1:30), d7$times, NA))
	d7pest <- data.frame(hhid=r7$hhid, pesticide_used=as.integer(r7$P4CContQuim) == 1)
	d7pest$pesticide_used[d7pest$hhid %in% d7$hhid] <- TRUE
	notknown <- unique(d7$hhid[!(d7$type %in% c("I", "F", "H", "N"))])
	for (i in c("insecticide", "fungicide", "herbicide", "nematicide")) {
		x <- d7[d7$type %in% toupper(substr(i, 1, 1)), ]
		d7pest[[paste0(i, "_used")]] <- ifelse(d7pest$hhid %in% x$hhid, TRUE, ifelse(d7pest$hhid %in% notknown, NA, FALSE))
		# yes, but no product given
		d7pest[[paste0(i, "_used")]][!(d7pest$hhid %in% d7$hhid) & !(d7pest$pesticide_used %in% FALSE)] <- NA
		if (i %in% c("insecticide", "fungicide")) {
			x <- aggregate(times ~ hhid, x, max)
			names(x)[2] <- paste0(i, "_times")
			d7pest <- merge(d7pest, x, by="hhid", all.x=TRUE)
		}
	}
	d7pest$nematicide_used <- NULL
	d7pest$insecticide_times[which(!d7pest$insecticide_used)] <- 0L
	d7pest$fungicide_times[which(!d7pest$fungicide_used)] <- 0L
	d6 <- merge(d6, d7pest, by="hhid", all.x=TRUE)

	# person-days of family (A), communal (B) and hired (C) labour. 99 is not known
	tasks <- c("Prep", "Siem", "Apor", "MezIn", "MezFu", "Des", "Rie", "Cos")
	x <- sapply(r8[, paste0("P4DCant", rep(tasks, 3), rep(c("A", "B", "C"), each=8))], as.numeric)
	x[x == 99] <- NA
	d8 <- data.frame(
		hhid = r8$hhid,
		labour = rowSums(x),
		weeding_labour = rowSums(x[, c("P4DCantDesA", "P4DCantDesB", "P4DCantDesC")]),
		hired_labour = rowSums(x[, paste0("P4DCant", tasks, "C")]) > 0
	)
	# no labour at all is missing data
	d8$weeding_labour[which(d8$labour == 0)] <- NA
	d8$labour[which(d8$labour == 0)] <- NA
	d6 <- merge(d6, d8, by="hhid", all.x=TRUE)

	d6 <- d6[, c("hhid", "parcel", "previous_crop", "irrigated", "irrigation_method", "land_prep_traction", "land_prep_cost",
		"fertilizer_used", "fertilizer_type", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer",
		"OM_used", "OM_type", "OM_amount", "pesticide_used", "insecticide_used", "insecticide_times", "fungicide_used", "fungicide_times",
		"herbicide_used", "labour", "weeding_labour", "hired_labour")]
	d6$crop <- "potato"

	d <- merge(d, d6, by=c("hhid", "parcel", "crop"), all.x=TRUE)
	perha <- c("land_prep_cost", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "OM_amount", "labour", "weeding_labour")
	# not known for which part of the parcel the inputs were used if there are other crops
	i <- !is.na(d$field_size) & d$n == 1 & !d$wrong
	d[perha] <- lapply(d[perha], function(v) ifelse(v %in% 0, 0, ifelse(i, v / d$field_size, NA)))

	# impossible: the unit or the number of bags is wrong
	d[which(d$fertilizer_amount > 3500), c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	i <- which(d$labour > 2000)
	d$labour[i] <- NA
	d$weeding_labour[i] <- NA

	d <- merge(d, d1, by="hhid", all.x=TRUE)
	d$country <- "Peru"
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE
	d$planting_date <- ifelse(d$crop == "potato", "2011", NA)

	d <- d[, setdiff(names(d), c("parcel", "community", "harvest", "seed", "sumseed", "total", "nvar", "n", "minimum", "maximum", "wrong"))]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
