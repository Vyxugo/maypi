mp_words <- list(
  en = c(legend = "Legend", study = "Study site", location = "Geographical location", area = "Study area",
         elevation = "Elevation (m a.s.l.)", slope = "Slope (%)", landcover = "Land cover", boundaries = "Boundaries",
         rivers = "Rivers", roads = "Roads", N = "N", S = "S", E = "E", W = "W",
         project = "Project", institution = "Institution", author = "Prepared by", advisor = "Reviewed by",
         date = "Date", sheet = "Sheet", datum = "Datum: WGS 84", trial = "Trial layout", source = "Sources"),
  es = c(legend = "Leyenda", study = "Sitio de estudio", location = "Ubicaci\u00f3n geogr\u00e1fica", area = "\u00c1rea de estudio",
         elevation = "Altitud (m s.n.m.)", slope = "Pendiente (%)", landcover = "Cobertura", boundaries = "L\u00edmites",
         rivers = "R\u00edos", roads = "V\u00edas", N = "N", S = "S", E = "E", W = "O",
         project = "Proyecto", institution = "Instituci\u00f3n", author = "Elaborado por", advisor = "Revisado por",
         date = "Fecha", sheet = "L\u00e1mina", datum = "Datum: WGS 84", trial = "Croquis del ensayo", source = "Fuentes"),
  pt = c(legend = "Legenda", study = "Local do estudo", location = "Localiza\u00e7\u00e3o geogr\u00e1fica", area = "\u00c1rea de estudo",
         elevation = "Altitude (m)", slope = "Declividade (%)", landcover = "Cobertura", boundaries = "Limites",
         rivers = "Rios", roads = "Estradas", N = "N", S = "S", E = "L", W = "O",
         project = "Projeto", institution = "Institui\u00e7\u00e3o", author = "Elaborado por", advisor = "Revisado por",
         date = "Data", sheet = "Folha", datum = "Datum: WGS 84", trial = "Croqui do ensaio", source = "Fontes"))

mp_t <- function(key, lang = "en") unname(mp_words[[lang]][key])

mp_types <- list(
  es = c(Region = "Regi\u00f3n", Province = "Provincia", District = "Distrito", Department = "Departamento", State = "Estado",
         County = "Condado", Municipality = "Municipio", Commune = "Comuna", Canton = "Cant\u00f3n", Parish = "Parroquia",
         Division = "Divisi\u00f3n", Prefecture = "Prefectura", City = "Ciudad", Ward = "Barrio", Governorate = "Gobernaci\u00f3n",
         `Autonomous Community` = "Comunidad aut\u00f3noma", Comarca = "Comarca",
         `Autonomous Province` = "Provincia aut\u00f3noma", `Autonomous Region` = "Regi\u00f3n aut\u00f3noma", Republic = "Rep\u00fablica",
         Territory = "Territorio", `Union Territory` = "Territorio de la Uni\u00f3n", Constituency = "Circunscripci\u00f3n", Subdistrict = "Subdistrito",
         `Sub-district` = "Subdistrito", Town = "Localidad", Village = "Localidad", Emirate = "Emirato", `Federal District` = "Distrito federal", Corregimiento = "Corregimiento"),
  pt = c(Region = "Regi\u00e3o", Province = "Prov\u00edncia", District = "Distrito", Department = "Departamento", State = "Estado",
         County = "Condado", Municipality = "Munic\u00edpio", Commune = "Comuna", Canton = "Cant\u00e3o", Parish = "Par\u00f3quia",
         Division = "Divis\u00e3o", Prefecture = "Prefeitura", City = "Cidade", Ward = "Bairro",
         `Autonomous Community` = "Comunidade aut\u00f4noma", Comarca = "Comarca", `Autonomous Province` = "Prov\u00edncia aut\u00f4noma", `Autonomous Region` = "Regi\u00e3o aut\u00f4noma",
         Republic = "Rep\u00fablica", Territory = "Territ\u00f3rio", Constituency = "Circunscri\u00e7\u00e3o", Subdistrict = "Subdistrito", `Sub-district` = "Subdistrito",
         Town = "Localidade", Village = "Localidade", Emirate = "Emirado", `Federal District` = "Distrito federal"))

# "Luya Province" in English, "Provincia de Luya" in Spanish and Portuguese.
mp_unit_label <- function(name, type, lang = "en") {
  if (is.na(name) || !nzchar(name)) return("")
  if (is.na(type) || !nzchar(type) || type %in% c("Country", "Unknown", "NA")) return(name)
  if (grepl(type, name, fixed = TRUE)) return(name)
  if (lang == "en") return(paste(name, type))
  t <- unname(mp_types[[lang]][type])
  if (is.na(t)) name else paste(t, "de", name)
}

# The sources are written in the language of the map.
mp_credit <- function(x, lang = "en") {
  if (is.null(x) || lang == "en") return(x)
  k <- list(es = c("Land cover" = "Cobertura", "Base map" = "Mapa base", Boundaries = "L\u00edmites", Imagery = "Imagen", Relief = "Relieve", Rivers = "R\u00edos", Roads = "V\u00edas", Elevation = "Altitud"),
            pt = c("Land cover" = "Cobertura", "Base map" = "Mapa base", Boundaries = "Limites", Imagery = "Imagem", Relief = "Relevo", Rivers = "Rios", Roads = "Estradas", Elevation = "Altitude"))[[lang]]
  for (n in names(k)) x <- sub(paste0("^", n, ":"), paste0(k[[n]], ":"), x)
  sub("OpenStreetMap contributors", if (lang == "es") "colaboradores de OpenStreetMap" else "colaboradores do OpenStreetMap", sub("([0-9]) to ([0-9])", "\\1 a \\2", sub(" week ", " semana ", x)))
}

mp_classes <- data.frame(
  value = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 100),
  en = c("Trees", "Shrubland", "Grassland", "Crops", "Built area", "Bare ground", "Snow and ice", "Water", "Wetland", "Mangroves", "Moss and lichen"),
  es = c("\u00c1rboles", "Arbustos", "Pastizal", "Cultivos", "Zona urbana", "Suelo desnudo", "Nieve y hielo", "Agua", "Humedal", "Manglar", "Musgos y l\u00edquenes"),
  pt = c("\u00c1rvores", "Arbustos", "Pastagem", "Cultivos", "\u00c1rea urbana", "Solo exposto", "Neve e gelo", "\u00c1gua", "\u00c1rea \u00famida", "Mangue", "Musgos e l\u00edquens"),
  col = c("#12723F", "#C9A35B", "#E9E3BE", "#F29A2E", "#D7301F", "#B9B4AC", "#F7FBFF", "#4AA3DF", "#5BB8A6", "#1C9A77", "#D9D8A0"))
