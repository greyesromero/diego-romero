# =============================================================================
# Guatecompras Data Project (Contrataciones públicas de Guatemala)
#
# Runs in-browser via shinylive / WebAssembly. Two tabs:
#
#   TAB 1  Red compradores–contratistas: bipartite network of public BUYERS and
#          the CONTRACTORS that obtained awards.
#   TAB 2  Mapa municipal: municipalities coloured by the share of awarded
#          licitaciones + cotizaciones that had a SINGLE bidder; click a
#          municipality for a table of its procedures by modality and outcome.
#          A year-range slider (one year = both handles together) filters it.
#
# Bilingual UI (Español / English): only the chrome (title, description,
# labels) is translated — the graph rendering (nodes, edges, legend, tooltips)
# is unchanged between languages.
#
# NETWORK TAB
#   TIPO DE RED (global toggle): all contracts vs. only single-bidder ("no
#   competition") contracts.
#   Two views (buttons):
#     1. Compradores y Contratistas — whole network; a menu filters buyers by
#        TYPE or by SPECIFIC buyers; plus "both presidential periods" filter.
#     2. Contratistas — one or more specific contractors.
#   Both render statically (stabilize once, then freeze; still draggable).
#   A year-range slider and a "strongest links" slider apply in every view.
#
# Data (built by scripts/build_app_data.R, refreshed monthly):
#   data/network.rds     buyer -> contractor edges
#   data/map.rds         municipality x publication year x modality x outcome
#   data/municipios.rds  municipal boundaries (scripts/prep_map_geometry.R)
# =============================================================================

library(shiny)
library(bslib)
library(visNetwork)
library(leaflet)
library(data.table)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

NET <- readRDS("data/network.rds")
MAP <- readRDS("data/map.rds")
GEO <- as.data.table(readRDS("data/municipios.rds"))   # pcode, name, dept, geom
edges_all   <- as.data.table(NET$edges)
buyers      <- as.data.table(NET$buyers)
contractors <- as.data.table(NET$contractors)
YEARS  <- NET$years
YR_MIN <- min(YEARS); YR_MAX <- max(YEARS)
# Years before COMPLETE_FROM exist only as a few late-registered older tenders (see
# README), so the sliders open on COMPLETE_FROM and a warning shows if a selection
# reaches back before it.
COMPLETE_FROM  <- NET$complete_from %||% 2020L
YR_DEFAULT_MIN <- max(YR_MIN, COMPLETE_FROM)
BUYER_TYPES <- NET$buyer_types            # data values (Spanish)

buyer_choices      <- setNames(buyers$buyer_id, buyers$buyer_name)
contractor_choices <- setNames(contractors$contractor_id, contractors$contractor_name)

fmt_q <- function(x) paste0("Q", formatC(x, format = "f", digits = 0, big.mark = ","))

# A control label carrying a hover explanation (native browser tooltip on the
# title text). Renders with a dotted underline + help cursor via .tip-label.
tip <- function(text, msg) tags$span(text, title = msg, class = "tip-label")

DL_URL <- "https://ocds.guatecompras.gt/descarga-datos"

# "julio de 2026" / "July 2026"
fmt_my <- function(d, lang) {
  lt <- as.POSIXlt(d); m <- lt$mon + 1L; y <- lt$year + 1900L
  if (lang == "en") paste(month.name[m], y)
  else paste(c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto",
               "septiembre", "octubre", "noviembre", "diciembre")[m], "de", y)
}
# "10 de diciembre de 2026" / "December 10, 2026"
fmt_date <- function(d, lang) {
  lt <- as.POSIXlt(d); day <- lt$mday
  if (lang == "en") paste0(month.name[lt$mon + 1L], " ", day, ", ", lt$year + 1900L)
  else paste(day, "de", c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto",
                          "septiembre", "octubre", "noviembre", "diciembre")[lt$mon + 1L],
             "de", lt$year + 1900L)
}
N_MUNI <- uniqueN(MAP$stats$pcode)     # municipalities that appear in the map data
DATA_FROM  <- NET$date_range[1]; DATA_TO <- NET$date_range[2]
DATA_BUILT <- substr(NET$built_at, 1, 10)
DATA_COMPLETE <- as.Date(paste0(COMPLETE_FROM, "-01-01"))
# Mention the incomplete earlier years in the data description when there are any
.pre_to <- COMPLETE_FROM - 1L
pre_txt_es <- if (as.integer(format(DATA_FROM, "%Y")) < COMPLETE_FROM)
  paste0(" (más registros incompletos de ", format(DATA_FROM, "%Y"), " a ", .pre_to, ")") else ""
pre_txt_en <- if (as.integer(format(DATA_FROM, "%Y")) < COMPLETE_FROM)
  paste0(" (plus incomplete records from ", format(DATA_FROM, "%Y"), " to ", .pre_to, ")") else ""

# --- Map: colour scale for the share of single-bidder awards -----------------
# Fixed bins (same colours in every year selection, so years are comparable).
# Most municipalities are above 80%, so the bins are finer at the top.
MAP_BINS <- c(0, 0.5, 0.7, 0.8, 0.9, 0.95, 1.0001)
MAP_PAL  <- c("#ffffcc", "#ffeda0", "#fed976", "#fd8d3c", "#e31a1c", "#800026")
MAP_NA   <- "#d9d9d9"
MAP_BIN_LABELS <- c("0–50%", "50–70%", "70–80%", "80–90%", "90–95%", "95–100%")

# JSON string literal (quotes + escapes) for each element of x
jstr <- function(x) vapply(x, function(z) as.character(jsonlite::toJSON(z, auto_unbox = TRUE)),
                           "", USE.NAMES = FALSE)

# A GeoJSON FeatureCollection of the municipalities, one colour each. The geometry
# strings are prebuilt (data/municipios.rds); only the small properties change.
map_geojson <- function(sh, t) {
  m <- match(GEO$pcode, sh$pcode)
  share <- sh$share[m]; n <- sh$n_awarded[m]; ns <- sh$n_single[m]
  fill  <- ifelse(is.na(share), MAP_NA,
                  MAP_PAL[pmin(findInterval(share, MAP_BINS), length(MAP_PAL))])
  popup <- ifelse(is.na(share),
                  sprintf("<b>%s</b> (%s)<br>%s", GEO$name, GEO$dept, t$map_no_data),
                  sprintf("<b>%s</b> (%s)<br>%s: <b>%.1f%%</b> (%s / %s)", GEO$name, GEO$dept,
                          t$map_popup, 100 * share, formatC(ns, big.mark = ","),
                          formatC(n, big.mark = ",")))
  props <- sprintf('{"pcode":%s,"name":%s,"popup":%s,"style":{"fillColor":"%s","fillOpacity":0.85,"color":"#555555","weight":0.6,"opacity":1}}',
                   jstr(GEO$pcode), jstr(GEO$name), jstr(popup), fill)
  paste0('{"type":"FeatureCollection","features":[',
         paste0('{"type":"Feature","properties":', props, ',"geometry":', GEO$geom, "}",
                collapse = ","), "]}")
}
# Outline of the selected municipality (drawn on top, no fill)
map_outline <- function(pc) {
  g <- GEO[pcode == pc]
  paste0('{"type":"FeatureCollection","features":[{"type":"Feature","properties":{"pcode":',
         jstr(g$pcode), ',"style":{"fill":false,"color":"#111111","weight":3,"opacity":1}},"geometry":',
         g$geom, "}]}")
}

# --- Buyer type -> visNetwork group (color) --------------------------------
TYPE_GROUP <- c(Ministerios = "Ministerio", Municipalidades = "Municipalidad",
                `Otras entidades` = "Otra entidad")
COL <- list(Ministerio = "#1f6feb", Municipalidad = "#8250df",
            `Otra entidad` = "#cf222e", Contratista = "#8b949e")

MODES <- c("main", "contractors")

# ============================== I18N =======================================
I18N <- list(
  es = list(
    title = "Guatecompras Data Project",
    btn_main = "Compradores y Contratistas",
    btn_period = "Periodo presidencial",
    btn_contractors = "Contratistas",
    desc_main = paste("Compradores y Contratistas: explore toda la red. Use el",
      "menú para filtrar por tipo de comprador o elegir compradores",
      "específicos; las demás opciones controlan el tipo de red, los años y los",
      "contratistas activos en ambos periodos presidenciales. Al elegir",
      "compradores específicos, la red incluye también los otros compradores",
      "que comparten contratistas con su selección."),
    desc_period = paste("Periodo presidencial: muestra las adjudicaciones de una",
      "presidencia. Los años del deslizador se limitan al periodo elegido."),
    desc_contractors = paste("Contratistas: elija uno o varios contratistas para",
      "ver de qué compradores recibieron adjudicaciones."),
    net_type_label = "Tipo de red:",
    net_all = "Todos los contratos",
    net_single = "Solo contratos sin competencia (un oferente)",
    year_label = "Años:",
    topn_label = "Vínculos más fuertes a mostrar:",
    buyerfilter_label = "Filtrar compradores por:",
    bf_all = "Todos", bf_type = "Tipo de comprador", bf_specific = "Compradores específicos",
    type_label = "Tipo de comprador (uno):",
    type_names = c("Ministerios", "Municipalidades", "Otras entidades"),
    specific_label = "Compradores (uno o varios):",
    period_label = "Periodo presidencial (uno):",
    period_gia = "Presidencia de Giammattei", period_are = "Presidencia de Arevalo",
    contractors_label = "Contratistas (uno o varios):",
    both_periods = "Solo contratistas presentes en ambos periodos presidenciales",
    placeholder = "Escriba para buscar…",
    status_need = "Seleccione al menos una opción para mostrar la red.",
    status_show = "Mostrando %s de %s vínculos comprador→contratista (%s; los más fuertes).",
    net_lbl_all = "todos los contratos", net_lbl_single = "contratos sin competencia",
    no_data = "Sin datos para la selección actual.",
    tip_net_type = "Elija ver todas las adjudicaciones o solo las de contrataciones con un único oferente (contratos sin competencia).",
    tip_buyerfilter = "Limite la red a un tipo de comprador (Ministerios, Municipalidades u Otras) o a compradores específicos. Al elegir compradores específicos, se muestran también los otros compradores que comparten contratistas con su selección.",
    tip_type = "Muestra únicamente los compradores del tipo seleccionado.",
    tip_specific = "Escriba para buscar y seleccione uno o más compradores en los que enfocarse; quedarán al centro del grafo.",
    tip_both_periods = "Muestra solo los contratistas que recibieron adjudicaciones tanto durante la presidencia de Giammattei (2020–2024) como la de Arévalo (2024–2028).",
    tip_year = "Limite la red a las adjudicaciones cuyo año (según la fecha de la oferta ganadora) esté dentro del rango seleccionado.",
    tip_contractors = "Escriba para buscar y seleccione uno o más contratistas para ver de qué compradores recibieron adjudicaciones.",
    tip_topn = "Número máximo de vínculos a dibujar, ordenados de mayor a menor número de adjudicaciones. Súbalo para ver más relaciones (puede ser más lento).",
    # --- tabs and map -------------------------------------------------------
    tab_net = "Red compradores–contratistas", tab_map = "Contrataciones municipales",
    tab_defs = "Definiciones",
    map_desc = paste("Contrataciones municipales: cada municipio está coloreado según el porcentaje de",
      "licitaciones y cotizaciones adjudicadas por su municipalidad en las que participó un",
      "solo oferente. Haga clic en un municipio para ver cuántos procedimientos tuvo en cada",
      "modalidad y cuántos fracasaron."),
    map_year_label = "Años de publicación del concurso:",
    tip_map_year = "Elija un año (mueva los dos extremos al mismo año) o un rango de años. El año es el de publicación del concurso en GuateCompras.",
    map_note = "Solo se incluyen compras de municipalidades.",
    map_legend = "% de licitaciones y cotizaciones adjudicadas con un solo oferente",
    map_no_data = "Sin licitaciones ni cotizaciones adjudicadas en el periodo",
    map_popup = "Con un solo oferente",
    map_click = "Haga clic en un municipio del mapa para ver el detalle de sus procedimientos.",
    map_table_title = "%s (%s) — %s",
    map_all_years = "todos los años",
    col_method = "Modalidad", col_awarded = "Adjudicados", col_desierto = "Desiertos",
    col_noadj = "No adjudicados", col_prescind = "Prescindidos", col_susp = "Suspendidos",
    col_otros = "Otros", col_total = "Total", row_total = "Total",
    map_single_line = "Licitaciones y cotizaciones adjudicadas: %s; con un solo oferente: %s (%s).",
    map_table_note = paste("Adjudicados = concursos con contrato adjudicado. Desiertos, No",
      "adjudicados, Prescindidos y Suspendidos son los estados de GuateCompras; «Otros» son",
      "concursos todavía en proceso (vigentes o en evaluación)."),
    map_empty = "Esta municipalidad no publicó concursos en el periodo elegido.",
    updated = "Datos actualizados el",
    hist_title = "Número de municipios según el % de licitaciones y cotizaciones adjudicadas con un solo oferente",
    pre2020_note = paste("Aviso: los años anteriores a 2020 están incompletos. Los datos abiertos",
      "de GuateCompras comienzan en 2020; esos años solo incluyen concursos anteriores que se",
      "actualizaron o terminaron después (2019 tiene una pequeña fracción de un año completo y",
      "2015–2018 casi nada), y la mayoría son compras directas. No son comparables con 2020 en adelante.")
  ),
  en = list(
    title = "Guatecompras Data Project",
    btn_main = "Buyers & Contractors",
    btn_period = "Presidential period",
    btn_contractors = "Contractors",
    desc_main = paste("Buyers & Contractors: explore the whole network. Use the",
      "menu to filter by buyer type or pick specific buyers; the other options",
      "control network type, years, and contractors active in both presidential",
      "periods. When you pick specific buyers, the network also includes the",
      "other buyers that share contractors with your selection."),
    desc_period = paste("Presidential period: shows the awards of one presidency.",
      "The year slider is limited to the chosen period."),
    desc_contractors = paste("Contractors: pick one or more contractors to see",
      "which buyers awarded them contracts."),
    net_type_label = "Network type:",
    net_all = "All contracts",
    net_single = "Only single-bidder contracts (no competition)",
    year_label = "Years:",
    topn_label = "Strongest links to show:",
    buyerfilter_label = "Filter buyers by:",
    bf_all = "All", bf_type = "Buyer type", bf_specific = "Specific buyers",
    type_label = "Buyer type (one):",
    type_names = c("Ministries", "Municipalities", "Other entities"),
    specific_label = "Buyers (one or more):",
    period_label = "Presidential period (one):",
    period_gia = "Presidency of Giammattei", period_are = "Presidency of Arevalo",
    contractors_label = "Contractors (one or more):",
    both_periods = "Only contractors present in both presidential periods",
    placeholder = "Type to search…",
    status_need = "Select at least one option to display the network.",
    status_show = "Showing %s of %s buyer→contractor links (%s; strongest shown).",
    net_lbl_all = "all contracts", net_lbl_single = "single-bidder contracts",
    no_data = "No data for the current selection.",
    tip_net_type = "Choose whether to show all awards or only those from tenders with a single bidder (contracts awarded without competition).",
    tip_buyerfilter = "Restrict the network to a buyer type (Ministries, Municipalities or Other) or to specific buyers. When you pick specific buyers, the network also shows the other buyers that share contractors with your selection.",
    tip_type = "Shows only buyers of the selected type.",
    tip_specific = "Type to search and select one or more buyers to focus on; they are placed at the center of the graph.",
    tip_both_periods = "Shows only contractors that received awards during both the Giammattei presidency (2020–2024) and the Arévalo presidency (2024–2028).",
    tip_year = "Restrict the network to awards whose year (based on the winning bid date) falls within the selected range.",
    tip_contractors = "Type to search and select one or more contractors to see which buyers awarded them contracts.",
    tip_topn = "Maximum number of links to draw, ordered from most to fewest awards. Increase it to see more relationships (may be slower).",
    # --- tabs and map -------------------------------------------------------
    tab_net = "Buyer–contractor network", tab_map = "Municipal Procurement",
    tab_defs = "Definitions",
    map_desc = paste("Municipal Procurement: each municipality is coloured by the percentage of",
      "licitaciones and cotizaciones awarded by its municipality that received a bid from a",
      "single firm. Click a municipality to see how many procedures it ran under each",
      "modality and how many failed."),
    map_year_label = "Years the tender was published:",
    tip_map_year = "Pick one year (move both handles to the same year) or a range of years. The year is when the tender was published on GuateCompras.",
    map_note = "Only purchases by municipalidades are included.",
    map_legend = "% of awarded licitaciones and cotizaciones with a single bidder",
    map_no_data = "No awarded licitaciones or cotizaciones in the period",
    map_popup = "Single bidder",
    map_click = "Click a municipality on the map to see its procedures in detail.",
    map_table_title = "%s (%s) — %s",
    map_all_years = "all years",
    col_method = "Modality", col_awarded = "Awarded", col_desierto = "Desierto (void)",
    col_noadj = "No adjudicado (not awarded)", col_prescind = "Prescindido (dropped)",
    col_susp = "Suspendido (suspended)", col_otros = "Other", col_total = "Total",
    row_total = "Total",
    map_single_line = "Awarded licitaciones and cotizaciones: %s; with a single bidder: %s (%s).",
    map_table_note = paste("Awarded = tenders with an awarded contract. Desierto, No adjudicado,",
      "Prescindido and Suspendido are GuateCompras' own statuses; \"Other\" are tenders still",
      "in progress (open or under evaluation). Modality names are the official Spanish ones."),
    map_empty = "This municipality published no tenders in the selected period.",
    updated = "Data updated on",
    hist_title = "Number of municipalities by % of awarded licitaciones and cotizaciones with a single bidder",
    pre2020_note = paste("Warning: years before 2020 are incomplete. GuateCompras' open data start",
      "in 2020; those years only contain older tenders that were updated or finished later",
      "(2019 holds a small fraction of a full year and 2015–2018 almost nothing), and most are",
      "direct purchases. They are not comparable with 2020 onward.")
  )
)

# Top description, per language: one lead sentence. Where the data come from is in
# the page footer; how to read the graph is in the description under the view buttons.
desc_ui <- function(lang) {
  if (lang == "en") {
    tags$p(class = "app-sub",
      "This app visualizes Guatemala's public-procurement network as a bipartite ",
      "graph linking government buyers to the contractors (suppliers) that were ",
      "awarded contracts. Each link connects a buyer to a contractor it awarded ",
      "at least one contract to.")
  } else {
    tags$p(class = "app-sub",
      "Esta aplicación visualiza la red de contrataciones públicas de Guatemala ",
      "como un grafo bipartito que conecta a las entidades compradoras del Estado ",
      "con los contratistas (proveedores) que obtuvieron adjudicaciones. Cada ",
      "vínculo une a un comprador con un contratista al que le adjudicó al menos ",
      "un contrato.")
  }
}

# "How to read the graph" bullets, shown under the view buttons (both views).
read_bullets <- function(lang) {
  if (lang == "en") tags$ul(class = "read-list",
    tags$li(tags$b("Edge thickness"), " = number of awards."),
    tags$li(tags$b("Node size"), " = total awards the entity is involved in."),
    tags$li(tags$b("Buyer color"), " indicates its type (Ministries, Municipalities, or Other entities)."),
    tags$li("Hover over a link or node to see the total awarded value (GTQ)."))
  else tags$ul(class = "read-list",
    tags$li(tags$b("Grosor del vínculo"), " = número de adjudicaciones."),
    tags$li(tags$b("Tamaño del nodo"), " = total de adjudicaciones en que participa la entidad."),
    tags$li(tags$b("Color del comprador"), " indica su tipo (Ministerios, Municipalidades u Otras entidades)."),
    tags$li("Pase el cursor sobre un vínculo o nodo para ver el valor total adjudicado (GTQ)."))
}

# ---- Definitions tab -------------------------------------------------------
# One entry per procurement modality as GuateCompras labels it in the open data.
# Definitions paraphrase the Ley de Contrataciones del Estado (LCE, Decreto 57-92 del
# Congreso, text with reforms through Decreto 9-2015). `art` = article(s) of the LCE.
# Order = most frequent in the data first.
MODALITIES <- list(
  list(key = "Licitación Pública", art = "Arts. 17, 31, 32 y 38 LCE",
       en_name = "Public tender (licitación pública)",
       es = paste("Procedimiento competitivo que la ley exige cuando el monto total de la compra o contratación",
                  "excede de Q900,000, salvo los casos de excepción. Se hace con bases de licitación y una junta",
                  "que califica las ofertas. Si se presenta un solo oferente, la junta puede adjudicarle si su",
                  "oferta cumple las bases y conviene al Estado; en caso contrario puede abstenerse de adjudicar",
                  "(Art. 31). Si no se presenta ninguno, se prorroga el plazo y, de persistir la ausencia, la",
                  "autoridad puede hacer una compra directa (Art. 32)."),
       en = paste("Competitive procedure required by law when the total value of the purchase or contract exceeds",
                  "Q900,000, except for the exception cases. It runs on tender documents and a panel that scores",
                  "the offers. If only one bidder shows up, the panel may award to it when its offer meets the",
                  "requirements and is in the State's interest; otherwise it may decline to award (Art. 31).",
                  "If no one bids, the deadline is extended and, if there are still no bids, the authority may",
                  "make a direct purchase (Art. 32).")),
  list(key = "Cotización", art = "Arts. 38 y 39 LCE",
       en_name = "Quotation procedure (cotización)",
       es = paste("Procedimiento para compras o contrataciones de más de Q90,000 y hasta Q900,000. Consiste en",
                  "solicitar, mediante concurso público en GuateCompras, ofertas firmes a proveedores legalmente",
                  "establecidos. Debe mediar un plazo mínimo de ocho días hábiles entre la publicación de la",
                  "convocatoria y la recepción de ofertas."),
       en = paste("Procedure for purchases or contracts above Q90,000 and up to Q900,000. The entity requests firm",
                  "offers from legally established suppliers through a public call on GuateCompras. At least eight",
                  "business days must pass between publishing the call and receiving offers.")),
  list(key = "Compra Directa con Oferta Electrónica", art = "Art. 43 inciso b) LCE",
       en_name = "Direct purchase with electronic offer",
       es = paste("Adquisición, sin licitación ni cotización, por montos mayores de Q10,000 y hasta Q90,000. Se",
                  "hace mediante una oferta electrónica publicada en GuateCompras, con al menos un día hábil entre",
                  "la publicación y la recepción de ofertas. Se adjudica considerando el precio, la calidad y las",
                  "demás condiciones definidas en la oferta."),
       en = paste("Purchase without a licitación or cotización, for amounts above Q10,000 and up to Q90,000. It is",
                  "done through an electronic offer published on GuateCompras, with at least one business day",
                  "between publication and receipt of offers. The award considers price, quality and the other",
                  "conditions set in the offer.")),
  list(key = "Adquisición Directa por Ausencia de Oferta", art = "Art. 32 LCE",
       en_name = "Direct purchase for lack of offers",
       es = paste("Compra directa que la autoridad puede hacer cuando a una licitación no concurre ningún oferente,",
                  "incluso después de prorrogar el plazo para recibir ofertas."),
       en = paste("Direct purchase the authority may make when a licitación receives no bids, even after the",
                  "deadline for offers has been extended.")),
  list(key = "Procedimientos Regulados por el artículo 44 LCE (Casos de Excepción)", art = "Art. 44 LCE",
       en_name = "Procedures under Art. 44 (exception cases)",
       es = paste("Casos en que no se exige licitación ni cotización: situaciones derivadas de estados de excepción;",
                  "compra directa de vacunas y medicamentos por el Ministerio de Salud y el IGSS al amparo de",
                  "convenios internacionales; adquisiciones en el extranjero; ciertas compras del Banco de",
                  "Guatemala (acuñación de moneda, billetes); contratación de servicios técnicos y profesionales",
                  "individuales; y compras del Tribunal Supremo Electoral vinculadas a procesos electorales."),
       en = paste("Cases where neither a licitación nor a cotización is required: situations arising from declared",
                  "states of exception; direct purchase of vaccines and medicines by the Ministry of Health and",
                  "IGSS under international agreements; purchases abroad; certain Bank of Guatemala purchases",
                  "(coinage, banknotes); hiring of individual technical and professional services; and Supreme",
                  "Electoral Tribunal purchases tied to elections.")),
  list(key = "Arrendamiento o Adquisición de Bienes Inmuebles", art = "Art. 43 inciso e) LCE",
       en_name = "Lease or purchase of real estate",
       es = paste("Alquiler de inmuebles cuando la entidad no los tiene, los tiene en cantidad insuficiente o en",
                  "condiciones inadecuadas; debe justificarse la necesidad y que el precio sea razonable respecto",
                  "al mercado. También cubre la compra de inmuebles indispensables por su ubicación que solo puede",
                  "vender una persona, a un precio no mayor al avalúo del Ministerio de Finanzas Públicas."),
       en = paste("Renting property when the entity has none, too little, or unsuitable premises; the need must be",
                  "justified and the price reasonable relative to the market. It also covers buying property that",
                  "is indispensable because of its location and can be bought from only one person, at no more",
                  "than the Ministry of Public Finance's appraisal.")),
  list(key = "Arrendamientos por Cotización / por Licitación Pública", art = "Art. 43 inciso d) LCE",
       en_name = "Leases by quotation / by public tender",
       es = paste("Arrendamientos (por ejemplo de equipo o vehículos), que la ley somete a la modalidad de",
                  "cotización; GuateCompras también registra una variante por licitación pública. Las bases deben",
                  "indicar, entre otros, el valor de compra del bien, el valor total del contrato, las rentas",
                  "mensuales y las causales de resolución. No puede prorrogarse el plazo contractual."),
       en = paste("Leases (for example of equipment or vehicles), which the law subjects to the cotización",
                  "procedure; GuateCompras also records a variant by licitación pública. The bidding documents must",
                  "state, among other things, the purchase value of the asset, the total contract value, the",
                  "monthly rent and the grounds for termination. The contract term cannot be extended.")),
  list(key = "Compra Directa con Oferta Electrónica (Ley de Emergencia COVID-19)", art = "",
       en_name = "Direct purchase with electronic offer (COVID-19 Emergency Law)",
       es = paste("Compras directas con oferta electrónica realizadas al amparo de la legislación de emergencia",
                  "por la pandemia de COVID-19, no de la LCE. GuateCompras las registra con este nombre."),
       en = paste("Direct purchases with electronic offer made under the COVID-19 emergency legislation, not the",
                  "LCE itself. GuateCompras records them under this name.")),
  list(key = "Negociaciones entre Entidades Públicas", art = "Art. 2 LCE",
       en_name = "Negotiations between public entities",
       es = paste("Adquisición de bienes y servicios entre dependencias de los organismos del Estado y entre estas y",
                  "entidades descentralizadas, autónomas, unidades ejecutoras y municipalidades, regulada por el",
                  "reglamento de la ley."),
       en = paste("Purchases of goods and services between units of the State's branches, and between them and",
                  "decentralized or autonomous entities, executing units and municipalities, regulated by the",
                  "law's regulation.")),
  list(key = "Adquisiciones con proveedor único", art = "Art. 43 inciso c) LCE",
       en_name = "Purchases from a sole supplier",
       es = paste("Se usa cuando el bien o servicio, por su naturaleza y condiciones, solo puede obtenerse de un",
                  "proveedor. La entidad publica una invitación (Diario Oficial, un diario de mayor circulación y",
                  "GuateCompras) para que los interesados manifiesten su disposición a ofertar en un plazo máximo",
                  "de cinco días hábiles. Si nadie se presenta o se presenta uno solo, la autoridad puede contratar",
                  "con el proveedor único; si hay más de uno, se aplica la modalidad que corresponda."),
       en = paste("Used when the good or service, by its nature and conditions, can be obtained from only one",
                  "supplier. The entity publishes an invitation (Official Gazette, a major newspaper and",
                  "GuateCompras) for interested parties to declare their willingness to bid within at most five",
                  "business days. If no one or only one shows up, the authority may contract the sole supplier;",
                  "if more than one does, the applicable modality is used.")),
  list(key = "Subasta Pública", art = "Art. 89 LCE",
       en_name = "Public auction",
       es = paste("Procedimiento para vender (enajenar) bienes del Estado o de sus entidades: inmuebles, muebles o",
                  "materiales. Es una venta que hace el Estado, no una compra, y se hace con publicidad y",
                  "concurrencia de oferentes."),
       en = paste("Procedure for the sale (disposal) of State property or that of its entities: real estate, movables",
                  "or materials. It is a sale by the State, not a purchase, and is run with publicity and",
                  "competition among bidders.")),
  list(key = "Otros (concesiones, Art. 54, convenios y tratados internacionales, donaciones, dragados)", art = "Arts. 1, 43 f), 54 y 95 LCE",
       en_name = "Other (concessions, Art. 54, international agreements, donations, dredging)",
       es = paste("Muy pocos casos. Concesión (Art. 95): el Estado autoriza a un particular a construir, operar y",
                  "administrar una obra o servicio público, por su cuenta y riesgo, a cambio de cobrar a los",
                  "usuarios. Art. 54: compras de ONG, fideicomisos y otras entidades privadas que administran",
                  "fondos públicos, que deben publicarse en GuateCompras. Convenios, tratados y donaciones (Art. 1):",
                  "adquisiciones al amparo de instrumentos internacionales o de fondos de donaciones. Dragado",
                  "(Art. 43 f): limpieza del fondo de ríos y puertos, que se hace por administración."),
       en = paste("Very few cases. Concession (Art. 95): the State authorizes a private party to build, operate and",
                  "manage a public work or service at its own risk in exchange for charging users. Art. 54:",
                  "purchases by NGOs, trusts and other private entities that manage public funds, which must be",
                  "published on GuateCompras. International agreements, treaties and donations (Art. 1): purchases",
                  "under international instruments or donation funds. Dredging (Art. 43 f): cleaning the bed of",
                  "rivers and ports, which is done by the administration itself."))
)

# Modalities in the law that the open data do not label separately.
MODALITIES_OTHER <- list(
  list(key = "Compra de baja cuantía", art = "Art. 43 inciso a) LCE", en_name = "Low-value purchase (baja cuantía)",
       es = paste("Adquisición directa por montos de hasta Q10,000, exceptuada de los procesos competitivos. Se",
                  "publica en GuateCompras una vez recibido el bien o servicio."),
       en = paste("Direct purchase of up to Q10,000, exempt from competitive processes. It is published on",
                  "GuateCompras after the good or service is received.")),
  list(key = "Contrato abierto", art = "Arts. 46 y 46 bis LCE", en_name = "Open contract (contrato abierto)",
       es = paste("Modalidad coordinada por el Ministerio de Finanzas Públicas (Dirección General de Adquisiciones",
                  "del Estado) para seleccionar, por concurso público, proveedores de bienes y servicios de uso",
                  "general y constante, a solicitud de dos o más instituciones. Las entidades compran luego",
                  "directamente a los proveedores seleccionados. No se hacen contratos abiertos con proveedores únicos."),
       en = paste("Modality coordinated by the Ministry of Public Finance (Dirección General de Adquisiciones del",
                  "Estado) to select, through a public tender, suppliers of goods and services of general and",
                  "constant use, at the request of two or more institutions. Entities then buy directly from the",
                  "selected suppliers. Open contracts are never made with sole suppliers.")),
  list(key = "Subasta electrónica inversa", art = "Art. 54 bis LCE", en_name = "Reverse electronic auction",
       es = paste("Modalidad para bienes y servicios estandarizados, operada en GuateCompras: los postores habilitados",
                  "pujan en tiempo real a la baja, partiendo de un precio de referencia del INE, y se adjudica al",
                  "precio más bajo. Solo se autoriza la puja si hay al menos tres postores habilitados."),
       en = paste("Modality for standardized goods and services, run on GuateCompras: qualified bidders bid downward",
                  "in real time from an INE reference price, and the award goes to the lowest price. Bidding is",
                  "authorized only if there are at least three qualified bidders."))
)

defs_ui <- function(lang) {
  en <- identical(lang, "en")
  item <- function(m) {
    txt <- if (en) m$en else m$es
    nm  <- if (en) m$en_name else m$key
    sub <- c(if (en) m$key, if (nzchar(m$art)) m$art)
    div(class = "def-item",
        div(span(class = "def-name", nm),
            if (length(sub)) span(class = "def-art", paste0("  —  ", paste(sub, collapse = " · ")))),
        if (!is.null(txt)) tags$p(txt))
  }
  div(class = "defs",
    tags$h4(if (en) "Single bidder" else "Un solo oferente"),
    if (en) tagList(
      tags$p(HTML(paste0("A tender has a <b>single bidder</b> when exactly one firm submitted a bid in it. ",
        "In this app the bidders of a tender are the distinct firms with a bid recorded in the ",
        "GuateCompras open data (the same firm bidding twice counts once; the law allows each person ",
        "only one offer per tender, Art. 25)."))),
      tags$p(HTML(paste0("In the <b>map</b>, the share of single-bidder awards is computed over the licitaciones ",
        "and cotizaciones that were awarded: awarded tenders with exactly one bidder divided by all awarded ",
        "tenders, for the buying municipalidad and the years selected. In the <b>network</b>, ",
        "the \"single-bidder contracts\" view keeps only awards from such tenders."))),
      tags$p("A single bidder is not illegal in itself: for a licitación the law lets the panel award to the only ",
        "bidder if its offer meets the requirements and suits the State's interest (Art. 31). It is a signal of ",
        "little competition, which can reflect a thin market, a narrow specification or limited local supply, ",
        "and does not by itself show wrongdoing."))
    else tagList(
      tags$p(HTML(paste0("Un concurso tiene <b>un solo oferente</b> cuando exactamente una empresa presentó oferta. ",
        "En esta aplicación, los oferentes de un concurso son las empresas distintas con una oferta registrada ",
        "en los datos abiertos de GuateCompras (una misma empresa que oferta dos veces cuenta una sola vez; la ley ",
        "permite a cada persona presentar una sola oferta, Art. 25)."))),
      tags$p(HTML(paste0("En el <b>mapa</b>, la proporción de adjudicaciones con un solo oferente se calcula sobre las ",
        "licitaciones y cotizaciones adjudicadas: concursos adjudicados con exactamente un oferente dividido entre ",
        "todos los concursos adjudicados, para la municipalidad compradora y los años seleccionados. En la ",
        "<b>red</b>, la vista «contratos sin competencia» conserva solo las adjudicaciones de esos concursos."))),
      tags$p("Un solo oferente no es ilegal en sí mismo: en una licitación la ley permite que la junta adjudique al ",
        "único oferente si su oferta cumple los requisitos y conviene a los intereses del Estado (Art. 31). Es una ",
        "señal de poca competencia, que puede reflejar un mercado pequeño, especificaciones muy particulares u ",
        "oferta local limitada, y no prueba por sí misma una irregularidad.")),

    tags$h4(if (en) "Procurement modalities" else "Modalidades de compra"),
    tags$p(class = "app-sub", if (en)
      paste("Names are GuateCompras' own labels for the procurement method. LCE = Ley de Contrataciones del Estado",
            "(Decreto 57-92 del Congreso), text with reforms through Decreto 9-2015. Amounts are those in that text and",
            "may change if the law is reformed; the official text prevails. Definitions are summaries, not legal advice.")
      else paste("Los nombres son los que usa GuateCompras para el método de compra. LCE = Ley de Contrataciones del",
                 "Estado (Decreto 57-92 del Congreso), texto con reformas hasta el Decreto 9-2015. Los montos son los de ese",
                 "texto y pueden cambiar si se reforma la ley; prevalece el texto oficial. Las definiciones son resúmenes, no",
                 "asesoría legal.")),
    lapply(MODALITIES, item),
    tags$h4(if (en) "Other modalities in the law (not labelled separately in the data)"
            else "Otras modalidades de la ley (no aparecen por separado en los datos)"),
    lapply(MODALITIES_OTHER, item)
  )
}

# Bar chart (inline SVG, no extra packages) of how many municipalities fall in each
# colour bin of the map, plus a grey bar for municipalities with no data.
map_hist_svg <- function(vals, labels, cols) {
  W <- 480; H <- 210; x0 <- 10; top <- 24; bottom <- 40
  n <- length(vals); slot <- (W - 2 * x0) / n; bw <- slot - 8
  hmax <- H - top - bottom; vmax <- max(vals, 1)
  bars <- vapply(seq_len(n), function(i) {
    h <- hmax * vals[i] / vmax; x <- x0 + (i - 1) * slot + 4; y <- H - bottom - h
    sprintf(paste0('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s" stroke="#555" stroke-width="0.6"><title>%s: %d</title></rect>',
                   '<text x="%.1f" y="%.1f" text-anchor="middle" font-size="13" font-weight="600" fill="#24324a">%d</text>',
                   '<text x="%.1f" y="%.1f" text-anchor="middle" font-size="11" fill="#57606a">%s</text>'),
            x, y, bw, h, cols[i], labels[i], vals[i],
            x + bw / 2, y - 4, vals[i],
            x + bw / 2, H - bottom + 15, labels[i])
  }, "")
  HTML(sprintf('<svg viewBox="0 0 %d %d" style="width:100%%;height:auto;" role="img">%s<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#8a8a8a"/></svg>',
               W, H, paste(bars, collapse = ""), x0, H - bottom, W - x0, H - bottom))
}

# Page footer: where the data come from (per language; dates come from the data).
# Built as ONE string: separate Shiny children would get stray spaces around links.
footer_ui <- function(lang) {
  pre <- as.integer(format(DATA_FROM, "%Y")) < COMPLETE_FROM
  per <- paste(fmt_my(max(DATA_FROM, DATA_COMPLETE), lang), "–", fmt_my(DATA_TO, lang))
  a <- function(url, txt) sprintf('<a href="%s" target="_blank">%s</a>', url, txt)
  l1 <- a("https://ocds.guatecompras.gt/descarga-datos", "ocds.guatecompras.gt/descarga-datos")
  l2 <- a("https://data.open-contracting.org/en/publication/142", "data.open-contracting.org")
  upd <- fmt_date(as.Date(DATA_BUILT), lang)
  txt <- if (lang == "en") paste0(
    "<b>Data source.</b> The procurement data come from GuateCompras, Guatemala's public ",
    "procurement system, published as open data under the Open Contracting Data Standard ",
    "(OCDS) by the Ministry of Public Finance. They are downloaded from the Open Contracting ",
    "Partnership's Data Registry, which mirrors that portal daily (", l1, "; ", l2, "). ",
    "Municipal boundaries are from OCHA/CONRED (2019). The data are refreshed once a month; ",
    "last updated: ", upd, ". Period: ", per,
    if (pre) paste0(", plus incomplete records from ", format(DATA_FROM, "%Y"), " to ", COMPLETE_FROM - 1L),
    ". All calculations are the author's and are not official figures; this app is not ",
    "affiliated with GuateCompras or the Ministry of Public Finance. Where there is any ",
    "discrepancy, the information published on GuateCompras prevails. Author: Diego Romero.")
  else paste0(
    "<b>Fuente de los datos.</b> Los datos de contrataciones provienen de GuateCompras, el ",
    "sistema de contrataciones y adquisiciones del Estado de Guatemala, publicados en formato ",
    "abierto bajo el Estándar de Datos de Contrataciones Abiertas (OCDS) por el Ministerio de ",
    "Finanzas Públicas. Se descargan del Registro de Datos del Open Contracting Partnership, ",
    "que replica ese portal a diario (", l1, "; ", l2, "). Los límites municipales son de ",
    "OCHA/CONRED (2019). Los datos se actualizan una vez al mes; última actualización: ", upd,
    ". Período: ", per,
    if (pre) paste0(", más registros incompletos de ", format(DATA_FROM, "%Y"), " a ", COMPLETE_FROM - 1L),
    ". Los cálculos son del autor y no constituyen cifras oficiales; esta aplicación no está ",
    "afiliada a GuateCompras ni al Ministerio de Finanzas Públicas. Si hay discrepancias, ",
    "prevalece la información publicada en GuateCompras. Elaboración: Diego Romero.")
  div(class = "app-footer", HTML(txt))
}

# ============================== UI =========================================
ui <- page_fluid(
  title = "Guatecompras Data Project",
  theme = bs_theme(version = 5, primary = "#1f6feb"),
  tags$head(tags$style(HTML("
    body { overflow-y: auto; }
    .mode-bar .btn { margin: 2px; }
    .control-panel { background:#f6f8fa; border:1px solid #d0d7de;
                     border-radius:8px; padding:8px 12px; margin-bottom:6px; }
    .app-title { font-weight:700; font-size:1.3rem; margin-bottom:2px; }
    .app-sub   { color:#57606a; font-size:0.86rem; margin:2px 0; }
    .app-details > summary { cursor:pointer; color:#1f6feb; font-size:0.86rem;
                             margin:2px 0 4px; }
    .view-desc { background:#eef4ff; border-left:3px solid #1f6feb;
                 padding:6px 10px; border-radius:4px; font-size:0.88rem;
                 margin:6px 0; color:#24324a; }
    .lang-box { text-align:right; }
    /* Menu titles with a hover explanation get a dotted underline + help cursor */
    .tip-label { border-bottom: 1px dotted #8a8a8a; cursor: help; }
    /* Graph fills the space that's left, but never collapses to a sliver. */
    #net { height: calc(100vh - 520px) !important; min-height: 460px !important; }
    #map { background:#eef2f6; border-radius:6px; }
    .app-footer { border-top:1px solid #d0d7de; margin:18px 0 10px; padding-top:8px;
                  color:#57606a; font-size:0.78rem; line-height:1.4; }
    .app-footer a { color:#1f6feb; }
    .map-hist-title { font-size:0.84rem; font-weight:600; color:#24324a; margin:8px 0 0; }
    /* Browser-style tabs (old Chrome): grey strip, rounded tabs, the active tab is
       white and joins the page below it with curved shoulders. */
    .nav-tabs { background:#dee1e6; padding:8px 10px 0; gap:3px; border-bottom:1px solid #c3c7cd;
                border-radius:10px 10px 0 0; flex-wrap:nowrap; }
    .nav-tabs .nav-item { margin-bottom:0; }
    .nav-tabs .nav-link { position:relative; border:0; border-radius:10px 10px 0 0;
                          background:#cdd1d8; color:#4a4f57; padding:8px 24px; font-size:0.92rem;
                          margin-bottom:0; white-space:nowrap; }
    .nav-tabs .nav-link:hover { background:#e8eaee; color:#202124; }
    .nav-tabs .nav-link.active { background:#fff; color:#202124; font-weight:600;
                                 margin-bottom:-1px; padding-bottom:9px; z-index:2; }
    .nav-tabs .nav-link.active::before, .nav-tabs .nav-link.active::after {
      content:''; position:absolute; bottom:0; width:10px; height:10px; pointer-events:none; }
    .nav-tabs .nav-link.active::before { left:-10px;
      background:radial-gradient(circle at 0 0, transparent 10px, #fff 10.5px); }
    .nav-tabs .nav-link.active::after { right:-10px;
      background:radial-gradient(circle at 100% 0, transparent 10px, #fff 10.5px); }
    .tab-content { border:1px solid #c3c7cd; border-top:0; border-radius:0 0 10px 10px;
                   padding:12px 14px; background:#fff; }
    .read-list { margin:4px 0 0; padding-left:20px; }
    .read-list li { margin:1px 0; }
    .defs h4 { font-size:1.02rem; font-weight:700; margin:16px 0 4px; color:#24324a; }
    .defs .def-item { border-left:3px solid #d0d7de; padding:2px 0 2px 10px; margin:8px 0; }
    .defs .def-name { font-weight:600; color:#24324a; }
    .defs .def-art  { color:#57606a; font-size:0.8rem; }
    .defs p { font-size:0.9rem; margin:2px 0; }
    .leaflet-container .legend { max-width:200px; white-space:normal; font-size:11px; line-height:15px; }
    .map-table { font-size:0.78rem; margin-bottom:6px; }
    .map-table th { white-space:normal; vertical-align:bottom; }
    .map-table th.num, .map-table td.num { text-align:right; }
  ")),
  tags$script(HTML("
    Shiny.addCustomMessageHandler('setMode', function(m){
      document.querySelectorAll('.mode-btn').forEach(function(b){
        var on = (b.id === 'mode_' + m);
        b.classList.toggle('btn-primary', on);
        b.classList.toggle('btn-outline-primary', !on);
      });
    });
  "))),

  fluidRow(
    column(9, uiOutput("title_ui")),
    column(3, div(class = "lang-box",
      radioButtons("lang", NULL, c("Español" = "es", "English" = "en"),
                   selected = "es", inline = TRUE)))
  ),
  navset_tab(
    id = "tab",

    # ---- TAB 1: buyer-contractor network ------------------------------------
    nav_panel(
      title = uiOutput("tab_net_title", inline = TRUE), value = "net",
      uiOutput("desc_ui"),
      div(class = "mode-bar",
          actionButton("mode_main",        I18N$es$btn_main,        class = "btn mode-btn btn-primary"),
          actionButton("mode_contractors", I18N$es$btn_contractors, class = "btn mode-btn btn-outline-primary")),
      uiOutput("view_desc"),

      div(class = "control-panel",
          fluidRow(
            column(5, uiOutput("mode_control")),
            column(4, uiOutput("net_type_ui"), uiOutput("year_ui"), uiOutput("year_note_ui")),
            column(3, uiOutput("topn_ui"))
          )),

      textOutput("status"),
      visNetworkOutput("net", height = "600px")
    ),

    # ---- TAB 2: municipal map -----------------------------------------------
    nav_panel(
      title = uiOutput("tab_map_title", inline = TRUE), value = "map",
      uiOutput("map_desc_ui"),
      div(class = "control-panel",
          fluidRow(
            column(5, uiOutput("map_year_ui")),
            column(7, uiOutput("map_note_ui")))),
      fluidRow(
        column(6, leafletOutput("map", height = "560px"), uiOutput("map_hist")),
        column(6, uiOutput("map_info")))
    ),

    # ---- TAB 3: definitions -------------------------------------------------
    nav_panel(
      title = uiOutput("tab_defs_title", inline = TRUE), value = "defs",
      uiOutput("defs_ui")
    )
  ),

  uiOutput("footer_ui")
)

# ============================== SERVER =====================================
server <- function(input, output, session) {

  tr   <- reactive(I18N[[input$lang %||% "es"]])
  mode <- reactiveVal("main")

  lapply(MODES, function(m)
    observeEvent(input[[paste0("mode_", m)]], mode(m), ignoreInit = TRUE))
  observe(session$sendCustomMessage("setMode", mode()))

  output$title_ui <- renderUI(div(class = "app-title", tr()$title))
  output$desc_ui  <- renderUI(desc_ui(input$lang %||% "es"))
  output$view_desc <- renderUI({
    t <- tr()
    div(class = "view-desc",
        switch(mode(), main = t$desc_main, contractors = t$desc_contractors),
        read_bullets(input$lang %||% "es"))
  })

  # Re-label the mode buttons when the language changes (labels only; the other
  # controls are rendered per-language below and translate themselves).
  observeEvent(input$lang, {
    t <- tr()
    updateActionButton(session, "mode_main",        label = t$btn_main)
    updateActionButton(session, "mode_contractors", label = t$btn_contractors)
  })

  # Global controls, rendered per language with a hover tooltip on each title.
  # Values are preserved across language switches via isolate().
  output$net_type_ui <- renderUI({
    t <- tr()
    radioButtons("net_type", tip(t$net_type_label, t$tip_net_type),
      choiceNames = list(t$net_all, t$net_single),
      choiceValues = list("all", "single"),
      selected = isolate(input$net_type) %||% "all")
  })
  output$year_ui <- renderUI({
    t <- tr()
    sliderInput("year_range", tip(t$year_label, t$tip_year),
      min = YR_MIN, max = YR_MAX,
      value = isolate(input$year_range) %||% c(YR_DEFAULT_MIN, YR_MAX),
      step = 1, sep = "", width = "100%")
  })
  output$year_note_ui <- renderUI({
    yr <- input$year_range
    if (!is.null(yr) && yr[1] < COMPLETE_FROM)
      div(class = "app-sub", style = "color:#9a6700;", tr()$pre2020_note)
  })
  output$topn_ui <- renderUI({
    t <- tr()
    sliderInput("top_n", tip(t$topn_label, t$tip_topn),
      min = 50, max = 1500, value = isolate(input$top_n) %||% 300,
      step = 50, width = "100%")
  })

  # View-specific control ---------------------------------------------------
  output$mode_control <- renderUI({
    t <- tr()
    switch(mode(),
      main = tagList(
        selectInput("buyer_filter", tip(t$buyerfilter_label, t$tip_buyerfilter),
          choices = setNames(c("all", "type", "specific"),
                             c(t$bf_all, t$bf_type, t$bf_specific)),
          selected = isolate(input$buyer_filter) %||% "all", width = "100%"),
        uiOutput("buyer_sub"),
        checkboxInput("both_periods", tip(t$both_periods, t$tip_both_periods),
                      value = isolate(input$both_periods) %||% FALSE)),
      contractors = selectizeInput("sel_contractors",
        tip(t$contractors_label, t$tip_contractors),
        choices = contractor_choices, multiple = TRUE, width = "100%",
        options = list(placeholder = t$placeholder, maxOptions = 1000))
    )
  })

  # Sub-control for the buyer filter menu (type radio OR specific selectize)
  output$buyer_sub <- renderUI({
    t <- tr()
    req(mode() == "main")
    switch(input$buyer_filter %||% "all",
      type = radioButtons("sel_type", tip(t$type_label, t$tip_type),
        choices = setNames(BUYER_TYPES, t$type_names), selected = BUYER_TYPES[1]),
      specific = selectizeInput("sel_buyers", tip(t$specific_label, t$tip_specific),
        choices = buyer_choices, multiple = TRUE, width = "100%",
        options = list(placeholder = t$placeholder, maxOptions = 1000)),
      NULL)
  })

  # --- Filtering pipeline --------------------------------------------------
  mode_filtered <- reactive({
    e <- edges_all
    if (identical(input$net_type, "single")) e <- e[single_bidder == TRUE]
    yr <- input$year_range
    if (!is.null(yr)) e <- e[purchase_year >= yr[1] & purchase_year <= yr[2]]

    m <- mode()
    if (m == "main") {
      bf <- input$buyer_filter %||% "all"
      if (bf == "type" && !is.null(input$sel_type)) {
        e <- e[buyer_type == input$sel_type]
      } else if (bf == "specific") {
        if (length(input$sel_buyers)) {
          # Keep the selected buyers' contractors, and every buyer that also
          # contracts with those contractors -- but NOT those other buyers'
          # remaining contractors. i.e. keep every edge that touches one of the
          # selected buyers' contractors, and nothing beyond.
          c1 <- unique(e[buyer_id %in% input$sel_buyers]$contractor_id)
          e  <- e[contractor_id %in% c1]
        } else {
          e <- e[0]
        }
      }
      if (isTRUE(input$both_periods) && nrow(e)) {
        both <- e[!is.na(presidential_period),
                  .(np = uniqueN(presidential_period)), by = contractor_id][np == 2L, contractor_id]
        e <- e[contractor_id %in% both]
      }
    } else if (m == "contractors") {
      e <- if (length(input$sel_contractors)) e[contractor_id %in% input$sel_contractors] else e[0]
    }
    e
  })

  agg_edges <- reactive({
    e <- mode_filtered()
    if (!nrow(e)) return(e[, .(buyer_id, contractor_id, n_awards, value_gtq)][0])
    e[, .(n_awards = sum(n_awards), value_gtq = sum(value_gtq)),
      by = .(buyer_id, contractor_id)]
  })

  top_edges <- reactive({
    e <- agg_edges()
    if (!nrow(e)) return(e)
    setorder(e, -n_awards, -value_gtq)
    n <- input$top_n %||% 300   # the slider does not exist yet on the first render
    # When focusing on specific buyers, always keep their own edges (so the
    # selected buyer is present and can be centered), then fill up to n with the
    # strongest remaining edges.
    if (identical(mode(), "main") && identical(input$buyer_filter, "specific") &&
        length(input$sel_buyers)) {
      sel  <- e[buyer_id %in% input$sel_buyers]
      if (nrow(sel) >= n) return(head(sel, n))
      rest <- head(e[!buyer_id %in% input$sel_buyers], n - nrow(sel))
      return(rbind(sel, rest))
    }
    head(e, n)
  })

  # Selected buyers to pin at the center of the graph (specific-buyer focus only)
  center_ids <- reactive({
    if (identical(mode(), "main") && identical(input$buyer_filter, "specific"))
      input$sel_buyers %||% character(0) else character(0)
  })

  output$status <- renderText({
    t <- tr(); e <- agg_edges()
    needs <- (mode() == "contractors" && !length(input$sel_contractors)) ||
             (mode() == "main" && identical(input$buyer_filter, "specific") &&
                !length(input$sel_buyers))
    if (needs) return(t$status_need)
    net_lbl <- if (identical(input$net_type, "single")) t$net_lbl_single else t$net_lbl_all
    sprintf(t$status_show, formatC(nrow(top_edges()), big.mark = ","),
            formatC(nrow(e), big.mark = ","), net_lbl)
  })

  # --- Render network (static; identical across languages) -----------------
  output$net <- renderVisNetwork({
    t <- tr(); e <- top_edges()
    validate(need(nrow(e) > 0, t$no_data))

    b_ids <- unique(e$buyer_id); c_ids <- unique(e$contractor_id)
    b_str <- e[, .(s = sum(n_awards), v = sum(value_gtq)), by = buyer_id]
    c_str <- e[, .(s = sum(n_awards), v = sum(value_gtq)), by = contractor_id]
    bn <- buyers[buyer_id %in% b_ids]; cn <- contractors[contractor_id %in% c_ids]

    scale_size <- function(s) 10 + 25 * (s - min(s)) / (max(s) - min(s) + 1e-9)
    show_labels <- (length(b_ids) + length(c_ids)) <= 60

    bm <- b_str[match(bn$buyer_id, buyer_id)]
    cm <- c_str[match(cn$contractor_id, contractor_id)]

    # Pin selected buyers at the center so the layout forms around them, and
    # emphasize them (thick dark border + shadow) so the center is identifiable.
    is_center <- bn$buyer_id %in% center_ids()
    bx <- rep(NA_real_, nrow(bn)); by <- rep(NA_real_, nrow(bn))
    k <- sum(is_center)
    if (k == 1) { bx[is_center] <- 0; by[is_center] <- 0 }
    else if (k > 1) {                       # cluster several around the origin
      ang <- head(seq(0, 2 * pi, length.out = k + 1), k)
      bx[is_center] <- 70 * cos(ang); by[is_center] <- 70 * sin(ang)
    }
    b_bg <- unlist(COL[TYPE_GROUP[bn$buyer_type]], use.names = FALSE)

    nodes <- rbind(
      data.table(
        id = paste0("B_", bn$buyer_id),
        label = if (show_labels) bn$buyer_name else "",
        group = TYPE_GROUP[bn$buyer_type],
        title = paste0("<b>", bn$buyer_name, "</b><br>", bn$buyer_type,
                       "<br>Adjudicaciones: ", bm$s,
                       "<br>Valor total: ", fmt_q(bm$v)),
        value = scale_size(bm$s) * fifelse(is_center, 1.8, 1),
        x = bx, y = by, fixed = is_center,
        borderWidth = fifelse(is_center, 6, 1),
        shadow = is_center,
        color.background = fifelse(is_center, b_bg, NA_character_),
        color.border     = fifelse(is_center, "#111111", NA_character_)),
      data.table(
        id = paste0("C_", cn$contractor_id),
        label = if (show_labels) cn$contractor_name else "",
        group = "Contratista",
        title = paste0("<b>", cn$contractor_name, "</b><br>Contratista",
                       "<br>Tipo jurídico: ", cn$legal_type,
                       "<br>Adjudicaciones: ", cm$s,
                       "<br>Valor total: ", fmt_q(cm$v)),
        value = scale_size(cm$s),
        x = NA_real_, y = NA_real_, fixed = FALSE,
        borderWidth = 1, shadow = FALSE,
        color.background = NA_character_, color.border = NA_character_)
    )
    vedges <- data.table(
      from = paste0("B_", e$buyer_id), to = paste0("C_", e$contractor_id),
      value = e$n_awards,
      title = paste0("Adjudicaciones: ", e$n_awards,
                     "<br>Valor total: ", fmt_q(e$value_gtq)))

    vn <- visNetwork(nodes, vedges) |>
      visGroups(groupname = "Ministerio",    color = list(background = COL$Ministerio,    border = "#0b4bbd"), shape = "square") |>
      visGroups(groupname = "Municipalidad", color = list(background = COL$Municipalidad, border = "#5a2ca0"), shape = "square") |>
      visGroups(groupname = "Otra entidad",  color = list(background = COL$`Otra entidad`, border = "#a01722"), shape = "square") |>
      visGroups(groupname = "Contratista",   color = list(background = COL$Contratista,   border = "#57606a"), shape = "dot") |>
      visEdges(color = list(color = "#c9d1d9", highlight = "#1f6feb"), smooth = FALSE) |>
      visNodes(scaling = list(min = 10, max = 40)) |>
      visLayout(improvedLayout = FALSE) |>
      visLegend(width = 0.16, position = "right", main = "Tipo de entidad") |>
      visPhysics(solver = "forceAtlas2Based",
                 forceAtlas2Based = list(gravitationalConstant = -50),
                 stabilization = list(iterations = 150)) |>
      visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE)) |>
      visInteraction(hover = TRUE, tooltipDelay = 120, navigationButtons = TRUE)

    # Static in every view: stabilize once, then stop moving. When specific
    # buyers are pinned at the origin, also recenter the viewport on them (a
    # plain fit would center on the whole graph's bounding box instead).
    freeze <- if (length(center_ids()) > 0)
      paste0("function(){ this.setOptions({physics:false});",
             " this.fit({animation:false});",
             " this.moveTo({position:{x:0,y:0}, scale:this.getScale(),",
             " animation:false}); }")
    else
      "function(){ this.setOptions({physics:false}); }"
    vn |> visEvents(stabilizationIterationsDone = freeze)
  })

  # ============================== MAP TAB ===================================
  output$tab_net_title <- renderUI(tr()$tab_net)
  output$tab_map_title <- renderUI(tr()$tab_map)
  output$tab_defs_title <- renderUI(tr()$tab_defs)
  output$defs_ui <- renderUI(defs_ui(input$lang %||% "es"))
  output$map_desc_ui <- renderUI(div(class = "view-desc", tr()$map_desc))
  output$map_note_ui <- renderUI({
    yr <- map_yrs()
    tagList(div(class = "app-sub", style = "margin-top:6px;", tr()$map_note),
            if (yr[1] < COMPLETE_FROM)
              div(class = "app-sub", style = "color:#9a6700;", tr()$pre2020_note))
  })

  # One year = both handles on the same value; a range = different values.
  output$map_year_ui <- renderUI({
    t <- tr(); yrs <- MAP$years
    sliderInput("map_years", tip(t$map_year_label, t$tip_map_year),
      min = min(yrs), max = max(yrs),
      value = isolate(input$map_years) %||% c(max(min(yrs), COMPLETE_FROM), max(yrs)),
      step = 1, sep = "", width = "100%")
  })
  map_yrs <- reactive(input$map_years %||% c(max(min(MAP$years), COMPLETE_FROM), max(MAP$years)))

  # Awarded licitaciones + cotizaciones per municipality in the chosen years, and
  # how many of them had exactly one bidder.
  muni_share <- reactive({
    yr <- map_yrs()
    sh <- MAP$single[year >= yr[1] & year <= yr[2],
                     .(n_awarded = sum(n_awarded), n_single = sum(n_single)), by = pcode]
    sh[, share := n_single / n_awarded]
    sh
  })

  output$map <- renderLeaflet({
    # No basemap tiles on purpose: tile services change their terms (CartoDB now
    # needs an API key) and the municipal outlines are enough context.
    leaflet(options = leafletOptions(minZoom = 6)) |>
      setView(lng = -90.35, lat = 15.6, zoom = 7)
  })

  selected <- reactiveVal(NULL)

  # Repaint the municipalities when the years or the language change. Messages
  # sent before the map exists in the browser are lost, so wait for map_bounds.
  observe({
    req(input$map_bounds)
    t <- tr(); sh <- muni_share()
    nodata <- if (identical(input$lang, "en")) "No data" else "Sin datos"
    px <- leafletProxy("map") |>
      clearGeoJSON() |> clearControls() |>
      addGeoJSON(map_geojson(sh, t), layerId = "munis") |>
      addLegend(position = "bottomright", colors = c(MAP_PAL, MAP_NA),
                labels = c(MAP_BIN_LABELS, nodata), title = t$map_legend, opacity = 0.9)
    pc <- isolate(selected())
    if (!is.null(pc)) px |> addGeoJSON(map_outline(pc), layerId = "sel")
  })

  observeEvent(input$map_geojson_click, {
    pc <- input$map_geojson_click$properties$pcode
    if (!is.null(pc) && pc %in% GEO$pcode) {
      selected(pc)
      leafletProxy("map") |> removeGeoJSON("sel") |>
        addGeoJSON(map_outline(pc), layerId = "sel")
    }
  })

  # Histogram under the map: municipalities per colour bin (same bins as the map)
  output$map_hist <- renderUI({
    t <- tr(); sh <- muni_share()
    sh <- sh[!is.na(share)]
    bin  <- pmin(findInterval(sh$share, MAP_BINS), length(MAP_PAL))
    vals <- c(tabulate(bin, nbins = length(MAP_PAL)), N_MUNI - nrow(sh))
    nodata <- if (identical(input$lang, "en")) "No data" else "Sin datos"
    tagList(div(class = "map-hist-title", t$hist_title),
            map_hist_svg(vals, c(MAP_BIN_LABELS, nodata), c(MAP_PAL, MAP_NA)))
  })

  output$footer_ui <- renderUI(footer_ui(input$lang %||% "es"))

  # Table for the clicked municipality: procedures by modality (rows) and outcome
  # (columns), for the chosen years.
  output$map_info <- renderUI({
    t <- tr(); pc <- selected()
    if (is.null(pc)) return(div(class = "view-desc", t$map_click))
    yr <- map_yrs(); g <- GEO[pcode == pc]
    yr_txt <- if (yr[1] == yr[2]) as.character(yr[1])
              else if (all(yr == range(MAP$years))) t$map_all_years
              else paste0(yr[1], "–", yr[2])
    ttl <- tags$h6(sprintf(t$map_table_title, g$name, g$dept, yr_txt))

    st <- MAP$stats[pcode == pc & year >= yr[1] & year <= yr[2],
                    .(n = sum(n)), by = .(method, status_group)]
    if (!nrow(st)) return(tagList(ttl, div(class = "app-sub", t$map_empty)))

    cols <- MAP$status_groups
    w <- dcast(st, method ~ status_group, value.var = "n", fill = 0L)
    for (cc in setdiff(cols, names(w))) w[, (cc) := 0L]
    w <- w[, c("method", cols), with = FALSE]
    w[, Total := rowSums(.SD), .SDcols = cols]
    setorder(w, -Total)
    allc <- c(cols, "Total")
    fmt  <- function(x) formatC(x, format = "d", big.mark = ",")
    hdr  <- c(t$col_method, t$col_awarded, t$col_desierto, t$col_noadj,
              t$col_prescind, t$col_susp, t$col_otros, t$col_total)
    body <- lapply(seq_len(nrow(w)), function(i)
      tags$tr(tags$td(w$method[i]),
              lapply(allc, function(cc) tags$td(class = "num", fmt(w[[cc]][i])))))
    totals <- tags$tr(class = "fw-bold", tags$td(t$row_total),
              lapply(allc, function(cc) tags$td(class = "num", fmt(sum(w[[cc]])))))
    sh <- muni_share()[pcode == pc]
    single_line <- if (nrow(sh))
      div(class = "app-sub", sprintf(t$map_single_line, fmt(sh$n_awarded), fmt(sh$n_single),
                                     sprintf("%.1f%%", 100 * sh$share)))
    tagList(ttl,
      div(style = "overflow-x:auto;",
        tags$table(class = "table table-sm map-table",
          tags$thead(tags$tr(lapply(seq_along(hdr), function(i)
            tags$th(class = if (i > 1) "num", hdr[i])))),
          tags$tbody(body, totals))),
      single_line,
      div(class = "app-sub", t$map_table_note))
  })
}

shinyApp(ui, server)
