# Regles de l'inventaire des textes affiches (mission 412). Chaque regle est une
# fonction qui rend la liste des fautes : le test la voit rouge sur un cas
# fabrique, puis verte sur le depot. `dict` : liste cle -> list(fr =, en =).

# Cles dont le texte vide est voulu.
inv_vides_voulus <- c(
  "evt_sans_signatures" # suffixe de `paste0("evt_sans_", source)` : rien a ajouter
)

# Mots qui s'ecrivent pareil en francais et en anglais (ou noms propres). Les
# sigles (majuscule ou chiffre apres la 1re lettre) et les mots de 1-2 lettres
# sont admis d'office. N'ajouter qu'un vrai mot francais ou un nom propre.
inv_mots_communs <- c(
  "Accessible", "Action", "Admissible", "Anomalies", "Assistant", "Atlas",
  "Auto", "Capital", "Central", "central", "Code", "Commune", "Configuration",
  "Date", "Description", "Diagnostic", "Excellent", "Exploration", "Exports",
  "Inaccessible", "Justification", "Kanban", "Licence", "Lot", "Max",
  "Maximum", "Message", "Min", "Mode", "Natura", "Notes", "Observation",
  "Option", "Pareto", "Phase", "Pixel", "Points", "Production", "Protection",
  "Provenance", "Radar", "Ratio", "Regret", "Satellite", "Sentinel", "Source",
  "Station", "Total", "total", "Type", "Validation", "Verdict", "Vocation",
  "Volume",
  "bioclim", "cache", "hydric", "national", "normal", "satellite", "stable",
  # noms propres et noms d'algorithme / de fichier
  "Planetary", "Computer", "Theia", "biodivMapR", "Rip", "up", "reroute",
  "auto", "json", "rapport", "Bois", "France", "BD", "For\u00eat", "absent", "max", "phase", "raster", "min", "col", "id", "ug"
)

# Guillemets francais qui citent une valeur, un etat ou une notion, et non un
# bouton ou un onglet. N'ajouter que cela : un bouton doit exister.
inv_citations_hors_libelle <- c(
  "mnh", "parcourable", "non accessible", "non d\u00e9fendable",
  "classes de d\u00e9bardage", "r\u00e9seau connexe", "aucune infraction",
  "on ne sait pas", "tiges \u00e0 comptabiliser", "donn\u00e9e manquante",
  "for\u00eat ancienne", "meilleure", "tire", "qualit\u00e9", "en for\u00eat",
  "absence d'arbres", "proposee", "non renseign\u00e9", "dedans", "dehors",
  "LiDAR HD", "regeneration", "coupe probable", "Coupe probable",
  "\u00e0 v\u00e9rifier", "D\u00e9p\u00e9rissement non suivi", "rien signal\u00e9",
  "al\u00e9as encha\u00een\u00e9s",
  # versions anglaises des precedentes
  "chm", "trafficable", "not accessible", "not defensible", "skidding classes",
  "connected network", "no violation", "unknown", "stems to be counted",
  "missing data", "ancient forest", "better", "pulls", "quality", "in forest",
  "absence of trees", "proposed", "not specified", "inside", "outside",
  "likely cut", "Likely cut", "to check", "Dieback not monitored",
  "nothing reported", "RSQLite", "traversable", # paquet R, valeurs d'etat
  "not defendable", "probable cut", "Stems to count", "no trees", "Probable cut",
  "to be checked", "chained hazards"
)

inv_texte <- function(dict, lang) {
  vapply(dict, function(x) paste(x[[lang]] %||% "", collapse = ""), "")
}

inv_vides <- function(dict, voulus = inv_vides_voulus) {
  vide <- !nzchar(trimws(inv_texte(dict, "fr"))) |
    !nzchar(trimws(inv_texte(dict, "en")))
  setdiff(names(dict)[vide], voulus)
}

inv_copies <- function(dict, communs = inv_mots_communs) {
  fr <- inv_texte(dict, "fr")
  meme <- names(dict)[fr == inv_texte(dict, "en")]
  suspect <- vapply(meme, function(k) {
    x <- gsub("\\{[^{}]*\\}|%[-+#0-9.]*[sdifg]", " ", fr[[k]])
    mots <- regmatches(x, gregexpr("[[:alpha:]][[:alnum:]_]*", x))[[1]]
    mots <- mots[nchar(mots) > 2 & !grepl("^.+[[:upper:][:digit:]]", mots)]
    any(!unlist(strsplit(mots, "_")) %in% communs)
  }, logical(1))
  meme[suspect]
}

# Conversions `%s` dans l'ordre (`%%` ignore) et noms `{...}` tries.
inv_formats <- function(x) {
  x <- gsub("%%", "", x)
  pct <- regmatches(x, gregexpr("%([0-9]+\\$)?[-+#0-9.]*[sdifg]", x))[[1]]
  if (any(grepl("\\$", pct))) pct <- sort(pct)
  acc <- regmatches(x, gregexpr("\\{[A-Za-z_][A-Za-z_.0-9]*\\}", x))[[1]]
  list(pct = gsub("[-+#0-9.]", "", gsub("[0-9]+\\$", "", pct)),
       acc = sort(unique(acc)))
}

inv_formats_differents <- function(dict) {
  fr <- inv_texte(dict, "fr")
  en <- inv_texte(dict, "en")
  names(dict)[!mapply(function(a, b) identical(inv_formats(a), inv_formats(b)),
                      fr, en)]
}

inv_citations <- function(dict, admis = inv_citations_hors_libelle) {
  normal <- function(x) {
    x <- tolower(gsub("[\u00a0\u202f]", " ", x))
    trimws(sub("[ .:\u2026!?]+$", "", trimws(x)))
  }
  motif <- "\u00ab[^\u00ab\u00bb]+\u00bb|\u201c[^\u201c\u201d]+\u201d|\"[^\"]+\""
  fautes <- character()
  for (lang in c("fr", "en")) {
    # sans les balises : leurs attributs ont des guillemets droits
    txt <- stats::setNames(gsub("<[^<>]*>", " ", inv_texte(dict, lang)),
                           names(dict))
    libelles <- normal(txt)
    for (k in names(dict)) {
      for (m in regmatches(txt[[k]], gregexpr(motif, txt[[k]]))[[1]]) {
        cite <- trimws(gsub("^.|.$|^[\u00a0\u202f ]+|[\u00a0\u202f ]+$", "",
                            gsub("[\u00a0\u202f]", " ", m)))
        if (grepl("%s|^\\{.*\\}$", cite) || cite %in% admis) next
        if (!normal(cite) %in% libelles) {
          fautes <- c(fautes, sprintf("%s [%s] : %s", k, lang, cite))
        }
      }
    }
  }
  fautes
}

inv_tenement <- function(dict) {
  # `{...}` retire : un nom de variable n'est pas du texte montre
  fr <- gsub("\\{[^{}]*\\}", " ", inv_texte(dict, "fr"))
  names(dict)[grepl("tenement", fr, ignore.case = TRUE)]
}

inv_mot_banni <- function(dict) {
  tout <- paste(inv_texte(dict, "fr"), inv_texte(dict, "en"))
  names(dict)[grepl("embedding", tout, ignore.case = TRUE)]
}

# --- Lecture du code -------------------------------------------------------

inv_cache <- new.env()

inv_sources <- function() {
  if (!is.null(inv_cache$codes)) return(inv_cache$codes)
  f <- list.files(testthat::test_path("..", "..", "R"), "\\.[Rr]$",
                  full.names = TRUE)
  inv_cache$codes <- stats::setNames(lapply(f, parse, keep.source = FALSE),
                                     basename(f))
  inv_cache$codes
}

# Tous les appels et toutes les chaines d'un code, niveau par niveau (bien plus
# rapide qu'une recursion noeud par noeud). Un seul parcours, garde en memoire.
inv_parcours <- function(code) {
  for (deja in inv_cache$parcours) {
    if (identical(deja$code, code)) return(deja)
  }
  niveau <- as.list(code)
  appels <- chaines <- list()
  while (length(niveau)) {
    type <- vapply(seq_along(niveau), function(i) typeof(niveau[[i]]), "")
    n <- length(appels) + 1L
    appels[[n]] <- niveau[type == "language"]
    chaines[[n]] <- niveau[type == "character"]
    niveau <- unlist(lapply(niveau[type %in% c("language", "pairlist",
                                               "expression", "list")], as.list),
                     recursive = FALSE, use.names = FALSE)
  }
  res <- list(code = code,
              appels = unlist(appels, recursive = FALSE, use.names = FALSE),
              chaines = unique(as.character(unlist(chaines))))
  res$noms <- vapply(res$appels, inv_nom_appel, "")
  inv_cache$parcours <- c(inv_cache$parcours, list(res))
  res
}

# Arguments d'un appel, sans les vides (`x[i, ]`).
inv_args <- function(x) {
  a <- as.list(x)[-1]
  a[!vapply(seq_along(a), function(i) identical(a[[i]], quote(expr = )),
            logical(1))]
}

inv_nom_appel <- function(x) {
  f <- x[[1]]
  if (is.symbol(f)) return(as.character(f))
  if (is.call(f) && length(f) == 3L && is.symbol(f[[1]]) &&
      as.character(f[[1]]) %in% c("$", "::", ":::")) {
    return(as.character(f[[3]]))
  }
  ""
}

inv_est_t <- function(x) {
  is.call(x) && is.call(x[[1]]) && identical(x[[1]][[1]], quote(`$`)) &&
    identical(x[[1]][[3]], quote(t)) && length(x) > 1
}

# Chaines que peut valoir l'argument cle : litteral, ou branches d'un `if`.
inv_cles_litterales <- function(x) {
  if (is.character(x)) return(x)
  if (is.call(x) && identical(x[[1]], quote(`if`))) {
    return(unlist(lapply(as.list(x)[-(1:2)], inv_cles_litterales)))
  }
  character()
}

# Cles appelees et inconnues, et appels dont les arguments ne collent pas.
inv_appels <- function(codes, dict) {
  inconnues <- arguments <- character()
  for (fichier in names(codes)) {
    p <- inv_parcours(codes[[fichier]])
    for (x in p$appels[p$noms %in% c("t", "sprintf")]) {
      if (inv_est_t(x)) {
        for (k in inv_cles_litterales(x[[2]])) {
          if (!k %in% names(dict)) {
            inconnues <- c(inconnues, paste(fichier, k))
          } else if (length(x) > 2) {
            # glue : chaque {nom} doit etre fourni
            voulus <- gsub("[{}]", "", inv_formats(dict[[k]]$fr)$acc)
            manque <- setdiff(voulus, names(x))
            if (length(manque)) {
              arguments <- c(arguments, sprintf("%s %s : {%s}", fichier, k,
                                                 manque))
            }
          }
        }
      }
      # sprintf(i18n$t("cle"), a, b) : autant d'arguments que de `%`
      if (inv_nom_appel(x) == "sprintf" && length(x) > 1 && inv_est_t(x[[2]]) &&
          is.character(x[[2]][[2]]) && x[[2]][[2]] %in% names(dict) &&
          !any(vapply(as.list(x)[-(1:2)], identical, logical(1), quote(...)))) {
        k <- x[[2]][[2]]
        brut <- paste(dict[[k]]$fr, collapse = "")
        attendu <- length(inv_formats(brut)$pct)
        if (!grepl("%[0-9]+\\$", brut) && attendu != length(x) - 2L) {
          arguments <- c(arguments, sprintf("%s %s : %d attendu(s), %d",
                                             fichier, k, attendu,
                                             length(x) - 2L))
        }
      }
    }
  }
  list(inconnues = unique(inconnues), arguments = unique(arguments))
}

# Cles jamais ecrites en entier dans R/, hors familles construites par
# `paste0("prefixe_", ...)` ou `sprintf("prefixe_%s", ...)`.
inv_jamais_appelees <- function(codes, dict) {
  # les cles de TRANSLATIONS sont des noms d'arguments, pas des chaines
  vus <- prefixes <- character()
  for (code in codes) {
    p <- inv_parcours(code)
    vus <- c(vus, p$chaines)
    for (x in p$appels[p$noms %in% c("paste0", "sprintf")]) {
      if (length(x) > 1 && is.character(x[[2]])) {
        prefixes <- c(prefixes, sub("%.*$", "", x[[2]][1]))
      }
    }
  }
  prefixes <- unique(prefixes[grepl("^[a-z][a-z0-9]*_", prefixes)])
  restantes <- setdiff(names(dict), vus)
  restantes[!vapply(restantes, function(k) any(startsWith(k, prefixes)),
                    logical(1))]
}

# Textes ecrits en dur dans les fonctions d'affichage (argument direct, branches
# d'un `if`, morceaux d'un paste()/sprintf()/glue()). Rend "fichier<TAB>texte".
# `HTML()` n'est pas lu : son contenu melange balises et texte.
inv_fonctions_affichage <- c(
  "showNotification", "modalDialog", "modalButton", "actionButton",
  "actionLink", "downloadButton", "p", "h1", "h2", "h3", "h4", "h5", "h6",
  "div", "span", "strong", "em", "small", "li", "label", "a", "tagList",
  "helpText", "card_header", "nav_panel", "checkboxInput",
  "checkboxGroupInput", "selectInput", "textInput", "textAreaInput",
  "numericInput", "sliderInput", "dateInput", "fileInput", "input_switch",
  "radioButtons", "validate", "need", "tooltip", "popover", "withProgress",
  "incProgress", "setProgress", "accordion_panel", "value_box", "addLegend",
  "updateActionButton", "updateSelectInput"
)

# Appels d'affichage d'un code, `tags$*` compris (hors script et style).
inv_affichages <- function(code) {
  p <- inv_parcours(code)
  balise <- vapply(p$appels, function(x) {
    f <- x[[1]]
    is.call(f) && identical(f[[1]], quote(`$`)) && identical(f[[2]], quote(tags))
  }, logical(1))
  p$appels[(p$noms %in% inv_fonctions_affichage | balise) &
             !p$noms %in% c("script", "style")]
}

inv_args_montres <- function(x) {
  args <- inv_args(x)
  noms <- names(args) %||% rep("", length(args))
  args[noms %in% c("", "label", "title", "placeholder", "message", "detail",
                   "ui")]
}

# Les valeurs que peut prendre un argument.
inv_morceaux <- function(a, fonctions) {
  if (is.call(a) && identical(a[[1]], quote(`if`))) {
    branches <- as.list(a)[-(1:2)]
  } else if (is.call(a) && inv_nom_appel(a) %in% fonctions) {
    branches <- inv_args(a)
  } else {
    return(list(a))
  }
  unlist(lapply(branches, inv_morceaux, fonctions), recursive = FALSE)
}

inv_textes_en_dur <- function(codes) {
  trouves <- character()
  est_texte <- function(s) {
    grepl("[[:alpha:]]{3}", s) &&
      grepl(paste0("[[:alpha:]\u2019'] +[[:alpha:]]|^[[:upper:]][[:lower:]]{2}",
                   "|^[[:lower:]]{3,}$|[^ -~]"), s)
  }
  for (fichier in names(codes)) {
    for (x in inv_affichages(codes[[fichier]])) {
      for (a in inv_args_montres(x)) {
        for (s in inv_morceaux(a, c("paste", "paste0", "sprintf", "glue"))) {
          if (is.character(s) && length(s) == 1L && est_texte(s)) {
            trouves <- c(trouves, paste0(fichier, "\t",
                                         encodeString(enc2utf8(s))))
          }
        }
      }
    }
  }
  sort(trouves, method = "radix")
}

# `i18n$t("cle")` sans argument, montre tel quel, pour un texte a trou.
inv_trous_bruts <- function(codes, dict) {
  fautes <- character()
  for (fichier in names(codes)) {
    for (x in inv_affichages(codes[[fichier]])) {
      for (a in inv_args_montres(x)) {
        for (s in inv_morceaux(a, c("paste", "paste0"))) {
          if (inv_est_t(s) && length(s) == 2L && is.character(s[[2]]) &&
              s[[2]] %in% names(dict) &&
              sum(lengths(inv_formats(paste(dict[[s[[2]]]]$fr,
                                            collapse = "")))) > 0) {
            fautes <- c(fautes, paste(fichier, s[[2]]))
          }
        }
      }
    }
  }
  unique(fautes)
}

# Ce qui depasse la liste figee, occurrences comprises.
inv_en_trop <- function(trouves, figes) {
  n <- table(trouves)
  deja <- table(figes)
  as.character(names(n)[as.vector(n) > vapply(names(n), function(k) {
    if (k %in% names(deja)) as.integer(deja[[k]]) else 0L
  }, integer(1))])
}
