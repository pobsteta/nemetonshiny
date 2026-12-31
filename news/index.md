# Changelog

## nemetonshiny 2026.12.8.9000 (développement)

- **T3 et l’ICD refaits quand nemetonsar change** (mission 431). Après
  une mise à jour de nemetonsar, les résultats calculés avec les
  anciennes dates de coupe sont signalés « à refaire : dates de coupe
  améliorées » et « Tout calculer » les refait. Un résultat sans version
  notée est à refaire une fois. SUFOSAT ne change pas.
- **Une étape sans résultat n’est plus « ok »** (mission 430). Dans «
  Tout calculer », le gel tardif, le bilan hydrique et la carte
  climatique restés vides sont en échec, avec la raison ; les étapes
  suivantes continuent et la relance les refait. La carte climatique est
  en échec dès qu’une des trois sources est en panne, même si les autres
  cartes sont là.
- **Coupes : nemetonsar par défaut** (mission 426). Un projet sans choix
  enregistré utilise nemetonsar pour T3 et l’ICD ; SUFOSAT reste
  disponible et un choix enregistré est respecté. Un T3 ou un ICD déjà
  calculé avec SUFOSAT par défaut est « à refaire » une fois, et l’écran
  dit pourquoi.
- **Feux retirés comme dans SUFOSAT** : T3 et l’ICD écartent les objets
  brûlés à 75 % ou plus d’après EFFIS (règle de `nemetonsar`). La carte
  « Événements » reste brute. EFFIS en panne : « feux non retirés » est
  dit, et le calcul est refait ensuite. Un feu nouveau fait refaire T3
  et l’ICD. En panne, les derniers feux connus sont gardés et datés.
  L’application n’interroge EFFIS que pendant un calcul, dans un
  processus tué à 60 s. Écart à la règle de `nemetonsar`, à porter dans
  le paquet : un objet brûlé est aussi retiré d’après l’année la plus
  représentée parmi ses pixels.
- **Un seul bloc « Coupes (T3 et ICD) »** dans « Sources & paramètres »,
  avec un bouton « Enregistrer » ; rien ne s’enregistre au clic. Le
  seuil de probabilité n’apparaît qu’avec SUFOSAT. « Activer les coupes
  rases dans T3 » vaut désormais aussi avec nemetonsar.
- **reGénération, « Essence à tester »** (mission 423) : aide du « i »
  réécrite en paragraphes (ce que la liste teste, ce que la carte
  montre) ; « Sans essence précise (défaut) » ; l’indice de priorité est
  peint sur une échelle fixe de 0 à 100 (carte et légende), les autres
  couches gardent la leur.
- Le code BD Forêt dominant est apporté aux UGF pour la liste. Le groupe
  de tête s’appelle « Même groupe que les peuplements en place » :
  `nemeton` classe par grande famille et y met aussi des essences
  absentes de la région ; l’app ne filtre pas.
- T3 : « Source des coupes : … » sous la carte (l’ICD garde « Coupes
  retirées d’après : … »).
- **Source des coupes au choix** (mission 373 b) : SUFOSAT (par défaut,
  mêmes chiffres) ou nemetonsar, pour T3 et l’ICD (réglages des
  sources). La carte radar est celle d’« Événements ». Un échec de
  nemetonsar est dit, sans repli sur SUFOSAT. Cœur
  `nemeton (>= 2026.12.28)`.
- **Événements** : avec un ICD dont les coupes viennent de SUFOSAT, une
  seconde version (coupes nemetonsar, mêmes images) sert à la carte.
  Deux sous-onglets, « Carte » et « Tableau ».
- Avec nemetonsar : un échec est dit sans faire tomber l’application ;
  T3 d’une autre source est recalculé et suit la fenêtre réglée ; la
  source de T3 est affichée ; un ICD de source inconnue est écarté d’«
  Événements » ; `ATTRIBUTIONS.txt` nomme la source des coupes de l’ICD.
  Une surface brûlée peut être comptée comme une coupe (dit à côté du
  choix).
- RECONFORT : plus d’avis d’emprise introuvable tant que la zone n’est
  pas choisie ; base injoignable dite à part.
- Un arrêt demandé depuis le bloc de progression ou l’onglet Santé clôt
  aussi « Tout calculer » ; les téléchargements s’arrêtent entre deux
  sources ou dalles.

### Le chargement de CarHab se voit et ne fige plus l’application (mission 422)

- « Charger CarHab » télécharge hors de la session : l’application reste
  utilisable.
- Dès le clic, un avis « Chargement de CarHab en cours… » reste en bas à
  droite et le bouton est grisé (« Chargement… ») jusqu’à la réussite ou
  l’échec, dit avec sa raison.
- Un changement de projet ne bloque pas l’autre projet ; un même projet
  ne se charge pas deux fois ; le cache CarHab n’est plus jamais à
  moitié écrit.
- Un projet supprimé pendant le chargement n’a pas son dossier recréé.
- Corrigé : les polygones de CarHab s’affichent sous les contours d’UGF,
  et non plus par-dessus.

### L’essence des UGF arrive aux itinéraires (mission 413)

Jusqu’ici, faute d’essence, 8 itinéraires sur 12 restaient en « donnée
manquante ».

- L’essence vient de la BD Forêt déjà en cache (celle qui couvre la plus
  grande part de l’UGF, code IFN ESPAR donné par le cœur). « Feuillus »,
  « Conifères » ou « Mixte » ne donnent pas d’essence. Aucun
  téléchargement ni recalcul.
- Nouveau sous-onglet « Essences des UGF » : choix pour une ou plusieurs
  UGF, gardé avec le projet (`data/itin_essences.json`), prioritaire et
  réversible.
- Une classe de groupe (« Chênes décidus », « Sapin, épicéa ») ne donne
  qu’une essence « retenue, à confirmer », comptée à part ; les
  itinéraires qu’une autre espèce du groupe accepterait sortent « à
  trancher ». Sous 20 % de l’UGF couverts, l’essence reste manquante.
- La carte des essences, si elle existe, propose une essence et sa part
  de l’UGF, en nommant l’espèce avant l’acceptation ; jamais appliquée
  seule. « Accepter toutes les propositions » laisse les classes de
  groupe à trancher.
- « Essence manquante » (pente, desserte, etc. de même) au lieu de «
  Donnée manquante pour trancher » ; le bandeau compte les UGF avec
  essence et dit d’où elle vient.
- La ligne incomplète n’est plus colorée en entier : un filet à gauche.

### Un test passe tous les messages en revue (mission 412)

- Un inventaire rapide contrôle toutes les traductions : français et
  anglais présents et distincts, mêmes `%s`/`{…}`, clés appelées
  existantes, libellés cités entre guillemets existants ; aucun nouveau
  texte écrit en dur.
- Corrigé : deux messages renvoyaient à un bouton « Enregistrer ce
  projet comme zone de suivi » qui n’existe pas (c’est « Générer les
  zones de suivi ») ; l’option « Compléter la normale avec les pixels
  voisins », le panneau « Affiner la reGénération avec l’IA » et la case
  « Forcer… » sont cités par leur vrai nom.
- Corrigé : l’échec d’écriture du plan d’échantillonnage n’annonce plus
  qu’il bloque la création des zones de suivi (elles partent des UGF).
- Corrigé : plus d’anglais dans la version française (tendance FAST,
  indice de stress, fragments, tènements) ni de français dans l’anglaise
  (surface totale, erreurs de parcelles et de BD Forêt).
- Le test voit aussi les guillemets droits, les textes des branches
  `if`, les textes à trou montrés sans arguments et « tenement » sans
  accent (corrigé).
- « embedding » devient « signature » dans tous les textes montrés.

### Boutons à droite dans Synthèse, « Itinéraires » lisible (mission 388)

- « Rendement et plan d’actions » a deux sous-onglets : rendement net et
  risque de ruine, puis plan d’actions P4 ; chacun dit quoi faire quand
  il est vide.

- Effet de la gestion, plan P4 et « Ce que les modèles voient » : les
  boutons sont dans un panneau repliable « Tableau des actions », à
  droite.

- « Itinéraires » : deux sous-onglets (classement, admissibles), un seul
  défilement avec en-têtes fixes, bandeaux sur une ligne (détail au
  clic), nom des UGF au lieu de leur identifiant.

- Les listes déroulantes « profil » et « référence » ne sont plus
  tronquées.

- Console : sans emprise de zone, la couche RECONFORT n’est plus lue
  (elle s’affichait non découpée) ; plus d’avis pour un projet sans
  inventaire de terrain ; une restauration lente n’est plus interrompue
  au bout de 30 s.

- Station : un fichier d’UGF manquant est nommé, et une erreur de
  lecture ne s’affiche plus deux fois.

### Les « Événements » sont calculés par l’application (mission 387)

- Nouvelle étape de **« Tout calculer »**, après l’ICD, et bouton
  **Calculer** dans l’onglet : radar Sentinel-1 (`nemetonsar`, depuis
  2019, masque BD Forêt), puis croisement avec les essences, les feux
  EFFIS et le dépérissement
  ([`alphaearthnemeton::aef_event_map()`](https://rdrr.io/pkg/alphaearthnemeton/man/aef_event_map.html),
  sans SUFOSAT). Arrêt possible ; chaque source absente ou en échec est
  dite, avec ce que cela change. / “Events” are now computed by the app
  (“Run everything” step and button).
- L’ICD dont les coupes ont été retirées avec SUFOSAT n’entre pas dans
  la carte (dit à l’écran). Sans ICD, « rien signalé » se lit « Coupe et
  feu : rien signalé ; dépérissement non suivi » (légende, clic,
  tableau, archive). Sources et licences affichées sous la carte et
  jointes à l’archive (`ATTRIBUTIONS.txt`). Un calcul déjà en cours sur
  le projet (autre onglet, page rechargée) n’est plus relancé
  par-dessus. / An ICD filtered with SUFOSAT is left out; attributions
  are shown and shipped.
- `nemetonsar` (\>= 2026.12.2) et `alphaearthnemeton` (\>= 2026.12.1) en
  `Suggests` : sans eux, l’étape est sautée avec sa raison. Le modèle
  des essences n’est pas encore diffusé : sans lui, l’étape est sautée
  aussi.

#### Changements cassants

- L’**import** d’une carte des événements (`.tif`, `.gpkg`, `.csv`) est
  retiré. Une carte déjà importée reste affichée jusqu’au premier calcul
  réussi ; le téléchargement pour QGIS reste.

- Événements : un calcul ne libère que son propre verrou ; les jetons en
  JSON et les identifiants d’URL sont masqués au journal.

### Groupe « Peuplement » du sous-onglet Station (mission 382)

- Les UGF dont un contour se croise sont lues (réparées en Lambert 93)
  au lieu d’afficher « pas encore d’UGF » ; une lecture qui échoue est
  désormais dite. / Self-intersecting management units are read; read
  errors are reported.
- Atlas : les sous-onglets sont dans l’ordre Sélection, Station,
  Synthèse.
- Un livrable actif **par producteur** : importer typopeuplement
  n’écarte plus celui de sylvostation ; l’effet de la gestion lit
  toujours le groupe « Station ». / One active deliverable per producer.
- Sélecteur en deux groupes ; « Peuplement » : hauteur potentielle, son
  incertitude (m), types de peuplement. Mentions, péremption et moyennes
  suivent la couche affichée. / New **Stand** layer group.
- `accord_cle` à `null` : « Accord de clé : sans objet » et la raison.
  L’**import** d’un tel contrat demande un nemeton postérieur à la
  v2026.12.27, et l’app le dit si le nemeton installé est trop ancien.
  Aide d’import par producteur ; bandeau de péremption propre au
  peuplement.
- Aucune première lecture tant que les sous-onglets Station et
  Événements sont cachés (les couches de Station sont relues une fois si
  le livrable change) ; des UGF créées après l’ouverture sont prises en
  compte ; légende CarHab avec le nom des habitats ; noms de bandes
  traduits.

### Sous-onglet « Station » dans Atlas (mission 380)

- Nouveau sous-onglet **Atlas \> Station** : import du livrable,
  recalcul, CarHab, choix d’une couche à la fois (types de station,
  gradients hydrique et bioclimatique, incertitude, CarHab), valeur au
  clic avec l’UGF, mentions du livrable et moyennes par UGF. / New
  **Atlas \> Station** sub-tab gathering the site deliverable, CarHab
  and the site map.
- Le bloc de station d’« Informations du projet » et le bouton CarHab de
  la carte cadastrale sont retirés. Aucun résultat de calcul ne change.

#### Changements cassants

- La carte des types de station se lit et s’écrit sous
  `type_station.tif`, sans repli sur `types.tif` : un livrable ou un
  projet qui ne porte que `types.tif` reçoit un message, le reste
  s’importe. / Station types are now read from `type_station.tif` only.

#### Onglet « Événements »

- La surface « non couverte » dit qu’elle compte aussi le hors forêt ;
  son seuil d’alerte suit la surface (0,02 %, plancher 0,05 ha) ;
  l’affichage n’est réduit qu’au-delà de 4 millions de pixels ; la carte
  n’est plus recadrée quand le projet est réaffecté sans changement.

### reGénération : badge de canopée (mission 368)

- Le badge et son infobulle nomment la source de la hauteur prédite
  (SPOT ou FORMSpoT, sinon « un modèle ») au lieu de « CHM ML
  (Open-Canopy) ». Le badge SPOT ou FORMSpoT demande un nemeton qui
  signale ces hauteurs comme prédites (version suivant 2026.12.27).
  *English: the canopy badge now names the actual predicted-height
  source.*

### Desserte : tronçons « Indéterminé » (mission 368)

- Avec foretaccess 2.6.4, les tronçons en aval d’une parcelle sans
  volume ne sont pas classés. Le tableau du typage les montre sur une
  ligne « Indéterminé » (longueur, tiret dans « Part ») ; les parts
  primaire, secondaire et tertiaire portent sur la seule longueur
  classée, et une note le dit. La carte les trace en gris, avec une
  légende affichée tant que la couche « Réseau typé » est allumée. Sans
  tronçon indéterminé, rien ne change.
- Plancher `foretaccess (>= 2.6.4)`.
- *English: segments whose parcel volume is missing now show as
  “Undetermined” (length, dash for the share; grey on the map); shares
  are computed on the classified length only. Requires foretaccess \>=
  2.6.4.*

### Suivi sanitaire : onglet « Événements » (mission 362)

- Nouvel onglet après « ICD » : import dans `<projet>/data/evenements/`
  d’une carte des événements déjà calculée par `alphaearthnemeton`
  (`evenements.tif` obligatoire, `evenements.gpkg` et `zones_radar.csv`
  facultatifs), sans aucun calcul ni nouvelle dépendance. Refus sans
  rien écrire (couche ou métadonnées manquantes, carte hors des UGF) ;
  remplacement après confirmation.
- Carte « Événements » ou « Essences » (OSM ou satellite, contour des
  UGF), lecture d’un point au clic, surfaces en hectares dans les UGF
  par essence et par événement, téléchargement des fichiers importés. «
  Coupe probable » et « à vérifier » restent à part des coupes rases ;
  la mention SUFOSAT (CC BY-NC 4.0) s’affiche si `zones_radar.csv` le
  cite.
- Seules les cartes en Lambert-93 sont acceptées. L’écran dit la surface
  des UGF que la carte ne couvre pas, la source inconnue des coupes
  rases sans `zones_radar.csv`, et la réduction d’affichage d’une grande
  carte (surfaces et clic inchangés). Libellés du fichier échappés.

### Âge du LiDAR et coupes depuis la mesure (mission 365)

- La date de fin du vol LiDAR (la plus ancienne des dalles) est lue
  avant tout téléchargement et gardée avec la carte. Vol de plus de 5
  ans : la carte de hauteur des indicateurs passe à SPOT ou FORMSpoT ;
  le LiDAR ne la porte que s’ils échouent, avec son âge. Les produits
  LiDAR (MNH, MNT, lasR en repli) restent acquis pour le MNT, les
  houppiers et la régénération, avec « houppiers mesurés en MM/AAAA »
  dans la Synthèse et au lot Marculus. Date absente : « date du vol
  inconnue », le LiDAR reste premier.
- Date de vol absente ou IGN muet : la dernière date connue du projet
  sert (badge, coupes, ordre des sources) ; l’âge des houppiers ne
  s’affiche que s’ils viennent du LiDAR HD ou de lasR. IGN muet sans
  date connue, LiDAR premier, avis « âge du vol non vérifié » et étape
  non dite « à jour ».
- Une UGF coupée après la mesure (vol, image SPOT, ou 1er juin de
  l’année FORMSpoT) est signalée « coupée depuis la mesure, hauteur à
  revoir » sur la fiche et dans les tableaux, à partir de la plus petite
  de 1 000 m² et 25 % de l’UGF. La hauteur n’est pas modifiée. Coupes
  désactivées, illisibles, hors de leur emprise ou non vérifiées : c’est
  écrit.
- Projet existant : rien n’est relancé ; la date du vol est relue à
  l’ouverture (trois réessais si l’IGN ne répond pas).
- Suites de la mission 364 : carte SPOT en cache réutilisée si la clé
  THEIA est refusée ou Python absent ; avertissement « lancez le calcul
  complet » ; A3, A4 et W4 ne rendent plus un calcul « partiel » ; le
  message de panne ne promet des hauteurs conservées que s’il y en avait
  ; un recalcul forcé partiel garde les autres colonnes.

### Hauteur des arbres sans LiDAR HD : SPOT ou FORMSpoT (mission 364)

#### Changements cassants

- L’ortho IGN n’est plus jamais utilisée pour la hauteur. Les cartes du
  dossier `cache/layers/opencanopy/` ne sont plus lues (elles restent
  sur le disque) ; un projet calculé avec elles affiche « hauteur
  calculée avec une ancienne méthode, à recalculer », sans rien
  relancer.

#### Ajouté et corrigé

- Après le LiDAR HD et lasR : SPOT (`opencanopy` \>= 1.1.0) si son image
  est plus récente que la dernière année de FORMSpoT, sinon FORMSpoT,
  avec repli de l’un sur l’autre ; sans aucune source, pas de hauteur et
  un message qui dit quoi faire.
- FORMSpoT demande la dernière année publiée au catalogue (2024 s’il est
  muet) au lieu de l’année passée, qui rendait une erreur 404.
- Nouvelle carte dans `cache/layers/chm_spot/` avec sa fiche (image,
  date, modèle, version).
- Source et année à côté du badge, infobulle sur les limites,
  attributions dans la Synthèse et le rapport.

## nemetonshiny 2026.12.8 (2026-12-24)

Résumé : « Tout calculer » devient le seul point d’entrée du calcul ; la
Synthèse gagne l’onglet « Rendement et plan d’actions » et le prix ONF
suit le diamètre de chaque UGF ; import d’un livrable de station, avec
péremption et relance ; « Valeur & risque » : temps de rotation par
bloc, aléas enchaînés, croissance libre ; retour de martelage Marculus
au format 10 ; ICD : option « normale des voisins » (éteinte par défaut)
et avertissement « mois incomplet ». Aucun changement cassant signalé.
Plancher : `nemeton (>= 2026.12.26)` ; les deux nouveautés de l’ICD
demandent `nemeton` 2026.12.27.

- **Suivi sanitaire, ICD : compléter la normale avec les pixels
  voisins** (brief du cœur, spec 071, complément du 2026-12-23). Une
  case à cocher sous « Calculer l’ICD », **éteinte par défaut** et
  enregistrée sur le projet : un pixel qui a moins de 4 années de
  référence prend alors la normale d’au moins 20 pixels de la même
  essence à moins de 300 m (règle hors note de méthode, l’écran le dit,
  et précise que l’option est le plus souvent sans effet dès 4 années
  d’images). Sur la carte, un contour violet et un compte montrent ces
  pixels ; au clic, l’en-tête dit « normale tirée des pixels voisins ».
  Un bandeau demande de relancer le calcul si l’option a changé depuis ;
  « Tout calculer » lit la même option (la clé d’étape ne change que si
  elle est allumée). Nouvel avertissement pour un mois incomplet
  (`icd:composite_incomplet`), refait au prochain calcul. La case
  n’apparaît qu’avec un cœur qui connaît `repli_voisins` (release après
  2026.12.26) ; sinon rien ne change. Non branché : l’argument `coupes`
  du cœur, l’app n’ayant pas de couche de coupes datées.

- **Retour de martelage Marculus au format 10 et tarif NEMETON**
  (mission 336, brief marculus du 2026-12-19). (1) Le CSV `FormatCsv;10`
  et le `.marsync` sont lus avec `VersionNemeton`, `EssenceNemeton`,
  `NiveauRepliNemeton`, `Motif` et `AlerteNemeton` (par leur nom),
  gardés dans `data/marculus_tiges.json`. (2) **Vide ≠ 0** : une tige
  sans volume sort des totaux ; la synthèse, le Kanban et les lots
  disent « sur N tiges sur M » ; une tige refusée ne compte ni dans le
  volume ni dans les tiges de son lot ; un `AffouageLotM3` vide n’est
  jamais remplacé par le volume tige en NEMETON ; quand aucune tige n’a
  de volume, le total « 0 » écrit par le téléphone n’est pas repris (un
  ancien volume de martelage est retiré). (3) Tarif `NEMETON` libellé
  FR/EN ; un tarif inconnu est affiché brut, avec un avertissement à
  l’import. (4) Mention « valeurs provisoires » tant que la version
  contient `provisoire`. Formats 2 à 9 inchangés, sauf : une case sans
  aucun volume reste vide (plus de « 0,00 »), et « sur N tiges sur M »
  s’affiche aussi pour des tiges EMERGE sans hauteur.

- **reGénération : la fenêtre d’années E-OBS suit la donnée.** Elle se
  terminait à l’année courante moins un ; elle se termine désormais à
  `min(année courante - 1, nemeton::eobs_last_complete_year(version, mois))`,
  avec la version et les mois de la réduction estivale (34.0e, 6:8,
  défauts du cœur que l’app ne surcharge pas). Au 1er janvier 2027,
  l’app ne demandera plus 2026 à une version 34.0e qui s’arrête au
  2026-06-30. Si le cœur répond `NA`, on garde l’année courante moins
  un. Même borne pour la climatologie ombrothermique. Dans le contexte
  climatique, la fin de période n’est tronquée que pour la carte E-OBS ;
  le curseur, SAFRAN et CHELSA gardent l’année courante moins un
  (mission 047). Plancher `nemeton (>= 2026.11.41)` déjà couvert par le
  plancher actuel (reprise de la PR
  [\#323](https://github.com/pobsteta/nemetonshiny/issues/323), mission
  335).

- **Valeur & risque : encart « Votre parcelle et la croissance libre »**
  (mission 333). Pour chaque UGF inventoriée deux fois : variation du
  volume, croissance libre de la région forestière
  ([`nemeton::ecart_croissance_libre()`](https://pobsteta.github.io/nemeton/reference/ecart_croissance_libre.html)),
  écart, intervalle, niveau de la référence (SER, GRECO, France),
  campagnes et statut ; la référence est brute (borne haute) et c’est
  une comparaison, pas une preuve. Les prélèvements du sommier ne sont
  attribués à l’UGF que si le projet n’en a qu’une (ventes sur pied non
  exploitées retirées) ; sinon ils sont inconnus, jamais 0. « Effet de
  la gestion » renvoie à l’encart quand il y a trop peu d’unités. Exige
  `nemeton >= 2026.12.26`.

- **Valeur & risque, Scénarios : choisir « aléas enchaînés » à l’écran**
  (mission 329, suite de la 325). À côté du bouton de simulation : «
  Indépendants (défaut) / Aléas enchaînés » et, avec le scénario, un
  multiplicateur de sensibilité (2 à 10 ; vide = valeur du cœur, alors
  non transmise). Sans choix, l’appel à `simulation_rotation()` est
  inchangé. L’écran dit les limites rendues par le cœur, les deux
  nouvelles raisons en clair et que les paramètres sont provisoires. Les
  deux choix lancés avec la même graine sont comparés côte à côte
  (sinistres par histoire sur l’horizon fixe de la simulation, 100 ans,
  durée médiane, seuil de prudence, part au-delà de l’horizon). Cœur
  sans ce scénario : une phrase à la place du choix.

- **Valeur & risque, vue Risque : temps de rotation par bloc d’UGF**
  (mission 328). Sous la rotation par UGF, un tableau groupe les UGF par
  essence principale et type de peuplement (le type de gestion de l’UG)
  et donne le temps de rotation de chaque bloc (moyenne pondérée par la
  surface, fourchette, UGF comptées, surface couverte, statut et
  raisons), calculé par
  [`nemeton::temps_rotation_blocs()`](https://pobsteta.github.io/nemeton/reference/temps_rotation_blocs.html)
  à partir des résultats par UGF déjà obtenus. Type non renseigné : la
  physionomie CarHab majoritaire de l’UGF (cache du projet seulement,
  jamais de téléchargement), et le bloc le dit. Avec un cœur antérieur à
  2026.12.25, une phrase remplace le tableau.

- **Carte : couches `types.tif` et CarHab, en affichage seulement**
  (mission 326, ADR 0007 de nemetonplateforme, décisions 5 bis et 14 ;
  étude 309, voie B). (1) Deux couches qu’on allume ou éteint (masquées
  par défaut) dans le contrôle de couches de la carte : « types de
  station » (`types.tif` du livrable actif) et « habitats CarHab », avec
  leurs **mentions sous la carte** : pour `types.tif`, « Carte non
  validée », accord de clé (valeur et critère), « affichage seulement,
  jamais utilisé dans un calcul » ; pour CarHab, source, licence et
  millésime. `types.tif` absent (pas de livrable, pas de fichier,
  illisible) : la raison est dite, rien ne disparaît en silence. (2)
  **Légende des types** : l’import copie désormais `legende_types.csv`
  (id ; type, ex. `T1-H1-B1`, 19 classes) à côté de `types.tif`
  (facultatif) ; la légende lit ces libellés, et sans le fichier retombe
  sur les codes en le disant. (3) CarHab : WFS de la Géoplateforme IGN
  (`Carhab_habitat:habitats_carhab`), emprise des UGF du projet, **mis
  en cache dans le projet** (`station/affichage/carhab.geojson` +
  `carhab.json` : source, licence, emprise demandée, date de
  téléchargement) au bouton « Charger CarHab » ; le cache est refait si
  l’emprise a changé (à plus d’un mètre) ; à l’ouverture, cache seul,
  aucun réseau. Hors ligne ou service en panne : message. **Plafond de
  20 pages** (constante `CARHAB_PAGES_MAX`) : au-delà, « emprise trop
  grande pour l’affichage CarHab », rien d’écrit. Pagination protégée :
  une page sans identifiant nouveau l’arrête. Popup : `nom_physio`,
  `code_physio`, `cd_hab` ; couleur par grande physionomie (premier
  chiffre de `code_physio`) avec légende. (4) **Licence et millésime**
  (décision de l’orchestrateur, à confirmer par Pascal) : « Licence
  Ouverte (Etalab) » sans numéro de version tant qu’aucune source lue ne
  le donne ; millésime en deux parties : fiche de métadonnées du
  2025-06-01 (livrables départementaux de juin 2024, étude 309 ;
  millésime de la Côte-d’Or non vérifié) et « téléchargé le JJ/MM/AAAA
  (heure de Paris) ». (5) **Jamais covariable ni indicateur** : test de
  source sur `service_effet_gestion.R`, `service_compute.R`,
  `service_synthesis.R` (motif
  `types.tif|carhab|station/affichage|legende_types|…`).
  **Contre-épreuve** : une lecture de `carhab.geojson` injectée dans
  `service_effet_gestion.R` = 3 échecs, retirée = 0 ; mentions
  neutralisées = 2 échecs dans `test-mod_map.R` ; copie de la légende
  retirée à l’import = 3 échecs dans `test-service_station.R`. Les
  couches se rafraîchissent après un nouvel import
  (`app_state$station_maj`). Tests : `test-station_affichage.R`,
  `test-mod_map.R` (`testServer`), `test-service_station.R` (import avec
  et sans légende), WFS doublé par `fixtures/carhab_wfs.geojson`, aucun
  réseau.

- **Bouton « Recalculer la station » : relance du calcul de sylvostation
  depuis Informations du projet** (mission 317, ADR 0007 de
  nemetonplateforme, décisions 7/12, 9 et 13 ; suite des 313-315). (1)
  `sylvostation` passe en `Suggests` (+ `Remotes`), jamais en `Imports`
  ; sans le paquet, ou sans dossier de dépôt connu (option
  `nemetonshiny.sylvostation_depot` ou variable `SYLVOSTATION_DEPOT`,
  aucun chemin deviné), le bouton est grisé avec la raison (FR/EN) et
  l’import d’un livrable existant marche toujours. (2) Prérequis
  vérifiés par
  [`sylvostation::check_station_prereqs()`](https://pobsteta.github.io/sylvostation/reference/check_station_prereqs.html)
  : chaque manque (dépôt, script, configuration, `SYLVIGENESE_DIR`,
  `targets`) est dit en clair ; GRASS et réseau remontent en
  avertissements dans la confirmation. (3) Le calcul tourne dans un
  processus séparé
  ([`callr::r_bg`](https://callr.r-lib.org/reference/r_bg.html), R lancé
  sous `nice -n 15` par un petit script enveloppe) depuis le dépôt, avec
  [`sylvostation::run_station()`](https://pobsteta.github.io/sylvostation/reference/run_station.html)
  ; un seul calcul de station à la fois par projet, suivi dans
  `data/compute_job.json` (type `station`), journal dans
  `data/compute_station.log`. (4) Progression « cibles terminées /
  totales » par
  [`sylvostation::station_progress()`](https://pobsteta.github.io/sylvostation/reference/station_progress.html),
  journal visible ; l’annulation arrête seulement le processus lancé,
  par son identifiant. (5) Jamais automatique : seul le bouton, après
  une fenêtre de confirmation qui dit que le calcul est long (Marsannay
  : 61 dalles) et que la machine sera occupée. (6) À la fin, import par
  `importer_livrable_station()` (contrat validé, copie découpée,
  `synth_` refusés, moyennes par UGF, ancien rangé dans `anciens/`) ;
  échec du calcul ou de l’import : message clair, livrable actif intact.
  La ligne d’aide du bandeau de péremption renvoie au bouton. **Reprise
  1** : (a) jamais de signal sur un numéro de processus lu dans
  `compute_job.json` (il peut désigner un autre processus après
  redémarrage) : seul l’objet `callr` vivant de la session est arrêté ;
  un travail de station d’une session précédente est classé « perdu » et
  ne bloque pas un nouveau calcul. (b) Configuration et magasin par
  projet (`station/relance.json`), choisis dans la fenêtre de
  confirmation parmi les `config*.yml` du dépôt ; la confirmation montre
  dépôt, configuration, SER, magasin, durée et « fermer l’application
  arrête le calcul » ; refus si la SER de la configuration diffère de
  celle du livrable actif ; variable `SYLVOSTATION_CONFIG`. (c) La
  relève de fin ne tourne que pendant un calcul de station ; test
  `testServer` du bouton grisé ; `annuler_calcul` MCP dit la vérité pour
  un travail de station et `calcule_le` l’ignore ; hors Linux/macOS le
  bouton est grisé. Tests : `test-service_station_relance.R` (doublures
  de [`callr::r_bg`](https://callr.r-lib.org/reference/r_bg.html) et de
  sylvostation ; 4 mutations testées, 1 à 6 échecs chacune).

- **Livrable de station périmé : bandeau avec la raison, comparaison
  avec l’ancien** (mission 315, ADR 0007 de nemetonplateforme, décision
  9). (1) À l’import, l’empreinte de la géométrie de chaque UGF est
  gardée (`station/<producteur>/empreinte_ugf.json`) ;
  `station_peremption()` dit si le livrable est périmé : géométrie d’UGF
  changée depuis l’import, UGF hors de l’emprise de découpage,
  couverture d’une UGF sous 50 %, commit du producteur différent d’un
  livrable plus récent **connu**. L’application ne peut pas connaître la
  dernière version du producteur sans le lancer : sans `commit_connu`,
  le bandeau le dit et ne compare que les UGF et la couverture. (2)
  `station_bandeau()` (FR/EN) liste chaque raison avec le nombre d’UGF,
  dit que « la comparaison utilise un livrable périmé » et que les
  résultats restent utilisables, et annonce « recalculer la station » en
  texte d’aide, **sans bouton** ni calcul (mission 317). Affiché dans
  Informations du projet ; `station_bandeau_projet(project_id, i18n)`
  est la porte unique pour Effet de la gestion (mission 314). (3)
  `comparer_livrables_station()` : tableau par UGF (moyenne
  `hydric`/`bioclim` actif contre le plus récent des `anciens/`, écart,
  couverture) ; deux livrables ne sont jamais mêlés. **Cartes de la
  relecture 313** : la nouvelle copie est écrite, revalidée et moyennée
  dans un dossier de travail **avant** de ranger l’actif dans `anciens/`
  (un échec simulé laisse l’actif intact) ; `lire_livrable_station()`
  relit le producteur présent sous `station/` (plus figé sur
  `sylvostation`) ; mention « `trophic` n’est pas une covariable » ;
  bloc d’import remplacé par sa raison sans projet chargé ; dates avec
  fractions de seconde lues (le schéma du cœur, lui, n’en accepte pas :
  un contrat avec fraction reste refusé à l’import) ; motif de date du
  test resserré. **Choix** (délégation du 2026-11-18) : une UGF ajoutée
  depuis l’import compte comme « géométrie modifiée » ; la plus récente
  des `anciens/` sert de comparaison. **Contre-épreuve** : empreinte des
  UGF ignorée = 6 échecs dans `test-service_station.R`, avec = 0. Aucun
  changement de calcul ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.
  **Reprise 1** : (1) le même bandeau s’affiche dans Effet de la gestion
  (`station_bandeau_projet()`, sortie `bandeau_station`) ; (2) UNE seule
  règle de choix du livrable actif (`.station_producteur_actif()`,
  partagée par `lire_livrable_station()` et `livrable_station_actif()`)
  : jamais un dossier commençant par un point (`.import_<producteur>`
  d’un import interrompu) ni `anciens/` ; (3) livrable importé sans
  `empreinte_ugf.json` : ligne « Empreinte des UGF absente (import
  antérieur)… » ; (4) la version du producteur « ne peut pas être connue
  sans le lancer » est dite aussi dans les mentions d’un livrable à jour
  ; (5) décisions : une UGF déjà sous 50 % à l’import est « exclue »,
  pas une péremption ; la couverture (c) ne joue que pour une UGF
  modifiée ou ajoutée dont la couverture recalculée passe sous 50 % ;
  une UGF ajoutée depuis l’import est une raison distincte ; (6) accords
  singulier/pluriel, tri des anciens par date (« -10 » après « -9 »),
  test du bloc d’import sans projet. **Contre-épreuve** : règle du point
  retirée = 3 échecs.

- **Effet de la gestion : `hydric` et `bioclim` du livrable de station
  en covariables d’ajustement** (mission 314, ADR 0007 de
  nemetonplateforme ; suite de la 313). (1) Avec un livrable importé,
  les moyennes par UGF de `station/<producteur>/moyennes_ugf.csv`
  (`livrable_station_actif()`) fournissent `hydric` et `bioclim` à
  `effet_gestion_unites()` ; liste blanche stricte : `trophic`, une
  bande `utilisable_covariable = FALSE` (dont `avant_traitement: non`),
  `types.tif` et CarHab ne passent jamais. Elles subissent les mêmes
  écarts que les autres (constante, peu renseignée), raison dite. (2)
  **Plafond d’ajout** (décision de l’orchestrateur du 2026-12-21, à
  présenter au bilan) : il ne RETIRE JAMAIS une covariable retenue sans
  livrable (`P2`, `altitude`, `pente`, `ser` restent comme avant, **dans
  le même ordre** envoyé au cœur, `hydric`/`bioclim` en fin) ; il limite
  seulement l’AJOUT de `hydric` puis `bioclim`, tant que le total retenu
  reste \< `min(3, floor(n_UGF_comparées / 15))` (constantes `EG_COV_*`)
  ; les non ajoutées sont dites « au-delà du nombre permis » et un
  bandeau propre dit « Comparaison non ajustée sur la station : trop peu
  d’UGF comparées… » (jamais « station homogène »). **Conséquence** : 24
  UGF sans autre covariable = `hydric` seule ; 12 UGF avec `altitude` =
  `altitude` seule. Sans livrable, comportement inchangé, ordre
  compris. (3) **UGF sans valeur de station** (couverture \< 50 %, `NA`)
  : le cœur les retire de toute la comparaison ; l’écran dit « N UGF
  sans valeur de station : exclues de la comparaison ajustée ». Si ce
  retrait faisait passer un groupe de 10 UGF ou plus sous 10 (minimum du
  cœur), `hydric`/`bioclim` sont écartées (raison dite, bandeau « des
  UGF sans valeur de station feraient tomber un groupe sous 10 UGF »)
  plutôt que de perdre la comparaison. (4) Mention : « Ajusté sur la
  station : hydric, bioclim (carte sylvostation, SER C20, non validée,
  part extrapolée 29,6 %). » (FR/EN) ; **ajustement seulement**, aucune
  carte ni valeur de gradient affichée. Un seul livrable par analyse
  (l’actif, le plus récent s’il y en a plusieurs) ; une UGF hors emprise
  reste `NA`, jamais complétée par un autre livrable. **Essai** sur
  Marsannay (24 UGF, livrable C20, lecture seule) : `hydric` et
  `bioclim` renseignées pour les 24, aucune exclue ; les UGF n’ont pas
  de type de gestion déclaré, donc l’écran montre le message de saisie
  (« au moins deux types ») et ne lance aucun calcul. **Contre-épreuve**
  : `test-effet_gestion_station_mission314.R` ; ordre de priorité à la
  place de l’ancien ordre = 2 échecs, plafond d’ajout retiré = 13,
  bandeau « homogène » rétabli = 4 ; un test `testServer` couvre le
  branchement `livrable_station_actif()`. Le texte « Aucune donnée de
  station (P2, altitude, pente ou SER) » n’a pas été retouché. Aucun
  changement de format ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`
  (rien dans le pipeline « Tout calculer »).

- **Import d’un livrable de station (carte GeoTIFF + contrat), copie
  découpée et moyenne par UGF** (mission 313, ADR 0007 de
  nemetonplateforme ; cœur 2026.12.23, plancher
  `nemeton (>= 2026.12.23)`). (1) Dans « Informations du projet » (là où
  sont les données et le dossier du projet), on choisit
  `station-gradients.json` + `gradients.tif` (+ `incertitude.tif`,
  `types.tif`) ;
  [`nemeton::valider_station_gradients()`](https://pobsteta.github.io/nemeton/reference/valider_station_gradients.html)
  valide, les erreurs du cœur sont traduites FR/EN (version inconnue,
  champ manquant, grille, bande…), les fichiers `synth_` sont
  refusés. (2) Copie (jamais un lien) dans `station/<producteur>/`,
  découpée à l’emprise des UGF + 300 m (calée sur la grille, bornée au
  raster) ; le contrat copié porte `origine.emprise_calcul` /
  `origine.emprise_decoupage`, emprise et grille mises à jour, et est
  revalidé par le cœur ; `masque.empreinte` (empreinte du masque
  forestier du producteur) est gardée telle quelle. (3)
  [`nemeton::moyenne_station_ugf()`](https://pobsteta.github.io/nemeton/reference/moyenne_station_ugf.html)
  (couverture minimale 50 %) ; `station/<producteur>/moyennes_ugf.csv`
  (CSV, format ouvert, lisible sans R) : moyenne, couverture, part
  extrapolée, `utilisable_covariable`, `exclue`. `trophic` n’est jamais
  covariable ; `avant_traitement: non` non plus. (4) Mentions à l’écran
  : producteur, SER, date (heure de Paris), « Carte non validée »,
  accord de clé, part extrapolée, UGF exclues et leur liste. (5) Un
  réimport range l’ancien livrable dans
  `station/<producteur>/anciens/<date du calcul>/`. **Choix** : la part
  extrapolée du contrat est globale (pas par UGF) ; elle est répétée sur
  chaque ligne. Aucun calcul automatique, rien n’est encore utilisé
  comme covariable (mission 314). **Contre-épreuve** :
  `test-service_station.R` (52 assertions) ; sans tampon, l’emprise
  attendue (845600) devient 845900. Aucun changement de format de projet
  existant ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **Valeur & risque : plus de nom de colonne ni de numéro de lot à
  l’écran** (mission 321, reprise 1). (1) « Net de… » ne dit plus « tant
  que le lot 3 n’est pas là » (faux, le lot 3 est livré) ; deux textes
  selon les comptes du cœur : avec fichier de sinistres complet
  (`comptes_actifs$pertes_catastrophiques` chiffré), « Net de la
  mortalité naturelle constatée entre les deux inventaires ; les pertes
  des sinistres exceptionnels déclarés n’en sont pas retirées, elles
  sont comptées à part (pertes catastrophiques) » ; sans, « … et des
  pertes des sinistres exceptionnels, qui ne peuvent pas en être
  séparées sans fichier de sinistres » (clé
  `vr_prod_net_de_sans_sin`). (2) Info-bulle de δ : « le gain en valeur
  de l’indicateur P4 ». (3) « Vc t1 » retiré. (4) Vues Risque et
  Scénarios : `data/field_data.gpkg`, `d_obs`, `λ_obs`,
  `ifn_lecture_echec`, `vr_risque_parametres.yml`, `m_fond`, `k_climat`
  réécrits ; le texte du mode p4 (ℓ) garde « mode p4 ».
  **Contre-épreuve** : `test-valeur_risque_jargon_mission321.R` parcourt
  les 1194 chaînes `vr_*`/`valeur_risque_*`/`eg_*` : 24 chaînes (12
  clés) signalées sur main, 0 sur la branche ; le choix du texte « net
  de » est testé sur les trois cas (sinistres complets, sans fichier,
  NA). Aucun changement de calcul ni de format ; pas d’incrément de
  `ETAPE_VERSION_LOGIQUE`.

- **P4 : le Dg par UGF tient compte du poids des placettes** (mission
  301b, suite de la 301 ; décision de Pascal du 2026-12-20). (1)
  `.p4_poids_hectare` multiplie le poids à l’hectare de chaque groupe
  par la colonne `poids` de `inventaire_depuis_projet()` (poids
  statistique de la placette, inventaire stratifié) ; `poids` absent, NA
  ou ≤ 0 vaut 1 (placettes égales). Poids égaux : résultat inchangé
  (45,39 sur le cas de la 301). (2) Le libellé du mode plein dit «
  inventaire en plein » (le Dg par tige y est exact), et non plus «
  surface de placette inconnue ». (3) Sous le tableau des prix par UGF,
  une phrase indique combien d’UGF gardent leur prix enregistré,
  indépendant du diamètre. (4) Codes d’essence : le cœur rend déjà des
  codes P4 à quatre lettres, conservés tels quels ; un nom français
  n’est traduit que s’il n’a qu’un code (`chene` en a deux, QURO et QUPE
  : il n’est plus deviné au « premier trouvé », l’essence est alors
  laissée hors du Dg par essence et l’UGF garde son Dg). Reprise 1 :
  phrase des UGF à prix fixe au singulier/pluriel ; le compte ne porte
  que sur les UGF qui ont une essence (`.p4_n_ugf_prix_fixe`) ; test
  d’un groupe à diamètres différents sur le vrai retour du cœur.

- **Effet de la gestion : sans donnée de station, `sans_variation`,
  liste unique** (mission 303b ; cœur 2026.12.22, plancher
  `nemeton (>= 2026.12.22)`). (1) Sans aucune donnée de station, la
  comparaison non ajustée s’affiche sous un bandeau prudent distinct de
  celui de la station homogène (`sans_covariable` n’est plus une erreur,
  clé `eg_no_covar` retirée). (2) Statut `sans_variation` : effet
  affiché, sans intervalle ni « NA », quelle que soit la voie (prêt pour
  la 303c). (3) La liste des variables écartées n’est montrée qu’une
  fois (bandeau OU ligne). **Contre-épreuve** : correctifs retirés
  (liste unique, bandeau sans station, statut `sans_variation`,
  détection sans station) = 8 échecs dans `test-effet_gestion.R`
  (mesurés, sur les 3 tests de la mission), avec = 0. Aucun changement
  de calcul ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **La vue Risque dit « IFN chargé » et demande confirmation avant de
  recharger** (mission 308b, temps 2 de la 308 ; cœur 2026.12.22). (1)
  `service_ifn_charger()` garde dans le cache du projet la campagne, le
  millésime et la date de l’archive lus sur les attributs `ifn_campagne`
  / `ifn_millesime` / `ifn_date` du cœur, plus la date du chargement
  ([`Sys.time()`](https://rdrr.io/r/base/Sys.time.html)), notée à
  part. (2) Près du bouton : « IFN chargé : archive du JJ/MM/AAAA,
  campagne AAAA (mis en cache dans le projet le JJ/MM/AAAA HH:MM, heure
  de Paris). » (FR/EN) ; un cache d’une autre version du cœur garde le
  message « périmé » existant ; un cache d’avant ces champs dit « date
  et campagne inconnues ». (3) Un clic sur « Charger l’IFN » avec un IFN
  déjà chargé ouvre « Recharger l’IFN ? » ; sans cache, le chargement
  part comme avant. **Contre-épreuve** : confirmation retirée = 2
  échecs, fuseau de Paris remplacé par UTC = 4 échecs dans
  `test-valeur_risque_ifn_mission308b.R` ; avec = 0. **Mesuré** sur
  l’archive déjà en cache (export 2005-2025, 71 Mo) : la table ARBRE
  mémoïsée par le cœur pèse environ **1,05 Go** (2,5 M de lignes),
  première lecture 121 s, pic R mesuré 4,5 Go ; elle reste en mémoire
  toute la session. `hors_ligne` n’est pas exposé par le cœur (attribut
  du seul zip, perdu avant les résultats) : non affiché, à demander au
  cœur. Aucun téléchargement dans les tests. Aucun changement de format
  ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **P4 : la catégorie de prix ONF suit le Dg de l’essence de l’UGF,
  pondéré à l’hectare** (mission 301, suite de la 296 ; cœur 2026.12.22,
  mission 304). (1) Le Dg vient de `dg_mesure_cm` que
  `inventaire_depuis_projet()` rend désormais (Dg quadratique des tiges
  mesurées de chaque groupe placette × essence × classe ; en mode
  échantillon `diametre_cm` est vide, c’est le chemin réel) ; chaque
  groupe pèse `nb_tiges × 10 000 / surface_placette_m2` et Dg = √(Σ
  w·dg² / Σ w), exact puisque dg est déjà quadratique par groupe. En
  mode plein la surface de placette est vide : poids par tige, et la
  source le dit (« Dg par tige »). (2) P4 du cœur prend **un seul prix
  par UGF**, celui de l’essence de l’UGF (`species`) : la catégorie ONF
  appliquée est celle du Dg de **cette** essence dans l’UGF (de gros
  chênes et de petits hêtres d’une même UGF n’ont donc pas le même Dg).
  Sous 10 tiges mesurées de cette essence dans l’UGF
  (`P4_SEUIL_TIGES_ESSENCE`), repli sur le Dg de l’UGF toutes essences,
  source dite. (3) Le tableau « Diamètre et catégorie de prix par UGF
  (essence qui fixe le prix) » de la fenêtre des prix montre une ligne
  par UGF, avec l’essence qui fixe son prix P4, son Dg, la source
  (FR/EN, sans code brut) et la catégorie ONF ; les autres essences de
  l’UGF sont retirées du tableau (P4 ne les prend pas en compte pour le
  prix). Sans inventaire : « toutes grosseurs », inchangé. Limite :
  placettes à rayon variable (relascope) non gérées, le cœur n’expose
  pas de facteur. Tests sur le retour du vrai
  `inventaire_depuis_projet()` (mini-projet factice) ; contre-épreuve :
  le Dg à l’hectare (45,4 cm) diffère du Dg par tige (37,8 cm).
  `DESCRIPTION` : `nemeton (>= 2026.12.22)`. Aucun changement de format
  ; pas d’incrément de `ETAPE_VERSION_LOGIQUE` (P4 n’est pas une étape
  du pipeline).

- **Rendement net visible ; plan par IA : diagnostic conservé, cause à
  établir au prochain essai** (mission 306). (1) Onglet « Rendement et
  plan d’actions » : cartes du rendement et du plan en `fill = FALSE` +
  `flex-shrink-0`, car le conteneur `page_navbar(fillable = TRUE)`
  écrasait la carte du rendement (mesure par le test e2e
  `test-p4_layout-e2e.R`, vraie
  `mod_synthesis_ui`/`mod_synthesis_server`, fenêtre 1000 x 450 : carte
  du rendement 574 px avant et après le clic avec le correctif ; avec
  l’ancien code 138 px avant et 55 px après ; sans le correctif le test
  échoue). (2) « UGF sans réponse » : le plan réel de Marsannay avait 46
  rejets `ugf_manquante` et aucun autre, c’est-à-dire une réponse dont
  l’objet extrait était `{"actions": []}`. **La cause n’est pas
  établie** : le prompt ne contient aucun objet `{"actions": []}` (un
  écho est exclu) ; la piste principale est que l’IA rend une liste
  vide, à confirmer par le diagnostic conservé ci-dessous ; l’extraction
  qui aurait pris un objet vide avant le vrai est aussi corrigée.
  Changements : (a) `.p4_plan_extraire_json()` choisit désormais, parmi
  les objets lisibles de la réponse (blocs
  \`\``et texte libre), le premier de forme`{“actions”:
  \[…\]}`qui porte des actions (test avec un exemple vide AVANT le vrai : l'ancien extracteur échoue, le nouveau réussit) ; (b) une réponse sans aucune action donne un seul motif`reponse_sans_action`(« l'IA a répondu sans aucune action : relancer la rédaction ») ; (c) quand une réponse est rejetée, le plan enregistré porte un champ`diagnostic`: réponse brute de l'IA (tronquée à 20 000 caractères), sa longueur, le fournisseur/modèle et le nombre d'UGF envoyées, jamais la clé d'API ; au prochain essai sur Marsannay,`data/plan_p4.json`dira ce que l'IA a rendu. Aucun changement de calcul ; pas d'incrément de`ETAPE_VERSION_LOGIQUE\`.

- **Un « i » explique « Ce que la gestion a produit sur ce massif »**
  (mission 305). Dans l’en-tête de la carte de la Synthèse, à côté du
  titre, une icône d’information (même motif que les commentaires) ouvre
  une explication en langage de gestionnaire : ce qui est comparé
  (moyenne des UGF d’un type de gestion déclaré contre le type de
  référence, par famille), comment (à station comparable, sinon
  comparaison non ajustée dite par le bandeau), comment lire (effet =
  différence de score avec la référence, positive = meilleur score ;
  intervalle à 90 % contenant 0 = pas de différence établie), limite
  (association, pas une preuve causale ; au moins 10 UGF par type). Clés
  `eg_aide` et `eg_aide_titre` (FR/EN). **Contre-épreuve** : popover
  retiré = 4 échecs dans `test-effet_gestion.R`, avec = 0 ; le seuil 10
  est vérifié contre `min_par_traitement` du cœur. Aucun changement de
  calcul ni de format ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **« Tout calculer » bloque la sélection des parcelles du lancement à
  la fin, et le dit** (mission 300, suite de la 298 ; décision de Pascal
  du 2026-12-20). Constat : seul `app_state$computation_running` (posé
  par l’étape « indicateurs », `R/mod_home.R:1076`) bloquait la carte
  (`R/mod_map.R`) ; les autres étapes ne bloquaient rien. Nouveau
  drapeau distinct `app_state$pipeline_running`, posé par `mod_pipeline`
  dans `.poser_etat()` (toute transition du run) : vrai dès le clic sur
  « Lancer », faux dès que le run est fini (succès, erreur, étape sautée
  ou décochée, annulation, projet changé). Dérivé de `rv$state`, propre
  à la session (NULL à un rechargement) : il ne reste jamais collé.
  `computation_running` n’est pas détourné (il pilote aussi la
  progression d’`mod_home`). La carte refuse le clic parcelle et « Tout
  désélectionner » si l’un OU l’autre drapeau est vrai
  (`.selection_bloquee()`), avec le message existant. Phrase dans la
  fenêtre, avant le bouton : « Pendant « Tout calculer », la sélection
  des parcelles est bloquée. » (EN « While “Run everything” is running,
  parcel selection is blocked. »), clé `pipeline_selection_warning`.
  **Contre-épreuve** : drapeau et garde retirés = 8 échecs (5 dans
  `test-mod_pipeline.R`, 3 dans `test-mod_map.R`) ; avec = 0. Aucun vrai
  calcul dans les tests. Aucun changement de calcul ni de format ; pas
  d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **N5 dit sa référence à l’écran** (mission 299b, temps 2 de la
  299). (1) La colonne `n5_reference` du cœur 2026.12.21 (`utilisateur`,
  `defaut`, `relative_foret_ancienne`, `relative_massif`) n’était pas
  conservée : elle l’est désormais, en colonne annexe `.n5_reference` de
  `indicators.parquet` (même mécanisme que T2/B4), relue avec le
  projet. (2) Famille Naturalité, sous la carte de N5 : « Référence
  relative au massif : les 15 UGF au plus fort N1 en forêt ancienne »
  (`relative_foret_ancienne`) ou « … au plus fort N1 du projet »
  (`relative_massif`), suivi de « Note non comparable d’un projet à
  l’autre » (FR/EN, clés `n5_reference_*`) ; rien pour `defaut` /
  `utilisateur`. Le 15 est lu dans le défaut de `min_reference` du cœur
  (repli 15). (3) Statut `skipped_reference_too_small` : « Moins de 15
  UGF couvertes par l’embedding : la référence est trop petite… ».
  `DESCRIPTION` : `nemeton (>= 2026.12.21)`. **Contre-épreuve** :
  colonne retirée du mécanisme annexe = 2 échecs dans
  `test-service_aef.R`, avec = 0. Un projet déjà calculé n’a pas
  `.n5_reference` : pas de mention tant que N5 n’est pas recalculé («
  Tout calculer » › « Forcer » sur Indicateurs). Aucun changement de
  calcul ni de format ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.
  **Reprise 1** : tests par le vrai chemin (`save_indicators()` ›
  `load_indicators()`, `testServer` de la famille N ; appel de la
  bannière retiré = 2 échecs) ; le 15 du statut
  `skipped_reference_too_small` reste écrit dans la clé.

- **N5 « référence inutilisable » traduit ; « Sonder les indicateurs »
  dit ses erreurs en français** (mission 293b, suite de la 293). (1)
  Nouvelle clé `n5_skipped_reference_unusable` (FR/EN) pour le statut du
  cœur 2026.12.20 : « La couche « forêt ancienne » est inutilisable sur
  cette emprise (géométrie invalide) : N5 n’a pas pu être calculé. » (2)
  Une erreur du cœur dans les sondes ne s’affiche plus en anglais brut :
  « Sonder les indicateurs a échoué : Validation croisée spatiale
  impossible : … » quand l’erreur porte sur les blocs (reconnue par le
  motif stable « spatial cross-validation is impossible », le cœur ne
  posant pas de classe), sinon « … cause inattendue du calcul (le détail
  est au journal de l’application) ». Le texte brut du cœur va au
  journal (`cli`). **Contre-épreuve** : avec l’affichage brut rétabli, 8
  lignes d’échec dans `test-sondes_embedding.R` ; avec le correctif, 0.
  `DESCRIPTION` : `nemeton (>= 2026.12.20)`. Aucun changement de calcul
  ni de format ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **Effet de la gestion : station homogène = comparaison non ajustée
  affichée** (mission 291b, temps 2 de la 291). Quand aucune covariable
  de station ne varie (Marsannay), l’app ne s’arrête plus : elle appelle
  `nemeton::effet_gestion(covariables = character(0))` (cœur 2026.12.19)
  et affiche, **au-dessus et en gras**, « Comparaison non ajustée :
  station homogène selon les données disponibles (variables écartées :
  …). Une différence peut venir d’autre chose que la gestion. » (FR/EN).
  La colonne d’effet devient « Différence de moyennes (Welch, IC 90 %)
  », la mention de bas de tableau dit « différence brute, non ajustée »
  ; la part de support (NA) n’est pas montrée. Le message « la
  comparaison non ajustée n’est pas encore disponible dans le cœur » est
  retiré. `DESCRIPTION` : `nemeton (>= 2026.12.19)`. **Contre-épreuve**
  : avec l’ancien arrêt `station_homogene` rétabli, 7 échecs dans
  `test-effet_gestion.R` ; avec le correctif, 0. Vérifié sur le vrai
  cœur 2026.12.19 (30 UGF, deux types) : différence 5,82, IC 90 % \[2,89
  ; 8,74\], `ajustement = "aucun"`. Choix : le cas « aucune colonne de
  covariable » (`sans_covariable`) reste un message, hors mission. Aucun
  changement de format de projet ; pas d’incrément de
  `ETAPE_VERSION_LOGIQUE`.

- **Un seul point d’entrée du calcul : « Tout calculer »** (mission
  298). Le bouton « Lancer les calculs » (et sa fenêtre de confirmation)
  et le « Réessayer » d’un projet calculé (qui ne recalculait rien : il
  vidait `indicators.parquet` et repassait le projet en brouillon)
  disparaissent ; le « Réessayer » de la carte d’erreur est remplacé par
  une phrase « Pour reprendre, relancez « Tout calculer » ». Il reste «
  Voir les résultats » pour un projet calculé. **Vérifié** : « Forcer »
  sur l’étape indicateurs (`reprendre = FALSE`) recalcule tous les
  indicateurs, y compris ceux déjà dans le parquet, ce que le vidage
  forçait ; rien n’est porté. Le vidage effaçait aussi les fichiers de
  progression, de toute façon réécrits au lancement ; les caches de
  téléchargement des couches n’étaient pas touchés et ne le sont
  toujours pas. Un projet resté en « computing / downloading / pending
  », en erreur ou en brouillon garde « Tout calculer » lançable (le
  bouton n’a pas de condition de statut). Clés i18n retirées :
  `compute_button`, `confirm_computation_*`, `start_computation`,
  `retry`, `retry_toast`, `retry_in_progress` ; ajoutée :
  `computation_error_relancer`. Aucun changement de calcul ni de format
  ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **« Tout calculer » : forcer une seule étape se voit et se fait en un
  clic** (mission 292). La case devient « Forcer le recalcul des étapes
  cochées » (EN « Force recomputing the ticked steps ») et une aide sous
  la liste dit de décocher les étapes à ne pas refaire ; un lien «
  Indicateurs seulement » ne coche que l’étape `indicateurs` (défaut
  inchangé : tout coché, rien de forcé). Les messages qui renvoient au
  recalcul (`p4_prix_aucune_essence`, `p4_av_aucune_essence`) nomment le
  chemin court « Tout calculer › ne cocher que « Indicateurs » › «
  Forcer le recalcul des étapes cochées » (ou le raccourci « Indicateurs
  seulement »), construit depuis les libellés i18n
  (`.pipeline_chemin_recalcul()`). Vérifié par test : « Forcer » sur la
  seule étape `indicateurs` ne poste qu’une requête et ne touche pas aux
  autres étapes ; avec `reprendre = FALSE` les colonnes déjà présentes
  dans `indicators.parquet` sont recalculées. Ajout : test moqué, sans
  réseau, de l’aiguillage `population` → `download_insee_population()`
  dans `download_vector_source()`. Aucun changement de calcul ni de
  format ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **S3 (population) : la grille INSEE Filosofi arrive enfin jusqu’à
  l’indicateur** (mission 290). Depuis octobre tous les calculs de
  Marsannay disaient « S3 : no population grid provided, returning NA ».
  Deux défauts cumulés : (1) le calcul lisait la grille dans
  `layers$population`, alors que `download_layers_for_parcels()` range
  les couches vectorielles dans `layers$vectors` : lue par
  `resolve_vector_layer(layers, "population")`, elle atteint maintenant
  `indicateur_s3_population()` ; (2) `download_insee_population()`
  recevait l’emprise en vecteur numérique WGS84 (xmin, ymin, xmax,
  ymax), que
  [`sf::st_as_sfc()`](https://r-spatial.github.io/sf/reference/st_as_sfc.html)
  ne sait pas lire : l’erreur était avalée, la fonction rendait NULL
  sans un mot et rien n’était écrit dans `cache/layers/` (aucun
  `population.gpkg`). L’emprise numérique est désormais lue (WGS84) ;
  une emprise inexploitable ou une grille vide laisse un avertissement
  visible (« Carroyage INSEE : … ; S3 restera NA »). Autres accès
  `layers$…` relus : tous les autres (`spectral`, `sufosat`,
  `production_ifn`, `lst_buffer_m`, `chm_pct_masked`…) sont des champs
  posés au premier niveau par l’app, pas des couches vectorielles.
  **Projet déjà calculé** : `ETAPE_VERSION_LOGIQUE$indicateurs` passe à
  2 (le résultat de S3 change) ; lancer « Tout calculer » (bouton de
  l’onglet Pipeline) suffit, l’étape des indicateurs n’étant plus « à
  jour » ; « Forcer le recalcul de toutes les étapes » n’est pas
  nécessaire. La grille nationale (~52 Mo) est téléchargée une fois par
  machine par le cœur (`~/.cache/nemeton/insee/`). Hors mission : le
  calcul de S3 dans le cœur, la maille (1 km / 200 m). Le test qui
  lisait `R/service_compute.R` est remplacé par des tests par
  `compute_all_indicators()` (grille synthétique, aucun réseau).

- **Prix P4 en forêt publique : le prix ONF de chaque UGF suit son
  diamètre** (mission 296). (1) La liste « Catégorie (ONF) » unique
  disparaît de la fenêtre des prix : en forêt publique, chaque UGF prend
  le prix de la classe de diamètre de l’UGF (classes de 5 cm, 28 cm =
  classe 30, liste de catégories propre à chaque essence), calculé par
  groupe de classe puis réuni (le cœur ne lit qu’un prix par essence).
  Le diamètre est le diamètre moyen quadratique (Dg) des tiges de
  l’inventaire du projet (`p4_diametre_ugf()`, via la lecture
  d’inventaire du cœur), avec le nombre de tiges et la source ; **sans
  diamètre mesuré : prix « toutes grosseurs »**, dit dans la note P4 («
  pas de diamètre mesuré pour N UGF ») et dans un tableau repliable de
  la fenêtre. Aucune estimation depuis la hauteur ou l’âge. Un prix
  saisi à la main l’emporte et vaut pour toutes les UGF ; en forêt
  privée une seule catégorie (moyenne) est publiée, rien ne change (dit
  dans l’aide). (2) « Pré-remplir » remplace maintenant les prix venus
  d’une référence (forêt privée ou ONF) et garde ceux saisis ; le
  message dit combien ont été ajoutés, remplacés et gardés. (3) Bandeau
  de la famille P : l’erreur précise de P4 est dite au lieu de « prix
  non saisis ou essences inconnues ». Les prix déjà enregistrés en forêt
  publique avec une catégorie fixe restent lus tels quels.

- **Famille Production : P4 a sa carte, et l’avertissement ne cache plus
  les tableaux** (mission 297). (1) P4 est calculé à la demande (absent
  du parquet) : la famille P l’ajoute maintenant comme R5 pour R
  (`add_p4_to_indicators()` puis normalisation), d’où sa carte, sa
  colonne au tableau et ses statistiques ; le résultat de
  `p4_calculer()` est calculé une seule fois par rendu et partagé avec
  le panneau P4 (`add_p4_to_indicators()` accepte `res`). Une UGF sans
  P4 reste NA. (2) « Données source manquantes » ne nomme plus P4 quand
  il est disponible ; s’il manque, une phrase dit pourquoi (aucune
  vocation déclarée / prix non saisis ou essences inconnues). (3) Mise
  en page : l’avertissement passe au-dessus des cartes (dans le flux,
  plus en bas de page où il les écrasait) et les trois cartes « Tableau
  des données », « Statistiques », « Commentaires » ne sont plus
  remplissantes (`fill = FALSE`, hauteur minimale 26 rem, classe
  `family-data-row`). Aucun changement de calcul ni de format de projet.

- **Plan d’actions P4 : « Rédiger le plan par IA » marche quand le
  capital vient des prix ; les avertissements disent pour combien
  d’UGF** (mission 295). (1) Le cœur rend le capital et le gain
  réellement utilisés dans `p4_capital` / `p4_gain_valeur` (jamais
  `capital` / `gain_valeur` quand ils viennent des prix) : l’app les
  passe maintenant à `p4_options()` et `p4_prioriser()`, qui levaient «
  Column(s) capital and gain_valeur required » ; le plan ne garde que
  les UGF avec un P4 calculé. (2) Erreurs de préparation du plan :
  colonnes manquantes, règles refusées, paramètres refusés et vocation
  inconnue ont chacun leur message ; toute autre erreur devient un
  message générique « erreur inattendue » **et** le texte brut est écrit
  au journal de la session (`cli`) ; plus de « règles ou paramètres
  refusés » pour une autre cause. (3) « Prix du bois absents » : quand
  une partie seulement des UGF n’a pas de prix, le message dit « pour N
  UGF (essences : … ; N sans essence) : capital et gain non calculés
  pour elles » avec le chemin réel ; si aucune UGF n’a de prix, message
  global inchangé. « Capital nul ou manquant » dit aussi N. **Reprise
  1** : (a) les essences des avertissements s’affichent par leur nom
  (`p4_essence_nom()`, partagée avec la fenêtre des prix : « Feuillus
  (sans essence dominante) », libellé du cœur sinon, code en dernier
  recours) ; (b) une UGF déjà comptée « sans prix » n’est pas recomptée
  dans « Capital nul ou manquant », les UGF concernées sont nommées par
  leur label quand elles sont dix au plus, et quand toutes les UGF sans
  prix sont sans essence une seule ligne dit « P4 non calculé pour N UGF
  sans essence connue (UGF : …) » avec le chemin « Tout calculer » + «
  Forcer » ; (c) l’erreur « colonnes manquantes » est reconnue par la
  classe `nemeton_p4_entree_invalide` du cœur, plus par le texte ; (d)
  **demande de Pascal** : un « i » sur chaque en-tête des tableaux «
  Rendement net de la forêt et risque de ruine » et « Risque de ruine,
  par aléa », texte tiré de la documentation du cœur
  (`p4_synthese_foret()`, `p4_ruine_foret()`). Aucun changement de
  calcul ni de format de projet ; pas d’incrément de
  `ETAPE_VERSION_LOGIQUE`.

- **Prix du bois sur pied (P4) : essences génériques nommées, bandeau
  aligné** (mission 294). `BROADLEAF_GENUS` et `CONIFER_GENUS` (codes du
  cœur pour une formation BD Forêt sans essence dominante) s’affichent «
  Feuillus (sans essence dominante) » / « Conifères (sans essence
  dominante) » (EN : « Broadleaves / Conifers (no dominant species) »),
  avec un « i » : « formation BD Forêt sans essence dominante : prix à
  saisir » ; le code reste dans la colonne « Code ». **Prix de référence
  : aucun** — les deux sources de la fenêtre (France Bois Forêt 2025 ;
  Revue forestière française 76(4), annexe 1) ne publient, dans la table
  du cœur, que `toutes_essences`, `toutes_resineuses` et
  `taillis_feuillus` : pas de catégorie « autres feuillus » / « autres
  résineux » ; « toutes résineuses » serait une moyenne d’un autre
  périmètre, non appliquée ; les lignes restent « à saisir ». Bandeau :
  en « Forêt publique (ONF) », le libellé « Catégorie (ONF) » est à
  gauche de sa liste, sur la ligne des boutons radio et de « Pré-remplir
  » (alignés au centre, plus de marge basse parasite). Aucun changement
  de calcul ni de format.

- **Effet de la gestion : un résultat lisible quand la station est
  homogène** (mission 287). Marsannay (une seule SER, P2 identique)
  affichait l’erreur R brute « les contrastes ne peuvent être appliqués
  qu’aux facteurs ayant au moins deux niveaux ». Avant l’appel au cœur,
  les covariables sans variation sur les UGF comparées sont écartées
  (constante, ou au moins la moitié de valeurs absentes), ainsi que P2
  quand il vient de la sylvoécorégion (provenance `ifn_prod_*`,
  redondant avec `ser`) ; l’écran dit lesquelles et pourquoi (fr/en). Si
  aucune covariable ne reste, le code `station_homogene` est rendu avec
  un message clair. **Décision de Pascal non applicable en l’état** :
  [`nemeton::effet_gestion()`](https://pobsteta.github.io/nemeton/reference/effet_gestion.html)
  exige au moins une covariable (`None of the covariates … is in units`)
  ; la comparaison non ajustée avec la mention « comparaison non ajustée
  » demande donc une évolution du cœur (accepter
  `covariables = character(0)`), non contournée ici ; en attendant,
  aucun résultat n’est affiché et le message le dit. Erreurs : les
  erreurs connues du cœur sont traduites en code, une erreur inconnue
  devient « Calcul impossible (code : calcul_impossible) », le texte
  brut va au journal (`cli`). Le texte d’introduction et le message «
  renseignez le type » nomment le vrai chemin « Sélection › Tableau UGF,
  panneau latéral, « Type de gestion » », lu dans l’i18n, avec un test
  que les onglets existent. Aucun changement de calcul ni de format de
  projet ; pas d’incrément de `ETAPE_VERSION_LOGIQUE`.

- **P4 : l’essence de la BD Forêt est enregistrée avec le projet**
  (mission 286). Le calcul posait `species` / `age` sur les parcelles,
  mais le tableau de résultats repris du parquet (`indicators.parquet`)
  ne les portait pas : ils se perdaient à l’enregistrement, la fenêtre «
  Prix du bois sur pied (P4) » disait « aucune essence » et P4 ne
  chiffrait rien. `.reporter_enrichissement_bdforet()` reporte `species`
  / `age` dans les résultats (jamais d’écrasement d’une colonne
  présente) ; choix : colonnes de `indicators.parquet`, déjà lues par
  `p4_prix_essences_projet()` et P4 (les lecteurs existants ignorent une
  colonne de plus). Codes : ceux de `map_essence_to_species()` (QUPE,
  FASY, ABAL, PSME…) sont les `code_p4` de la table du cœur ; LADE,
  QUPU, PIHA, PIUN, BROADLEAF_GENUS et CONIFER_GENUS n’ont pas de prix
  de référence (cases vides, jamais inventé) ; Charme/Frêne ne sont pas
  reconnus par le cœur (hors mission). **Projets déjà calculés** : pas
  d’enrichissement à l’ouverture (coût, couche non garantie en cache) ;
  le message nomme le chemin réel : « Tout calculer » avec « Forcer le
  recalcul de toutes les étapes » (recalcul complet de tous les
  indicateurs). **Reprise 1** : l’appel de report était placé avant
  l’enrichissement BD Forêt (sans effet) ; il est désormais juste après,
  avant la boucle de calcul, et un test passe par
  `compute_all_indicators()` (premier calcul et reprise du parquet).
  Aucun changement de format de projet ; pas d’incrément de
  `ETAPE_VERSION_LOGIQUE` (le résultat des indicateurs ne change pas).

- **Synthèse : un quatrième onglet « Rendement et plan d’actions » (EN «
  Yield and action plan »)** (mission 285). Les blocs « Rendement net de
  la forêt et risque de ruine » (`p4_synthese`) puis « Plan d’actions P4
  » (`p4_plan`) quittent l’onglet « Synthèse du projet » et s’affichent
  dans ce nouvel onglet (valeur `rendement_plan`, icône `cash-coin`),
  entre « Ce que la gestion a produit sur ce massif » et « Ce que les
  modèles voient » ; rendement en haut, plan dessous, un seul
  défilement. Déplacement d’UI seulement : mêmes identifiants, aucun
  changement de serveur ni de calcul ; la grille de « Synthèse du projet
  » garde ses deux rangées (en-tête auto,
  radar/récapitulatif/commentaires 1fr). Aucun lien, visite guidée ni
  lien profond ne pointait vers ces blocs (`git grep`). **Message
  corrigé** : l’avertissement `p4_av_prix_absent` renvoyait aux «
  paramètres du projet » ; il nomme maintenant le chemin réel «
  Sélection › Tableau UGF, panneau latéral, bouton « Prix du bois sur
  pied (P4) » », lu dans l’i18n (`tab_selection`, `tab_tableau_ug`,
  `p4_prix_ouvrir`) ; les autres avertissements P4 ne renvoient à aucun
  réglage.

- **Correction LiDAR de la desserte : un résultat réussi n’est plus
  recalculé par « Tout calculer »** (mission 282). (1) Après un succès
  sans avertissement la clé est écrite et l’étape est sautée (« étape à
  jour ») tant que les entrées sont les mêmes. (2) La clé n’est plus
  effacée **au lancement** : `desserte_corrigee.gpkg` n’est réécrit qu’à
  la fin du calcul, donc une relance annulée ou en échec laisse l’étape
  à jour sur l’ancien résultat (et l’analyse d’accessibilité en aval
  garde le même `calcul_id` amont, donc reste juste). La clé n’est
  retirée que si le fichier est remplacé par un résultat dégradé
  (avertissements, OSM bridé) ou si l’écriture a échoué. (3) **Adoption,
  choix de l’orchestrateur sous délégation, réversible** : un
  `desserte_corrigee.gpkg` déjà sur disque **sans clé** (calculé avant
  le mécanisme de clés, p. ex. avant le 5 décembre), lisible et portant
  la colonne `classe`, est **adopté une fois** par « Tout calculer » :
  la clé courante est posée avec la marque `extra.adoptee = true` dans
  `etape_cle_accessibilite_correction.json`, au lieu de relancer 2 à
  3 h. Pour revenir en arrière : supprimer ce JSON ou cocher « Forcer ».
  **Reprise 1** : la clé porte l’identité (taille + mtime) du
  `desserte_corrigee.gpkg` au moment où elle est posée ou adoptée ;
  l’étape n’est « à jour » que si le fichier sur disque a la même
  identité (un worker survivant à sa session Shiny qui réécrit le
  fichier, dégradé ou tronqué, ne passe plus pour à jour ; une clé sans
  identité n’est pas digne de foi) ; pas d’adoption quand « Forcer » est
  coché. **Reprise 2** : un résultat dégradé ou dont l’écriture a échoué
  laisse une marque sans clé (`degrade` / `ecriture_echouee`) et n’est
  jamais adopté ; les clés de la version précédente (sans identité du
  fichier) sont migrées une fois si le gpkg n’a pas été réécrit après la
  clé (date du fichier ≤ date de la clé + 1 min). *Une copie ou
  sauvegarde du projet qui change la date du fichier (rsync sans `-t`…)
  relancera la correction une fois.* *Limite connue (non corrigée)* :
  l’observateur de fin écrit ou retire la clé dans le projet ouvert à la
  fin, pas dans celui du lancement ; si l’on change de projet pendant la
  correction, la clé du projet B peut être écrasée ou retirée. Inchangé
  : le bouton de l’onglet relance toujours, « Forcer » ignore les clés,
  pas de clé sur un résultat dégradé, aucun résultat d’étape ne change
  (pas d’incrément de `ETAPE_VERSION_LOGIQUE`). *Constaté, non corrigé*
  : les autres étapes (desserte, typage, accessibilité, regen_annees,
  regen_gel, regeneration, regen_climat, indicateurs, santé, IA) suivent
  encore le schéma « effacer au lancement, écrire au succès » : une
  relance annulée y fait perdre la clé d’un bon résultat.

- **Tests : la vue « Risque » est vérifiée par exécution du module**
  (mission 273, suite de D119). Les quatre vérifications qui lisaient le
  texte de `R/mod_valeur_risque.R`
  (`test-valeur_risque_risque_mission257.R`) passent par
  [`shiny::testServer()`](https://rdrr.io/pkg/shiny/man/testServer.html)
  : bouton « Charger l’IFN » présent et jamais lancé sans clic, message
  d’erreur du service affiché, erreur d’IFN oubliée au changement de
  projet, taux du bilan réutilisé (jamais la saisie courante). Quatre
  mutations du module (une par cas) ont été exécutées puis restaurées,
  et la reprise 1 a ajouté la mutation du taux dans l’observateur
  Scénarios. Les deux contrôles « aucun caractère non ASCII » de
  `test-valeur_risque_scenarios_mission263.R` restent des tests de
  fichier (propriété du source, pas d’un comportement).

- **Desserte : l’affichage du typage relatif est testé, et dit les
  classes vides** (mission 274, reliquat de la relecture de
  [\#409](https://github.com/pobsteta/nemetonshiny/issues/409)).
  Nouveaux tests (`test-mod_desserte_typage_affichage.R`, fr et en,
  vraies clés i18n) sur des résultats du vrai `run_desserte_typage()`
  (vrai `typer_desserte()`, seule la construction du graphe est
  remplacée) : seuils finis, part primaire 0, part secondaire 0, deux
  parts à 0, flux tous nuls ou absents, classe sous-remplie, colonne «
  Part » (parts obtenues, jamais les demandées). Un cas s’affichait mal
  : avec une part secondaire à 0 l’écran disait « secondaire ≥ x m³,
  primaire ≥ x m³ » (même seuil deux fois), et avec une part primaire à
  0 « primaire ≥ ∞ m³ » ; il dit maintenant « aucun tronçon secondaire »
  / « aucun tronçon primaire », et « tout le réseau reste tertiaire »
  quand les deux parts sont à 0 (et non plus « aucun tronçon ne porte de
  flux », faux dans ce cas). Aucun changement de calcul. Le tableau
  récapitulatif est extrait en `.typage_recap_ui()` pour être testable.
  i18n fr/en : `dess_typage_seuils_sans_primaire`,
  `dess_typage_seuils_sans_secondaire`, `dess_typage_parts_nulles`.
  *Constaté* : des flux tous absents (`NA`) font échouer
  `typer_desserte()` du cœur (« no rows to aggregate »,
  `desserte_typage_failed`) ; l’écran ne voit donc jamais ce cas par le
  service, il est testé avec les seuils rendus par
  `.seuils_depuis_parts()`.

- **Tests : la capture de la page 3D tient sous charge** (mission 272).
  `test-placette_3d_page.R` fixe le délai Chromote à 90 s (création de
  session, `navigate`, `evaluate`) au lieu des 10 s par défaut, et
  réessaie une lecture d’état en erreur jusqu’à la fin de l’attente ;
  aucune assertion changée, en CI chaque absence fait toujours échouer.
  Autres tests Chromote du dépôt : aucun.

## nemetonshiny 2026.12.7 (2026-12-16)

Résumé : « Valeur & risque » s’étend aux vues « Risque » et « Scénarios
» (lots 3 et 4, avec le volume) ; l’onglet UGF montre le type de gestion
et la perte saisie, avec des « i » de définition ; l’onglet desserte
prend le prélèvement moyen du domaine et type le réseau par parts de
longueur, réglables par projet ; la vue 3D des placettes est complétée.
Il demande le cœur **nemeton \>= 2026.12.18**.

- **Desserte : typage relatif par parts de longueur, réglable par
  projet** (mission 271, voie B de l’étude des seuils). Le typage ne
  repose plus sur deux seuils absolus en m³ (sans source, et 6,6 fois
  trop bas depuis le taux du domaine) mais sur **la part de la longueur
  du réseau** classée primaire et secondaire, à régler dans « Sources &
  paramètres », bloc desserte (`part_primaire_pct` 10 %,
  `part_secondaire_pct` 30 % par défaut ; **exemple provisoire, sans
  source publiée** : le « i » le dit, et dit que le classement est
  relatif au réseau du projet, indépendant du taux de prélèvement et de
  l’horizon). Règle : parts ≥ 0, somme ≤ 100 ; à l’enregistrement une
  saisie négative, non numérique ou de somme \> 100 est **refusée** avec
  un message (jamais corrigée en silence) ; à la lecture, absent /
  négatif / non numérique → défaut, couple de somme \> 100 → les deux
  défauts. Après `calculer_flux()`, les seuils de flux sont **déduits
  par quantiles pondérés par la longueur** (`.seuils_depuis_parts()`) :
  les tronçons au flux le plus fort cumulant la part primaire →
  primaire, les suivants jusqu’à primaire + secondaire → secondaire, le
  reste → tertiaire, puis
  [`foretaccess::typer_desserte()`](https://pobsteta.github.io/foretaccess/reference/typer_desserte.html)
  reçoit ces seuils. Des flux égaux reçoivent la même classe, donc les
  parts obtenues peuvent s’écarter des parts demandées : l’écran affiche
  les **parts réellement obtenues** (colonne « Part ») et les **seuils
  en m³ déduits**. **Un tronçon à flux nul (aucun bois n’y passe) reste
  toujours tertiaire** : seuls des flux \> 0 deviennent des seuils (les
  tronçons à flux nul comptent dans la longueur totale mais ne sont
  jamais classés au-dessus de tertiaire) ; si les flux positifs ne
  remplissent pas une part, la classe prend tous les flux positifs
  restants et reste sous-remplie (les parts obtenues le disent) ; flux
  tous nuls ou tous absents : tout est tertiaire, sans seuils affichés.
  Autres cas limites : tronçon unique ou flux tous égaux et positifs
  (tout est primaire), part 0 (classe vide, seuil infini). Les deux
  parts entrent dans la clé de l’étape de typage (changer une part
  perime le typage, pas le tracé). `DESSERTE_TYPAGE_SEUILS` (100 / 500
  m³) est **supprimée** (plus aucun seuil en dur). Rappel de l’onglet
  desserte : les deux parts. i18n fr/en `dess_part_*`. Pas de changement
  de format de projet (champs optionnels ; aucune version publiée n’a
  porté les champs en m³).

- **Desserte : la voie « IFN » prend le taux de prélèvement du domaine**
  (mission 270, nemeton 2026.12.18). Le typage appelle
  `nemeton::volume_mobilisable(taux_mode = "domaine")` : le taux est le
  prélèvement moyen du domaine, toutes essences (≈ 3,3 m³/ha/an au
  national, variable selon la SER), au lieu d’une part par essence. Une
  hêtraie de 1 ha sur 10 ans passe d’environ 2,5 à environ 33 m³
  (plafonné par P1) ; les parcelles « Feuillus », « Conifères », « Mixte
  » reçoivent un volume au lieu de `NA`. La garde
  `desserte_typage_no_species` ne bloque plus la voie IFN (l’essence
  n’est pas lue) ; l’échelon atteint (SER, GRECO, national) reste
  affiché, avec une phrase « le taux est le prélèvement moyen du
  domaine, toutes essences » (`dess_typage_taux_domaine`, fr/en).
  L’avertissement « essence non reconnue » ne s’affiche plus que si P1 a
  été comblé par l’IFN. La voie « saisi » ne change pas. Plancher
  `nemeton (>= 2026.12.18)`. La garde `desserte_typage_no_species` et sa
  clé i18n sont **supprimées** (code mort : l’app n’appelle plus le mode
  essence) ; l’étiquette de la voie devient « Référentiel IFN
  (prélèvement du domaine) ».

- **UGF : colonnes « Type de gestion » et « Perte saisie » + « i »
  d’information** (mission 269). Le tableau des UGF montre le type de
  gestion (libellé traduit, entre « Groupe d’aménagement » et « Vocation
  », mis à jour dès qu’un type est appliqué) et la perte saisie en % par
  an (stockée en proportion 0-1, affichée ×100). Un « i » (même popover
  que le reste de l’application, clavier compris) est placé à côté de «
  Groupe d’aménagement », « Type de gestion », « Vocation (P4) » et «
  Perte saisie », dans le panneau latéral et dans les en-têtes du
  tableau (le clic sur le « i » ne trie pas la colonne). Chaque texte
  dit ce que c’est et à quoi ça sert, d’après les sources (profils
  `groupes_amenagement.yaml`, `UG_TYPES_GESTION`, spec 072 pour P4 et la
  perte saisie, avec l’exemple « 1 = 1 % du capital perdu par an »).
  i18n fr/en : `ug_info_*`, `ug_col_gestion`, `ug_col_perte`. *Connu* :
  « Valeur & risque » n’utilise pas la perte saisie (seule P4 la lit).

- **Valeur & risque : volume dans « Scénarios », table π du cœur, prix
  du carbone par défaut** (mission 265, nemeton 2026.12.16). (1)
  **Volume** : `service_risque_valeur()` reçoit la production de valeur
  du projet et passe au cœur les vraies entrées de volume :
  `volume_m3_ha` par UGF (volume du dernier inventaire / surface de
  l’UGF) et `production_m3_ha_an` (`delta_volume_m3_ha_an` de la
  production, D116 : croissance mesurée nette en mode mesure,
  accroissement de référence en mode référence, sommé sur les lignes de
  `par_classe` quand `par_ugf` n’a pas la colonne). La simulation
  affiche le volume à côté de la valeur : perte annuelle moyenne en
  m³/ha, capital en volume, rotation sans sinistre / médiane / prudence
  en années, **borne haute** dite quand la part perdue en volume n’est
  pas mesurée, `gain_volume_nul` ; « volume non disponible » seulement
  quand le cœur le dit, avec sa raison traduite
  (`volume_capital_absent`, `production_volume_absente`). Une UGF que la
  production ne couvre pas reste `NA` (jamais 0) : le cœur nomme alors
  la raison pour l’ensemble. (2) **D112** : la table d’essences de l’app
  (`.vr_sc_groupes_pi`) est supprimée,
  [`nemeton::vr_groupe_pi()`](https://pobsteta.github.io/nemeton/reference/vr_groupe_pi.html)
  la remplace. (3) **Prix du carbone** : le défaut est le Label
  bas-carbone (33 €/tCO₂), affiché comme « ce que le propriétaire peut
  espérer toucher » avec sa plage forestière et la part du porteur ; la
  valeur de l’action pour le climat est à côté, « valeur pour la
  collectivité » (jamais un revenu ; l’année des euros du prix et celle
  du montant sont dites, « non disponible » avec la raison traduite si
  `NA`, ex. `deflateur_manquant`) ; le quota européen reste pour
  mémoire. Le sélecteur propose Label bas-carbone (défaut), France
  Stratégie 2025 et 2019. (4) i18n fr/en des raisons de volume du
  cœur. (5) Reliquats : coquille « de la UGF » corrigée ; cas NDP 3
  vérifié sur le projet de référence des tests (fictif : le dépôt n’a
  pas de projet réel en fixture) ; fixtures régénérées avec le cœur
  2026.12.16 (`genere.R`). Plancher `nemeton (>= 2026.12.16)`. *Limite*
  : si une seule UGF n’a pas de volume, le cœur rend le volume non
  disponible pour l’ensemble. *Reporté (D119)* : le remplacement des
  tests de texte source des missions 257 et 263 par des `testServer` est
  renvoyé à une mission suivante (un seul `testServer` ajouté ici).
  *Connu* : le cœur retire `m_fond × V` du volume quel que soit le mode
  alors que la valeur ne le retire qu’en mode référence ; corrigé côté
  nemeton par une mission suivante, non contourné ici.

- **Valeur & risque : vue « Scénarios »** (mission 263, spec 076 lot 4).
  Sous la vue Risque, la vue appelle
  [`nemeton::coefficient_climatique()`](https://pobsteta.github.io/nemeton/reference/coefficient_climatique.html),
  `test_de_crise()`, `simulation_rotation()`, `tableau_regret()` et
  `bilan_elargi()` et affiche ce qu’ils rendent, sans rien recalculer.
  Les entrées sont celles de la vue Risque (mêmes UGF issues de P4,
  mêmes réglages : taux du propriétaire, statut de la forêt, surcharges
  P4, SER) et de la production de valeur (classes de diamètre,
  volumes). (1) **k_climat** en deux scénarios (tendance 0,96, dégradé
  0,8) à côté du central : gain × k, écart, décision, temps net, k de
  bascule. (2) **Test de crise** : perte physique et effet des cours
  **séparés, jamais additionnés** ; durée de la baisse, temps de
  reconstitution, sensibilité (2 et 6 ans), carbone du sinistre si
  fourni. (3) **Traîne** : histogramme par tranches de 5 ans (dernière «
  70 ans et plus »), repères sans sinistre / médiane / seuil de prudence
  (neuf fois sur dix, « \> 100 » tel que rendu par le cœur), explication
  en trois phrases, tableau nombre de sinistres / part des histoires /
  rotation médiane, graine, nombre de tirages et erreur de Monte-Carlo,
  fourchette bas / central / haut ; la simulation est **en valeur**, «
  volume non disponible » quand le cœur le dit. La simulation (10 000
  histoires) **ne part que sur le bouton** ; la graine, tirée si elle
  n’est pas saisie, est rendue et affichée. (4) **Regret** :
  information, jamais recommandation ; le minimax dépend des options
  proposées ; une entrée manquante laisse toute la matrice `NA` avec la
  classe et l’entrée nommées. (5) **Bilan élargi** : trois prix du
  carbone avec leur sens (valeur de l’action pour le climat, édition au
  choix ; Label bas-carbone ; quota européen daté), valeur en euros de
  l’année du bilan (valeur avant déflateur en info-bulle), réservoirs
  exclus dits, contrôle IGN non bloquant ; biodiversité en deux groupes,
  une ligne par indicateur, raisons traduites, ni euro ni total. `NA`
  s’affiche « non disponible » avec sa raison traduite, jamais 0 ;
  toutes les raisons, statuts et périmètres du brief sont traduits (fr,
  en) avec un repli « raison non traduite (clé) » ; hypothèses répétées
  (aléas indépendants y compris vis-à-vis du climat, carbone aérien
  seul, biodiversité non monétisée), statut indicatif dit. Une erreur
  typée du cœur s’affiche, elle ne plante pas l’app. *Limites* : le
  projet ne porte qu’une date d’indicateurs de biodiversité (valeur
  actuelle transmise, évolution absente avec sa raison par le cœur) ; la
  perte retirée par classe applique à chaque classe le taux de perte de
  l’UGF de la vue Risque, pondéré par la surface (D113) ; **le regret
  prend π = 0,30 par défaut du cœur (pas de π par essence)**, limite
  connue ; le cœur 2026.12.15 ne rend pas `capital$par_ugf` dans la
  production : les poids sont les surfaces des UGF de la vue Risque
  (repli sur `surface_ugf_ha` si le cœur le rend un jour). Plancher
  `nemeton (>= 2026.12.15)`. *Reprise 1 (relecture de la PR
  [\#405](https://github.com/pobsteta/nemetonshiny/issues/405),
  décisions de l’orchestrateur)* : (1) **k_climat** reçoit les mêmes
  entrées que la décision du lot 3 : lecture de l’écart négatif et seuil
  de décision de la vocation, surcharges P4 du projet, taux du
  propriétaire ; à k = 1 la décision redonne celle de la vue Risque, le
  contrôle du cœur (`k_egal_1_redonne_lot3`) est dit à l’écran, et dit
  s’il échoue. (2) Garde-fou **NDP 3** : pas de décision par UGF «
  signal seulement » dans Scénarios. (3) **D112** : l’essence P4 de
  l’UGF est traduite en groupe de baisse des cours du cœur par une table
  de l’app, sourcée et testée (PIAB → épicéa, ABAL → sapin, FASY →
  hêtre, QUPE/QURO/QUPU → chêne, PSME/PIPI/PISY/PINI et, pour les codes
  de la BD Forêt, LADE/PIHA/PIUN/CONIFER_GENUS → autres résineux, sinon
  `NA` : π provisoire dit par le cœur) ; les surcharges P4 sont
  transmises au test de crise. Cette correspondance devrait à terme
  vivre dans le cœur (rapport pour nemeton). (4) **D113** : le regret
  est en euros par hectare **de forêt** (gain et perte retirée de chaque
  classe = somme sur les UGF pondérée par la surface ; r et d = moyennes
  pondérées par la surface), hypothèses d’allocation affichées sous le
  tableau. (5) **D114** : les indicateurs de biodiversité du projet
  (valeur actuelle, moyenne pondérée par la surface) sont transmis à
  `bilan_elargi()` ; avec une seule date, le cœur dit l’évolution
  absente avec sa raison. Aussi : raisons du lot 3 reprises par la
  simulation traduites avec le traducteur de la vue Risque ; borne
  favorable lue sur la raison `mesure_sans_sinistres_non_simule` ;
  carbone du sinistre lu sur les vrais champs du cœur ; texte du prix
  selon l’édition choisie ; graine et case « fourchette » conservées,
  changer l’édition du prix ne touche pas la simulation ; stock d’un
  inventaire unique étiqueté comme tel ; 0,96, 0,8 et 10 000 lus dans le
  fichier de paramètres du cœur.

- **Valeur & risque : vue « Risque »** (mission 257, spec 076 lot 3).
  Sous la production de valeur, la vue appelle
  [`nemeton::risque_valeur()`](https://pobsteta.github.io/nemeton/reference/risque_valeur.html)
  et
  [`nemeton::temps_rotation_capital()`](https://pobsteta.github.io/nemeton/reference/temps_rotation_capital.html)
  (une fois par UGF) et affiche ce qu’ils rendent, sans rien recalculer
  : perte si sinistre par aléa avec sa portée (systémique / localisée),
  ℓ en fourchette bas / central / haut avec le niveau de calage IFN,
  décision et son incertitude (fourchette, mode de δ), pertes du compte
  d’actifs (`NA` = non connu, jamais 0), temps de rotation en volume
  (brut, net du fond, net du risque) et en valeur (référence, mesuré,
  net). `NA` s’affiche « non disponible » avec sa raison traduite ;
  statuts et raisons (dont `prix_classe_non_applique`,
  `second_inventaire_absent`, `qualite_non_ventilee`,
  `mortalite_ignoree_mode_p4`) sont traduits fr/en, avec un libellé de
  repli pour une raison inconnue. Hypothèse répétée à l’écran : « Les
  aléas et les années sont supposés indépendants » ; statut indicatif
  dit tant que les paramètres sont provisoires. En mode `p4`, les deux
  jeux de ℓ (ceux de `risque_valeur()`, calés, et ceux du temps net en
  valeur, non calés) sont dits distincts et jamais mélangés. L’IFN est
  obtenue **par le cœur** (`ifn_mortalite()` et
  `ifn_accroissement_diametre()`) sur clic du bouton « Charger l’IFN »
  (téléchargement volumineux annoncé, jamais automatique), mise en cache
  dans `data/ifn_tables.rds` (invalidée si la version de nemeton change)
  ; un échec de lecture est nommé (`ifn_lecture_echec`) avec le message
  du cœur, jamais « IFN absente ». Sans IFN, les ℓ ne sont pas calés
  (raison dite). Le cœur reçoit aussi R1 à R5, la SER de chaque UGF, le
  taux du propriétaire, le statut de la forêt et les surcharges P4 du
  projet, comme le bilan. Une décision `NA` s’affiche « non disponible »
  avec sa raison. Sous NDP 3 (« signal seulement », même garde-fou que
  P4, spec 072 § 4), la décision n’est pas affichée et l’écran dit
  pourquoi. Un échec de rechargement de l’IFN après un cache valide
  garde les tables précédentes et le niveau de calage ; un cache d’une
  autre version de nemeton est signalé ; les messages d’erreur du cœur
  (rotation, risque) sont conservés ; le taux du propriétaire est celui
  du dernier calcul du bilan. Le graphique de la traîne relève du lot 4.
  Plancher `nemeton (>= 2026.12.12)`. *Reports* : rappel de la méthode
  log / passage de la vue du lot 2 déjà en place (`vr_prod_meth_*`).
  Documentation de la mission 256 : ordre de recherche du rapport Groma
  corrigé ci-dessous ; titre d’un test mis en accord avec ses
  assertions.

- **Placette en 3D : suite** (mission 256). (1) **Rapport Groma dans le
  projet** : l’import des résultats de l’inventaire vidéo copie les
  `<placette>_rapport.json` du serveur dans
  `data/inventaire_video/rapports/` ; la vue 3D cherche le rapport dans
  cet ordre : le **chemin saisi** s’il existe, puis la **copie du
  projet**, puis à côté du GeoPackage, puis `resultats/` ; elle trouve
  seule la dérive. Sans rapport : « dérive non mesurée ». (2) Un chemin
  de rapport saisi qui n’existe pas déclenche une **notification** (plus
  de dérive muette). (3) Dérive **arrondie au décimètre** dans le
  bandeau (« 7,7 m »). (4) Texte de la licence Apache-2.0 de `lerc`
  (avec l’avis Esri) joint dans `dist/LICENCES-TIERCES.txt`. (5) **Tous
  les textes de la page 3D** (barre, fiche d’arbre, mesure, état,
  sources) et les exemples de champs passent par l’i18n (fr/en), fournis
  par R dans `scene.json`. (6) Arbres écrits en **`arbres.geojson`** (au
  lieu de `arbres.json`), lecteur JS testé. (7) Les dossiers temporaires
  `p3d_<jeton>` sont supprimés à la fin de la session ; README à jour
  (houppiers, MNH). *Reprise 1* : le chemin de ressource `p3d_<jeton>`
  est retiré avec le dossier (il faisait échouer les tests e2e) ; un
  rapport saisi et existant l’emporte sur la copie du projet ; test de
  la page 3D à attente active.

- **Terrain \> « Placette en 3D »** (mission 254). Nouveau sous-onglet à
  côté de l’inventaire vidéo : il prépare en R
  (`R/service_placette_3d.R`) le nuage LiDAR HD découpé autour du centre
  C0 (rayon + 10 m), les arbres, les houppiers et le MNT/MNH d’une
  placette, puis les montre dans une page **Giro3D** livrée sous
  `inst/placette3d/dist` (Lambert-93, altitudes IGN69) : nuage coloré
  par hauteur ou par classe, relief, **houppiers en contours** et
  **couche MNH** (une case chacun), arbres en cylindres (couleur selon
  `h_source` ; hauteur inconnue en gris, jamais présentée comme
  mesurée), centre C0 avec son cercle d’incertitude GNSS (même mesure,
  la plus récente, que le bandeau), orthophoto IGN facultative, fiche
  d’arbre au clic, mesure d’une hauteur (`DrawTool`). Un bandeau dit que
  la position est imprécise et que la vue montre sans valider ; la
  **dérive** est lue dans `fermeture_boucle_m` du rapport du serveur
  Groma (`<placette>_rapport.json`, à côté du GeoPackage, dans
  `resultats/` ou indiqué dans le formulaire) ; **sans rapport, le
  bandeau dit « dérive non mesurée »**, jamais un chiffre inventé. La
  date du vol LiDAR HD est lue dans le temps GPS des points. Licences
  des paquets JavaScript embarqués livrées dans
  `dist/LICENCES-TIERCES.txt`. Chaîne JavaScript figée
  (`package-lock.json`, `npm ci && npm test && npm run build`), tests
  Node + capture au navigateur (WebGL logiciel, échec en CI s’il
  manque), job CI `placette3d` (reconstruit la page, échoue si `dist/`
  diffère). Rien n’est publié.

## nemetonshiny 2026.12.6 (2026-12-13)

Résumé : l’onglet « Valeur & risque » montre la production de valeur du
lot 2 (accroissement en valeur, effet de volume et effet de composition,
taux de fonctionnement), sous le bilan du lot 1 (mission 249). Il
demande le cœur **nemeton \>= 2026.12.11**.

- **Valeur & risque : vue « Production de valeur »** (mission 249, spec
  076 lot 2). Sous le bilan, la vue appelle
  [`nemeton::production_valeur()`](https://pobsteta.github.io/nemeton/reference/production_valeur.html)
  et affiche ce qu’elle rend, sans rien recalculer : accroissement net
  (mesuré) ou de référence, fourchette, effet de volume et effet de
  composition (bois mieux payés), taux de fonctionnement, taux de
  prélèvement, écart référence − mesuré, effet des cours « pour mémoire
  », tableaux par classe et par UGF. `NA` s’affiche « non disponible »,
  jamais 0 ; statuts, raisons et conditions `nemeton_vr_prod_*` sont
  traduits (fr/en). Sans table d’accroissement (aucune source avant le
  lot 3) : « production non calculable ». Plancher
  `nemeton (>= 2026.12.11)`. *Reprise 1 (relecture)* : le statut
  `sans_second_inventaire` se lit « mode de référence calculé, sans
  réserve » ; le dénominateur du taux de fonctionnement et la source du
  taux r sont traduits (libellés du lot 1) ; un taux r par vocation à
  plusieurs valeurs s’affiche en fourchette min – max ; « net de la
  mortalité naturelle » seulement en mode mesuré (en référence : « brut,
  arbres sains (table de référence) ») ; plus de lecture d’un champ
  `source_table` que le cœur ne rend pas ; statut indicatif sans raison
  sans tiret seul ; avertissements du lot 1 non relayés deux fois. Tests
  sur les retours réels de `production_valeur()` (fixtures
  enregistrées).

## nemetonshiny 2026.12.5 (2026-12-12)

Résumé : l’onglet « Valeur & risque » dit juste et en français ce que
rend le cœur (mission 231). Il demande toujours le cœur **nemeton \>=
2026.12.8** ; avec nemeton 2026.12.10, la réévaluation n’entre plus dans
l’identité du compte d’actifs (correctif du lot 1).

- **Valeur & risque : l’onglet dit juste et en français ce que le cœur
  rend** (mission 231).
  1.  Poste de repli : « Des flux du sommier n’ont pas de poste dédié :
      ils ont été rabattus sur un poste existant », avec « A rabattu sur
      B » quand le cœur le dit, sinon la liste des postes. (2) Le paquet
      de flux est lu **une seule fois** (`.vr_lire_paquet()`), tous ses
      avertissements sont collectés (plus d’`ugf_sans_lien` dans la
      console) et le paquet lu est passé au cœur. (3) Les six classes à
      détail (unités inconnues, flux hors période, placettes rattachées,
      placette déplacée, années ramenées, unités sans lien) affichent
      leurs nombres et listes **en français**, sans le texte anglais du
      cœur ; format inattendu : traduction seule. (4) « Euros constants
      de N » dit l’année réellement utilisée quand des années ont été
      ramenées à la dernière publiée. (5) Un seul inventaire : texte de
      fourchette propre (capital à la fin seul), sans t0 « inconnu » ni
      variation.

## nemetonshiny 2026.12.4 (2026-12-10)

Résumé : cycle de développement `2026.12.3.9000`. Il demande toujours le
cœur **nemeton \>= 2026.12.8**. La boîte « Lancer tous les calculs »
tient sur une ligne par étape (mission 219), le libellé de l’étape
Indicateurs annonce ce que l’étape calcule (mission 220), et le panneau
dit « B5 non calculable : pas de nuage de points » quand le projet n’a
pas de nuage LiDAR (mission 222).

- **Rapport de « Tout calculer » : B5 sans nuage de points** (mission
  222). Quand B5 est vide parce que le projet n’a pas de nuage LiDAR
  (`.b5_status` = `skipped_no_lidar`), l’étape Indicateurs ajoute « B5
  non calculable : pas de nuage de points » (en : « B5 not computable:
  no point cloud »). La liste des indicateurs et le libellé de la
  mission 220 ne changent pas : le nuage est téléchargé pendant le
  calcul, la liste ne peut pas le savoir avant.

- **Mission 219** : dans la boîte « Lancer tous les calculs », la liste
  des étapes et le sélecteur de profil prennent la largeur pleine de la
  boîte ; chaque étape tient sur une ligne. Libellés, ordre et cases
  cochées inchangés.

- **Étape « Indicateurs » : le libellé annonce ce que l’étape calcule**
  (mission 220). « Indicateurs (N indicateurs, F familles) » compte
  désormais la liste de `list_available_indicators()` du projet, la même
  que le total du panneau « Calcul en cours… », et non plus les seules
  colonnes déjà présentes dans les données (35 présentes pour 37
  attendues).

## nemetonshiny 2026.12.3 (2026-12-08)

Résumé : cycle de développement `2026.12.2.9000`. Il demande le cœur
**nemeton \>= 2026.12.8**. L’onglet **« Valeur & risque »** tient sur un
vrai projet : un projet à un seul inventaire donne un bilan
(`sans_second_inventaire`) ; les placettes sans unité de gestion sont
rattachées par la géométrie des tènements, sans toucher
`field_data.gpkg` ; on choisit les campagnes t0 et t1, et un mauvais
ordre est refusé avec un message clair ; un sommier refusé dit sa cause
; l’export de sommieR s’importe aussi d’un dossier (missions 203 et
206). Les nouveaux messages du cœur sont traduits : bilan indicatif
quand l’indice des prix ne couvre pas encore une année, fourchette
calculée sur les écarts par placette quand les placettes sont les mêmes
aux deux dates, unités du sommier non reliées au projet, flux hors
période, placettes rattachées à l’unité unique.

Limites connues : - les 30 m au-delà desquels une placette « commune »
est dite déplacée sont une valeur provisoire du cœur ; - l’essai sur un
projet réel avec placettes et sommier reste à faire.

### Mission 206 — Valeur & risque : ce que dit nemeton 2026.12.8

- Plancher `nemeton (>= 2026.12.8)`.
- **Six avertissements traduits par classe** : flux d’une UGF inconnue
  de l’inventaire, flux partiellement hors période, placettes rattachées
  à l’UGF unique, placette déplacée entre campagnes, années de déflateur
  ramenées à la dernière année publiée, unités du sommier non reliées au
  projet (avertissement d’import). Le cœur n’expose aucun champ
  structuré : la traduction est suivie du message du cœur entre
  parenthèses (nombres, identifiants, années).
- **Raison de statut** `deflateur_annee_non_publiee` expliquée, y
  compris pour `sans_second_inventaire`.
- **Motifs d’écart** `hors_ugf` et `ugf_inconnue` traduits.
- **Fourchette** : une phrase dit si elle est calculée sur les écarts
  par placette (appariée) ou sur deux échantillons indépendants ; champ
  absent = rien.

### Mission 203 — Valeur & risque sur un vrai projet

- **Un seul inventaire** : la date de calcul est le 31 décembre de la
  dernière année du déflateur du cœur (`lire_deflateur_ipc()`), plus
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html) ; le cas
  `sans_second_inventaire` devient atteignable.
- **Placettes sans `ug_id`** : la géométrie des tènements est passée au
  cœur par une copie temporaire du GeoPackage avec une couche `ugf` ;
  `field_data.gpkg` n’est jamais modifié. La liste des éléments écartés
  s’affiche aussi quand l’inventaire est vide.
- **Choix des campagnes** : sélecteurs t0 et t1 (défaut : dernière
  campagne et précédente), transmis à `inventaire_depuis_projet()`.
  Plancher `nemeton (>= 2026.12.7)`.
- **Avertissements et causes** : avertissements du bilan et de l’import
  traduits par classe de condition (repli sur le message brut) ; un
  import refusé affiche la cause du cœur.
- Cache de `.vr_placettes()` : la clé inclut l’empreinte des tènements
  et les campagnes.
- Import de l’export sommieR : le service accepte aussi un dossier ;
  l’écran demande de zipper le dossier (Shiny ne dépose pas de dossier
  sans composant dédié, choix tranché sous délégation).
- Reprise après relecture : l’ordre des campagnes (t0 strictement avant
  t1) est validé avant tout appel au cœur, avec un message clair ; les
  sélecteurs restent visibles quand l’inventaire est en erreur (liste
  mémorisée par projet) et l’erreur disparaît au changement de choix ou
  de projet. Un sommier refusé pour une classe `nemeton_vr_contrat_*`
  affiche le message du cœur. Un dossier importé avec un lien symbolique
  est refusé (aucun lien suivi) ; un dossier refusé n’a plus « zip »
  pour cause ; la copie temporaire du GeoPackage est supprimée après
  usage ; les avertissements `tva_inconnue`, `inventaire_vide` et
  `flux_hors_periode` sont traduits.
- Hors mission : t1 en 2026 ; correspondance des `id_ugf` entre sommieR
  et le projet.

## nemetonshiny 2026.12.2 (2026-12-07)

Résumé : cycle de développement `2026.12.1.9001` à `.9003`. Il demande
le cœur **nemeton \>= 2026.12.6**. **Changement cassant :** le cache des
couches de chaque projet se range par méthode (`fast/`, `fordead/`,
`icd/`, `reconfort/`). La migration se fait une seule fois, à
l’ouverture du projet ; elle est reportée en lecture seule (missions 189
et 193). Ce que la release apporte : - un **nouvel onglet « Valeur &
risque »** (spec 076, lot 1). Il montre le capital sur pied à t0 et t1,
le bilan de gestion tiré du sommier, avec ses statuts et sa fourchette
d’échantillonnage. L’inventaire est lu dans les placettes du projet, et
l’export de sommieR s’importe en `.zip` après validation par le cœur
(missions 184, 185 et 198) ; - un **suivi sanitaire** plus lisible :
quatre surfaces par liste, une liste par onglet, tous les bandeaux sous
la barre latérale, et des graphiques liés à la source Sentinel-2 de la
carte (missions 146, 147, 186, 187 et 190) ; - **« Tout calculer »**
saute les étapes déjà à jour (missions 163 à 165) ; - RECONFORT et
FORDEAD tournent par défaut avec le **moteur natif** (mission 159), et
l’inventaire vidéo propose une **campagne de calibration du LiDAR**.

Limites connues : - les campagnes t0 et t1 sont affichées, mais on ne
peut pas encore les choisir (mission 200 de nemeton) ; - le plafond
d’import du sommier, 200 Mo, est provisoire ; - l’essai sur un projet
réel avec placettes et sommier reste à faire.

### Mission 198

- **Import du sommier durci (suite des mineurs de la relecture de la 185
  ; choix tranchés sous délégation, réversibles).** (1) Plafond de
  taille décompressée `sum(unzip(list = TRUE)$Length)` : 200 Mo par
  défaut, option `nemetonshiny.sommier_max_mo` ; valeur provisoire à
  figer après le premier vrai export de sommieR ; refus traduit avant
  toute écriture. (2) Les avertissements de `lire_paquet_flux()` sont
  recueillis et montrés après l’import (qui reste accepté). (3)
  `__MACOSX/` et `._*` sont ignorés, pas refusés. (4) L’import de
  l’inventaire CSV reçoit `deny_if_readonly` ; les deux boutons d’import
  sont désactivés en lecture seule (rendus par `renderUI`, sans
  shinyjs). (5) Les dossiers `.sommier_import_*` laissés par un import
  interrompu sont nettoyés à l’ouverture du projet dans l’onglet, s’ils
  ont plus de 10 min (pour épargner un import en cours dans une autre
  session). (6) Plancher `nemeton (>= 2026.12.6)`
  (`bilan_valeur_risque()`, `inventaire_depuis_projet()`,
  `valider_inventaire_vr()`). (7) Correction de la seule mention périmée
  de l’entrée de la 184 : « transport : mission 16 » devient « transport
  : voir la mission 185 ».

### Mission 185

- **Transport du sommier « A + B » (décision de l’orchestrateur sous
  délégation, 2026-12-07, réversible ; C écarté).** A : dépôt manuel
  dans `<projet>/sommier/` reste valable. B : onglet « Valeur & risque
  », volet « Importer le sommier » : un `.zip` exporté par sommieR est
  extrait dans un dossier de travail voisin, validé par
  [`nemeton::lire_paquet_flux()`](https://pobsteta.github.io/nemeton/reference/lire_paquet_flux.html),
  puis REMPLACE `<projet>/sommier/` par renommage (ancien paquet gardé
  jusqu’à la réussite, restauré en cas d’échec). Paquet invalide,
  archive sortant du dossier (zip-slip) ou cœur sans `lire_paquet_flux`
  : message traduit, rien n’est modifié. Lecture seule : import refusé
  avec message. `chemin_paquet_flux()` reste le point d’entrée ;
  `importer_paquet_flux()` est l’unique helper d’acquisition. Le dossier
  de travail transitoire est créé dans le dossier du projet (même
  volume, pour un renommage atomique) et supprimé en sortie. Tests :
  `test-service_valeur_risque_sommier.R`.

### Mission 184

- **Reprise (décision de Pascal « c »)** : l’inventaire vient par défaut
  des placettes du projet (conversion dans le cœur, mission 191 ;
  fonction résolue à l’exécution, message traduit tant qu’elle manque) ;
  en plus, import d’un CSV spec 076 § 7, avec choix du t0 et du t1 dans
  l’onglet. `sans_flux_en_periode` : bilan sur flux nuls, panneaux
  visibles. NA affiché « inconnu » ; cœur sans `bilan_valeur_risque()` :
  message « mettre à jour nemeton » ; NDP tout NA sans Inf ; séparateurs
  selon la langue. Tests : `test-mod_valeur_risque_mission184.R`.

- **Nouvel onglet « Valeur & risque »** (spec 076 de nemeton, lot 1,
  Annexe A n° 15) : Capital (valeurs début/fin de période et répartition
  par UGF/essence/classe), taux affiché avec sa source (vocation ou
  propriétaire) et saisissable, prix par essence avec source, année, «
  prix réel estimé » et « provisoire » (champ de saisie par essence),
  bilan avec ET sans aide côte à côte, fourchette à 95 % quand
  l’inventaire est par échantillonnage, euros constants (série, source,
  année de base), affouage et investissements durables à part, qualité
  du sommier (entrées reprises, NDP). Sans sommier : Capital seul ; un
  seul inventaire : solde de trésorerie (jamais appelé bilan). Le calcul
  ne part que du bouton « Calculer ». Un NA s’affiche « inconnu »,
  jamais 0 €. Erreurs du cœur traduites par i18n (jamais le texte brut).

  - `R/mod_valeur_risque.R` (module), `R/service_valeur_risque.R` (seul
    appel à
    [`nemeton::bilan_valeur_risque()`](https://pobsteta.github.io/nemeton/reference/bilan_valeur_risque.html)),
    60 clés `valeur_risque_*` + `tab_valeur_risque`, onglet branché dans
    `app_ui.R` / `app_server.R`. Statut privé/public tiré de l’origine
    des prix P4 (une seule source).
  - Inventaire : placettes du projet (`data/field_data.gpkg`) via
    [`nemeton::inventaire_depuis_projet()`](https://pobsteta.github.io/nemeton/reference/inventaire_depuis_projet.html)
    avec le tarif Schaeffer IFN ; en plus, import d’un CSV spec 076 § 7
    validé par `valider_inventaire_vr()` (refusé s’il manque : « mettez
    à jour nemeton »). Sommier cherché dans `<projet>/sommier/`
    (transport : voir la mission 185). Clés i18n `valeur_risque_*`
    (tests de la 183) et non `vr_*` (fiche).

- **Troisième et quatrième passages** : campagnes retenues par le cœur
  AFFICHÉES (dates de t0 et t1, sans choix : le cœur n’accepte pas
  encore `campagne_t0`/`campagne_t1`, brief à émettre) ; `t0` par défaut
  « placettes » quand le cœur en rend un ; SER lue dans
  `data/ugf_ser.rds` (`ensure_ugf_ser()`), sinon `localiser_ser()`,
  repli « niveau France » annoncé à l’écran ; UGF tirées des tènements
  du modèle UG ; statut du bilan et raisons de l’indicatif traduits ;
  message traduit par cause d’erreur du cœur (inventaire ambigu, surface
  d’UGF manquante, tarif manquant, inventaire introuvable) au clic sur «
  Calculer » ; import sans validateur du cœur : « mettez à jour nemeton
  » ; notification de lancement en lecture seule (mission 193, clé
  `s2_mig_lancements_ro`).

- Terrain : un projet réel avec placettes (`data/field_data.gpkg`) et
  sommier, à nommer par Pascal (Couchey n’a pas de placettes).

### Mission 193

- **Suite de la 189 (deux mineurs de la relecture).** (1)
  `.reconfort_cache_dir_coeur()` passe réellement par
  `nemeton::s2_dossier_methode(couches, "reconfort")` : la phrase
  RECONFORT de l’entrée 189 (« (6) ») est corrigée en ce sens ; un test
  par binding simulé distingue ce chemin d’un chemin composé à la
  main. (2) **Décision de l’orchestrateur** : projet en lecture seule
  (`lecture_seule`) → `.source_s2_lancement_bloque()` rend TRUE, comme
  l’annonce le message FR/EN existant (« les lancements … sont
  désactivés ») ; l’entrée 189 disait le contraire (« ne bloque pas »),
  celle-ci la remplace. Tests : `test-source_s2_dossier_par_methode.R`.

### Mission 189

- **Un dossier par méthode dans `cache/layers`, migration des projets à
  l’ouverture** (suite de la 188 du cœur, `nemeton >= 2026.12.5`).
  Nouvelle organisation : `fast/` (`alert_<s>`, `alert_mask_<s>`),
  `fordead/<s>`, `reconfort/<s>` (+ fichiers communs, ex. masque OSO, à
  la racine de `reconfort/`), `icd/<s>` ; les bandes brutes
  `sentinel2_<s>` restent à la racine.
  - **Lecture et écriture** : `.source_s2_dossier_de()` compose le
    chemin par
    [`nemeton::s2_dossier_methode()`](https://pobsteta.github.io/nemeton/reference/s2_dossier_methode.html)
    (jamais à la main). Tant que le projet n’est pas migré (pas de
    marqueur du cœur, nouveau dossier absent), l’ancien emplacement
    reste lu ; ICD (`.icd_dossier_effectif()`) suit la même règle.
  - **Migration** : à l’ouverture, après celle par source (mission 109),
    [`nemeton::s2_migrer_dossiers_methode()`](https://pobsteta.github.io/nemeton/reference/s2_migrer_dossiers_methode.html)
    — par **déplacement**, jamais par copie, journal reprenable, aucun
    recalcul. Ses lignes s’ajoutent au journal lisible
    `cache/layers/migration_source_s2_journal.json`. Un conflit, un
    dossier occupé, un lien ou un échec : état « incomplet »,
    avertissement persistant, lancements bloqués, rien d’écrasé. Projet
    déjà migré : rien.
  - Tests : `test-source_s2_dossier_par_methode.R` (faux projet aux
    anciens noms, déjà migré, conflit, ICD).
  - **Reprise après relecture** : (1) le journal lisible n’est plus
    écrasé : les lignes de la 109 restent, celles de chaque ouverture
    s’y ajoutent (`.source_s2_journal_ajouter()`) ; (2)
    `.icd_dossier_effectif()` passe par
    [`nemeton::s2_dossier_methode()`](https://pobsteta.github.io/nemeton/reference/s2_dossier_methode.html)
    seulement pour `…/icd/<source>`, le comportement d’avant ailleurs
    ; (3) dossier non inscriptible : état `lecture_seule` (« migration
    reportée », message FR/EN), jamais « erreur », lecture à l’ancien
    emplacement ; (4) dossier occupé puis repris : testé ; un conflit
    nomme le dossier dont l’ancien contenu reste sur le disque sans être
    affiché ; (5) le journal de migration est exclu de
    `.cle_etape_indicateurs` ; (6) `.reconfort_cache_dir_coeur()` par
    `s2_dossier_methode()` ; (7) test de lecture de bout en bout (ICD,
    RECONFORT) après migration.

### Mission 187

- **Suivi sanitaire : les graphiques lisent la même source Sentinel-2
  que la carte affichée, et la disent.** Inventaire (vue, graphique,
  source lue avant → après) :
  - **FAST, alertes** : la fenêtre de tendance d’un pixel lisait déjà
    les bandes de la carte (`bandes_r`), mais la ligne « Source » lisait
    le masque dans la source *déclarée* ; elle lit maintenant la source
    des bandes réellement utilisées (repli signalé) et la fenêtre d’un
    pixel porte la même ligne.
  - **FAST, carte pixel** : ni carte ni fenêtre ne disaient leur source
    ; ligne « Source » sous la carte et dans la fenêtre (mêmes bandes,
    un seul `bandes_r`).
  - **FORDEAD, RECONFORT** : la série d’un pixel était demandée à la
    source *déclarée* ; elle l’est à la source *lue de la carte*
    (`.source_s2_de_carte()`), et une série d’une autre source est
    refusée avec le message `s2_pas_de_serie` (jamais l’autre source à
    la place). Ligne « Source » déjà présente sous la série, inchangée.
  - **ICD** : la fenêtre des deux graphiques d’un pixel porte la ligne «
    Source » ; la comparaison avec FAST ne bascule plus sur l’autre
    source (`.source_s2_bandes_de_source()` sans repli) : sans scène
    dans la source de la carte, un message.
  - `.source_s2_info_projet()` : sans métadonnées de run, l’étiquette
    suit la source lue, plus le défaut de la méthode. Rien ne change au
    calcul, aux caches ni au choix de source du projet. Tests :
    `test-source_s2_graphiques_suivent_carte.R`.
  - **Reprise après relecture** : (1) RECONFORT/FORDEAD, run replié
    THEIA → Sen2Cor : le manifeste en mémoire ne dit pas sa source, la
    série était refusée à tort ; la source de la carte est maintenant
    celle que la ligne de la carte affiche
    (`.source_s2_info_projet()$lue`), et la ligne de la série est la
    **même info** que sous la carte (« Sen2Cor (THEIA indisponible)
    »). (2) Comparaison ICD/FAST : ligne « Source » sous le tableau ;
    sans scène dans la source de la carte, message propre au tableau
    (clé `icd_cmp_sans_scene`, sans le mot « série »). (3) **Décision de
    l’orchestrateur, FAST** : THEIA choisi mais sans bandes THEIA, la
    carte et le graphique montrent Sen2Cor **avec la mention de repli**,
    au lieu de refuser (le graphique suit la carte, la source se voit
    partout). (4) `R/mod_monitoring_pixel_map.R` est **hors du
    périmètre** de la fiche : touché car c’est la seconde vue FAST à
    graphique d’un pixel et elle ne disait aucune source ; changement
    minimal (un `bandes_r` partagé et la ligne « Source »). Tests :
    `test-source_s2_graphiques_repli_vues.R` (testServer : run replié,
    clic pixel, RECONFORT et FORDEAD ; série d’une autre source
    refusée), `test-mod_monitoring_icd.R`.
  - **Seconde reprise (B1)** : RECONFORT après un repli, quand un ancien
    run THEIA de la même zone existe. `.source_s2_meta_projet()`
    trouvait d’abord l’ancien `run_meta.json` de `reconfort_theia/` : la
    ligne disait THEIA et le clic lisait la série de l’ancien run.
    Maintenant : avec un résultat en mémoire (ou un run affiché), le
    `run_id` décide (la carte, la ligne et la série suivent CE run,
    `run_effectif_r`) ; sans `run_id`, pour RECONFORT et FORDEAD, le run
    le plus récent de la zone l’emporte, toutes sources confondues
    (`.source_s2_mtime_meta()`) ; FAST et ICD gardent « déclarée d’abord
    ». **Débord de périmètre déclaré, justifié** : cette correction
    touche le helper de la mission 109 et la ligne sous la carte. Tests
    : testServer RECONFORT et FORDEAD avec un ancien `run_meta` THEIA à
    côté du run Sen2Cor frais ; carte, ligne et série disent « Sen2Cor
    (THEIA indisponible) ». Retrait des tests qui cherchaient une chaîne
    dans le code source (couverts par les testServer).

### Mission 190

- **Suivi sanitaire : plus aucun bandeau au-dessus des cartes, tous sous
  la barre latérale gauche** (conteneur `monitoring-bandeaux-sidebar`,
  suite de la mission 146). Inventaire : `db_status` (état de la base),
  le bandeau FAST (`banner` : erreur, avertissement, zone saine) et le
  bandeau ICD (`bandeau` : poids modifiés). FORDEAD, RECONFORT, carte
  pixel et séries n’en avaient pas au-dessus de leur carte (leurs
  messages sont des surcouches sur la carte, les lignes « Source » et le
  bandeau bleu de résolution restent sous la carte, mission 113). Les
  modules FAST et ICD exposent désormais leur bandeau (`banner`,
  `bandeau` dans leur retour) et le parent le rend dans la barre
  latérale, **seulement quand la vue est active** ; classes, textes et
  conditions inchangés. Le `leafletOutput` de FAST reste indépendant de
  tout `renderUI`. Tests : `test-mod_monitoring_bandeaux_sidebar.R`
  (aucun `uiOutput` ne précède un `leafletOutput` dans la zone
  principale).
- **Reprises de la relecture de la 186 (ICD)** :
  - la comparaison ICD ↔︎ FAST reste calculée sur `_tot` ; quand la
    surface affichée est une autre strate, elle porte la mention «
    Calculée sur la surface totale » (clé `icd_cmp_surface_totale`) ;
  - **le plan de validation ICD suit désormais la strate choisie, comme
    FAST** (sélection = strate, calcul et lecture sur `_tot`) ;
    verrouillé par un test ;
  - changer de langue ne remet plus les listes de zones sur « Surface
    totale » : la sélection courante est gardée tant que les ids
    proposés sont les mêmes (`.selection_conservee()`, sélection isolée
    dans l’observateur) ;
  - strate sans aucun pixel ICD : état « Aucun pixel ICD sur cette
    surface » (sur le modèle de l’état de la mission 022), pas
    d’`addRasterImage` d’un raster entièrement NA ; un clic hors de la
    strate est ignoré avec un message (`icd_clic_hors_strate`). Tests :
    `test-mod_monitoring_icd_reprises190.R`.

### Mission 186

- **Suivi sanitaire : les listes de zones (FAST, FORDEAD, RECONFORT) ne
  proposent plus que quatre surfaces** — « Surface totale », « Surface
  mixte », « Surface feuillus », « Surface résineux », dans cet ordre —,
  reconnues par le suffixe `_tot`/`_mix`/`_feu`/`_res` du nom de zone
  (`.zone_choices_strates()`). Strate absente : non listée ; autre zone
  : écartée ; l’ICD propose les quatre surfaces comme FAST (voir
  l’extension ci-dessous). Valeurs (id) et présélection `_tot`
  inchangées, calculs inchangés. Quatre clés i18n `zone_liste_surf_*`.
  Tests : `test-zone_choices_strates.R`.
  - **Extension (demande de Pascal du 2026-12-06) : l’ICD propose les
    quatre surfaces, comme FAST.** Le calcul reste TOUJOURS sur `_tot`
    (`icd_zone_id`) ; la strate choisie (`icd_strate_id`) ne fait que
    découper l’affichage : carte découpée au polygone de la strate
    (`.icd_clip_strate()`, sur le modèle de
    `raster_rv`/`raster_r`/`aoi_r` de FAST) et comptes « pixels sans ICD
    » recalculés sur la strate. Changer de strate ne recalcule rien. La
    comparaison avec FAST reste calculée par le cœur sur `_tot` (non
    découpée).
  - **Fenêtre des graphiques d’un pixel ICD : bouton plein écran**
    (`arrows-fullscreen`, en haut à droite, comme FAST et FORDEAD),
    règle CSS qui agrandit les deux graphiques, clé
    `icd_pixel_plein_ecran`. Tests : `test-mod_monitoring_icd_strate.R`.

### Mission 165

- **« Tout calculer » saute aussi les étapes déjà à jour :
  `indicateurs`, `sante_fast`, `sante_fordead`, `sante_reconfort`,
  `sante_icd`, `ia_synthese`, `ia_plan`.** Même mécanisme que les
  missions 163 et 164 (`R/utils_etape_a_jour_sante_ia.R`, clés dans
  `<projet>/cache/etapes/`) : clé effacée à chaque lancement (bouton
  compris), écrite après un succès sans dégradation seulement, bouton
  qui recalcule toujours, case « Forcer » respectée, pas de durée de
  validité. Aucune clé d’API dans aucune clé.
  - `indicateurs` : parcelles/UGF de `data/` (liste blanche, les sorties
    d’autres étapes comme `comments.json` n’y sont pas), couches de
    premier niveau de `cache/layers/` + nuage LiDAR (taille ; les
    dossiers des moteurs santé sont exclus), métadonnées lues par le
    calcul (SUFOSAT, LST, forêt ancienne, production IFN, ONF),
    interrupteurs CHM, versions des moteurs. Clé posée **après** le run
    (les couches ont pu être téléchargées pendant) et seulement si
    `indicators_failed == 0`. Le cache du cœur (`skip_cached`) évite
    déjà les re-téléchargements ; la clé évite en plus le recalcul.
  - Santé (dépend du temps) : la clé porte la **fin effective** de la
    période (`min(fin, dernière scène Sentinel-2 de l'emprise)`), pas la
    date du jour, et la date de cette dernière scène. Elle est obtenue
    par **une seule requête STAC**
    ([`nemeton::stac_search_s2`](https://pobsteta.github.io/nemeton/reference/stac_search_s2.html)
    sur les 60 derniers jours, 30 s maximum) : légère, donc faite.
    Réseau coupé, aucune scène ou erreur : pas de clé, l’étape
    recalcule.
  - `sante_fast` : zone, période effective, source S2, calibrages FAST.
    `sante_fordead` : zone, périodes d’apprentissage et de suivi, seuil
    d’anomalie, source S2. `sante_reconfort` : zone, année S2 (saison
    close : pas de nouvelle scène à attendre, donc pas de STAC), source
    S2. `sante_icd` : zone, poids, BD Forêt, couches SUFOSAT, source S2,
    dernière scène, **chaînée sur l’identité du calcul de `sante_fast`**
    (l’ICD lit le cache S2 de FAST). `sante_zone` n’est pas touchée.
  - `ia_synthese` / `ia_plan` : clé = empreinte des invites **réellement
    envoyées** (système + utilisateur : scores, contexte RAG, profil,
    langue, commentaires de la synthèse pour le plan), fournisseur et
    modèle. Invites identiques : aucun appel payant. Pas de clé si une
    famille a échoué ou a été sautée (synthèse) ou si la réponse du plan
    est partiellement illisible. Le plan est chaîné sur la synthèse par
    construction (il lit ses commentaires). Une synthèse regénérée à
    scores égaux mais texte différent invalide le plan.
  - Règle d’arrêt : une étape dont la clé n’est pas calculable (pas de
    scène STAC, amont sans clé) recalcule. `sante_fordead` en « hors
    calibration » ne pose pas de clé.
  - **Reprise de relecture** : (B1) pas de clé santé sur un run dégradé
    (`repli_sen2cor`, `causes_repli`, avertissements, aucune scène) ;
    (B2) pas de clé `indicateurs` si une couche n’a pas pu être
    téléchargée (témoin posé par `start_computation`), si une erreur/un
    indicateur en échec est signalé, ou si une colonne d’indicateur est
    entièrement NA ; l’étape relancée par « Forcer » **ou parce que sa
    clé a changé** recalcule **tous** les indicateurs (`recalculer` →
    `compute_all_indicators(reprendre = FALSE)`, côté app, cœur intact)
    ; la reprise ne sert qu’à une relance sans clé (après échec) ; (B3)
    dernière scène cherchée dans le catalogue de la source du projet
    (THEIA → `muscate`, Sen2Cor → `cdse`, `pc`) ; (m1) recherche STAC
    limitée à 8 s, dépassement = pas de clé ; (m2) clé des indicateurs
    écrite avec les métadonnées du projet calculé ; (m3) fin de période
    antérieure à la dernière scène : la scène n’entre pas dans la clé ;
    (m4) une famille sans colonne d’indicateur n’empêche plus la clé de
    la synthèse (seuls les échecs l’empêchent).
  - Tests : `test-utils_etape_a_jour_sante_ia.R`. Le branchement dans
    les modules (`mod_home`, `mod_monitoring`, `mod_synthesis`,
    `mod_action_plan`) n’a pas de test de session propre (modules
    lourds) : verrouillé par des tests de présence, à confirmer par un «
    Tout calculer » réel deux fois de suite.

### Mission 164

- **« Tout calculer » saute aussi les étapes reGénération déjà à jour :
  `regen_annees`, `regen_gel`, `regeneration`, `regen_climat`.** Même
  mécanisme que la mission 163 (clés dans
  `R/utils_etape_a_jour_regen.R`, ordre : clé effacée au lancement,
  écrite après succès seulement, bouton de l’onglet qui recalcule
  toujours, case « Forcer » respectée, `ETAPE_VERSION_LOGIQUE` par
  étape). Entrées lues dans le code, étape par étape :
  - `regen_annees` : emprise, fichier E-OBS `tx` du cache global
    (taille + mtime), fenêtre d’années E-OBS (elle avance chaque janvier
    : péremption naturelle, sans durée de validité), versions des
    paquets. Les deux années détectées sont gardées avec la clé :
    l’étape sautée les rend aux champs et à l’aval.
  - `regen_gel` : emprise, années effectives, fenêtre jour-de-l’année,
    rayon de contexte, MNT, versions (dont `meteoland`), sans chaînage
    sur `regen_annees` (son seul résultat, les deux années, est déjà
    dans la clé : une détection qui rend les mêmes années ne relance
    rien). Sautée, elle reporte la couche R7 gardée (`r7.gpkg`) sur le
    résultat courant par `.regen_attach_r7()`. Pas de clé si R7 n’est
    pas `calculated`.
  - `regeneration` (moteur) : emprise + `ug_id`, années effectives, les
    champs de configuration réellement lus par le moteur (type de forêt,
    forçage, réserve utile, profondeur d’enracinement, LAI max,
    débourrement, chute des feuilles, résolution), mosaïque et dalles
    LiDAR, dossiers `lidar_mnt`/`lidar_mnh`, état de la clé CDS
    (vrai/faux, jamais la clé) ; sans chaînage sur `regen_annees`. **Pas
    de clé si le moteur rend un avertissement ni si microclimf a été
    sauté par repli** (grille LiDAR ou clé CDS absente : pas de
    `sensibilite` dans `cached`). La construction de la configuration
    est extraite (`.cfg_moteur_regen()`) pour servir au lancement ET à
    la clé.
  - `regen_climat` : une clé par source (E-OBS, CHELSA, SAFRAN) :
    emprise, rayon, période, fichiers E-OBS **mensuels France** lus par
    le cœur (`eobs_<var>_mensuel_france_v33.0e.tif`), versions. Une
    carte déjà en cache **sans clé valide** (ancienne, ou entrées
    changées) est désormais recalculée par la chaîne, sans purge
    préalable (le recalcul l’écrase ; l’ancienne reste si le recalcul
    échoue) ; avant, sa seule présence suffisait. Les trois cartes à
    jour : étape sautée.
  - `regen_eobs_rr` et `regen_eobs_tg` : **pas de clé, volontairement.**
    Le téléchargement (4,3 Go par variable) est déjà évité par le cache
    global du cœur ; le reste est court et son résultat n’est pas gardé.
    Les fichiers E-OBS entrent dans la clé de `regen_annees` (tx) et de
    `regen_climat` (tx, rr).
  - Limite assumée : le moteur et le gel ne sont sautés que si
    `regen_annees` a une clé valide (calculée ou sautée) ; si E-OBS est
    indisponible et que les années sont saisies à la main, ils
    recalculent.
  - Tests : `test-utils_etape_a_jour_regen.R`. Le branchement dans
    `mod_regeneration.R` et `mod_regeneration_climat.R` n’a pas de test
    de session propre (modules lourds) : à confirmer par un « Tout
    calculer » réel.

### Mission 163

- **« Tout calculer » saute les étapes déjà à jour : desserte, typage,
  correction LiDAR, accessibilité.** Mécanisme commun
  (`R/utils_etape_a_jour.R`, `R/utils_etape_a_jour_cles.R`) : une étape
  est sautée (« Déjà à jour (calcul du … ») quand son résultat sur
  disque vient des mêmes entrées — emprise (empreinte de la géométrie),
  paramètres, versions de `foretaccess` et `nemeton`, et clé de l’étape
  amont (une desserte recalculée rend le typage périmé ; une correction
  recalculée rend l’analyse périmée quand elle utilise le réseau
  corrigé). La clé est un petit JSON `etape_cle_<étape>.json` écrit à
  côté du résultat, seulement après un succès. Le bouton de l’onglet
  recalcule toujours. Nouvelle case « Forcer le recalcul de toutes les
  étapes » (décochée) dans le panneau. Une étape qui ne peut pas
  calculer sa clé recalcule. Nouvelles clés i18n
  `pipeline_skip_etape_a_jour`, `pipeline_forcer`. Les contrôles
  `.integrite_a_jour()` et `.zones_a_jour()` sont inchangés.
- **Reprise (relecture)** : l’aval est chaîné sur l’**identité du calcul
  amont** (identifiant écrit à chaque succès + taille/mtime du fichier
  résultat), pas sur ses entrées : une desserte ou une correction
  relancée à entrées égales invalide typage et analyse. La clé du typage
  inclut les attributs lus (`P1`/`indicateur_p1_volume`, `species`,
  `ug_id`) et ignore le taux en voie « ifn » ; celle de la correction
  inclut la mosaïque LiDAR MNT et la liste (nom, taille) des dalles LAZ.
  Aucune clé n’est posée sur un résultat dégradé (avertissements de
  tuiles, `osm_statut` ≠ `ok`) ; la clé est effacée au lancement d’un
  calcul. Chaque clé embarque une **version de la logique de calcul**
  (`ETAPE_VERSION_LOGIQUE`, à incrémenter par tout correctif qui change
  un résultat ; consigne ajoutée au `CLAUDE.md`). La clé peut recevoir
  une date limite de validité (`valide_jusqu`), non utilisée pour
  l’instant. La chaîne compte **19** étapes. Seuls les statuts OSM
  d’échec (`osm_indisponible`, `osm_injoignable`, `osm_fusion_echouee`)
  empêchent la clé ; `osm_vide` et `osm_rien_a_ajouter` sont normaux. La
  clé du typage inclut l’identité de `bdforet.gpkg`.

### Mission 159

- **RECONFORT et FORDEAD : moteur natif par défaut.** Demande le cœur
  **nemeton \>= 2026.12.4** (`Imports`). Les textes RECONFORT (aide du
  mode, message d’indisponibilité, message d’arrêt demandé) ne
  présentent plus le bundle conda IOTA²/GEODES comme prérequis : le
  moteur natif R du cœur est le défaut, la voie IOTA² reste une option
  du cœur. Le message d’arrêt décrit la granularité réelle (natif :
  entre deux blocs de la carte ; IOTA² : après la classification en
  cours). Commentaires et roxygen alignés. Aucun contrôle de venv/Python
  n’existe avant un lancement FORDEAD ou RECONFORT (vérifié) : rien à
  retirer. Aucun choix de moteur ajouté dans l’interface (hors mission).
  Test `test-reconfort_moteur_natif.R`.

### Mission 147

- **Suivi sanitaire : une liste de zones par onglet.** La liste unique «
  Zone de suivi » est remplacée par une liste propre à FAST (strate du
  plan de validation ; le calcul reste sur `_tot`), FORDEAD, RECONFORT
  et ICD (zone `_tot` seule), visible uniquement dans son onglet, dans
  la barre latérale. Choisir une zone dans un onglet ne change pas celle
  des autres. Défaut : zone `_tot` du projet, comme avant ; la zone
  créée par « Enregistrer le projet comme zone » est sélectionnée
  partout. Nouvelles clés i18n `zone_liste_fast`, `zone_liste_fordead`,
  `zone_liste_reconfort`, `zone_liste_icd`.

### Mission 146

- **Suivi sanitaire : bandeaux dans la barre latérale.** Au-dessus de la
  carte, seul le bandeau « Base de suivi connectée » reste ; les
  bandeaux de migration de source Sentinel-2, de validité FORDEAD, de
  domaine de calibration RECONFORT et de surfaces des zones FAST passent
  sous le contenu de la barre latérale gauche. Mêmes sorties, mêmes
  conditions, mêmes textes ; CSS pour le repli du texte.

Demande le cœur **nemeton \>= 2026.12.3** (`Imports` :
`plan_calibration_lidar()`). Mission 141. La CI ne passera qu’après la
publication du tag du cœur.

### Nouveautés

- **Inventaire vidéo : campagne de calibration du LiDAR.** Une case «
  Campagne de calibration du LiDAR » montre trois téléversements GeoTIFF
  (types de peuplement, hauteur, hauteur potentielle facultative ; sans
  fichier de hauteur, le modèle de hauteur du projet sert), l’effort par
  strate et les bornes des classes de hauteur (« a;b;c »). Les deux
  réglages sont pré-remplis avec les défauts de
  [`nemeton::plan_calibration_lidar()`](https://pobsteta.github.io/nemeton/reference/plan_calibration_lidar.html)
  (lus dans [`formals()`](https://rdrr.io/r/base/formals.html)) et
  marqués provisoires. Le service `video_calibration_creer()` tire le
  plan par le cœur puis le passe à `creer_projet_inventaire_video()`
  avec `objet = "calibration_lidar"` et `h_pot_m`. Les avertissements du
  cœur (strate trop petite) sont affichés, ainsi que les réglages
  provisoires utilisés. Le projet QField est écrit dans
  `data/inventaire_video/calibration`, sans toucher au projet ordinaire.
- Les motifs d’alerte `calibration_non_close` et
  `calibration_coupe_recente` sont traduits.

## nemetonshiny 2026.12.1 (2026-12-02)

Résumé : cycle de développement `2026.11.6.9001` à `.9038`. Demande le
cœur **nemeton \>= 2026.12.2**. **Changement cassant** : le suivi
sanitaire range tout projet par source Sentinel-2 (mission 109, voir «
Changements cassants » plus bas) ; une version antérieure de
l’application ne lit plus un projet migré. Migrer ses projets avec le
script `pilotage/outils/migrer-projets-source-s2.R` de
nemetonplateforme, application fermée, après l’installation de cette
version.

### 2026.11.6.9038

Demande le cœur **nemeton \>= 2026.12.2** (`Imports` :
`reconfort_reprise_possible()`). Mission 133.

### Changements

- **RECONFORT : « Relancer » demande au cœur s’il peut sauter
  l’ingestion.** `skip_ingest` vient de
  [`nemeton::reconfort_reprise_possible()`](https://pobsteta.github.io/nemeton/reference/reconfort_reprise_possible.html),
  qui reçoit la source du lancement ; l’app ne lit plus
  `s2_download/extracted` ni `run_meta.json` pour cette décision
  (`.reconfort_peut_reprendre` retirée). **Nouveau comportement** : si
  le dernier run du dossier de travail vient de l’autre source, «
  Relancer » refait l’ingestion (auparavant, les scènes de l’autre
  source étaient réutilisées). Quand le cœur répond non, la raison est
  écrite dans le journal de la console, sans rien afficher de plus à
  l’écran.

## nemetonshiny 2026.11.6.9037 (en développement)

Demande le cœur **nemeton \>= 2026.12.1** (`Imports` :
`s2_migrer_dossiers_source()`, `s2_disposition_projet()`,
`s2_dossier_source()`, `reconfort_resultat_existant()`, repli étiqueté
des lecteurs). Mission 109 ; à fusionner après la mission 111
(nemetonmcp).

### Changements cassants

- **Tout projet est rangé par source** : le suivi sanitaire (FAST,
  FORDEAD, ICD, RECONFORT) lit et écrit dans `<dossier>_sen2cor` ou
  `<dossier>_theia` (`sentinel2`, `fordead`, `icd`, `reconfort`,
  `fast_alert`, `fast_alert_mask`), jamais dans l’ancienne disposition.
  L’app ne gère plus d’« ancien projet » : les branches « non migré »
  sont retirées. Les projets sont migrés par le script
  `pilotage/outils/migrer-projets-source-s2.R` de nemetonplateforme (à
  lancer après l’installation de cette version) ou, à défaut, à
  l’ouverture. **Une version antérieure de l’application ne lit plus un
  projet migré** (elle ne lit pas les dossiers suffixés).
- **Migration à l’ouverture du projet**, une seule fois par projet
  ouvert (pas à chaque réaffectation du projet), par
  `nemeton::s2_migrer_dossiers_source(force = TRUE)` ; rien n’est
  supprimé. Un toast résume les dossiers renommés ou fusionnés. Les
  dossiers laissés en place par le cœur (`inconnu`, `doublon`) sont dits
  dans le résumé (nombre et chemin du journal), sans bloquer les
  lancements ni rien supprimer. Si une méthode tourne à l’ouverture, la
  migration est remise à plus tard : l’app la retente d’elle-même, une
  seule fois, dès que la méthode se termine, et débloque les lancements
  si elle aboutit. Si elle n’aboutit pas (conflit, dossier occupé, lien,
  échec, erreur), un avertissement persistant donne le résumé et le
  chemin du journal relatif au projet
  (`cache/layers/migration_source_s2_journal.json`) et **les lancements
  du suivi sanitaire sont désactivés** : rouvrir le projet après
  correction. Jamais d’écriture dans l’ancienne disposition.
- Le marqueur de run des moteurs plafonnés est dans le dossier de la
  source (`<moteur>_<source>/engine_run.json`) ; le cache de bandes
  Sentinel-2 est `sentinel2_<source>`.

### Changements

- **La source passe toujours au cœur** (choix du projet, sinon défaut de
  la méthode,
  [`nemeton::s2_source_resoudre()`](https://pobsteta.github.io/nemeton/reference/s2_source_resoudre.html)),
  avec les chemins de cette source ; l’option
  `nemeton.dossiers_par_source` du cœur est allumée localement pour
  chaque appel et transmise aux processus enfants
  (`run_memory_capped(options =)`) ; les helpers qui devinaient `_theia`
  sont retirés.
- **Repli étiqueté** : quand le cœur sert l’autre source (FORDEAD,
  RECONFORT, masque FAST), la ligne « Source » sous la carte et sous la
  série au pixel dit « Sen2Cor — repli : THEIA (MAJA) indisponible » ou
  l’inverse ; pour FAST, quand l’étiquette du fichier contredit son
  dossier : « THEIA (MAJA) — source déclarée : Sen2Cor ». Les sources
  gardent partout le nom déjà affiché par l’app (`s2_src_theia`,
  `s2_src_sen2cor`), fenêtre RECONFORT et « Lancer en
  » compris (décisions de Pascal du 2026-12-01). Plus aucun
  [`dir.exists()`](https://rdrr.io/r/base/files2.html) devant un appel
  du cœur (plan de validation, carte RECONFORT, carte FORDEAD).
- **RECONFORT : demander avant de relancer.** Si un résultat existe pour
  la zone, l’année et la source, une fenêtre propose Annuler, Afficher
  l’existant (charge ce run sans calcul) ou Relancer (avec
  `skip_ingest = TRUE` si les scènes du dossier de travail sont encore
  là, pour la bonne année). Si seule l’autre source a un résultat, la
  fenêtre le dit et propose « Lancer en
  » sans afficher l’autre. Date en heure de Paris. Le lancement enchaîné
  (Tout calculer) ne demande pas.
- Correction : la comparaison FAST/ICD lisait le cache d’alerte
  (`fast_alert`) au lieu du cache de bandes ; elle lit le cache de
  bandes de la source de FAST.
- Clés i18n `s2_lue_*`, `s2_mig_restes`, `s2_mig_*`,
  `reconfort_existant_*`, `reconfort_btn_*`, `mois_01` à `mois_12`,
  `date_paris_fmt`. Tests : `test-source_s2_dossiers_par_source.R`. Note
  d’alignement : `pilotage/notes/109-alignement-dossiers-source.md`.

## nemetonshiny 2026.11.6.9036 (en développement)

Demande le cœur **nemeton \>= 2026.11.56** (`Imports` :
`p4_actions_candidates()`, `p4_options()`, `p4_prioriser()`,
`p4_contexte_llm()`, `p4_regles_actions()`). Aucun changement cassant
(missions 105 et 119 ; `p4_capital` du cœur 2026.11.56 pour le recalcul
de P4 depuis des prix).

### Changements

- **Écran « Prix du bois sur pied (P4) »** (mission 119) : dans l’onglet
  UGF, sous la vocation, une fenêtre liste les essences du projet, avec
  un prix en €/m³ saisissable et, par ligne, la catégorie (colonne
  propre, « moyenne » comprise, classes de diamètre ONF traduites), la
  source avec sa page, l’année et la licence. « Pré-remplir » prend la
  forêt privée (France Bois Forêt 2025) ou la forêt publique (ONF,
  automne 2024, `total` ou classe de diamètre) par
  [`nemeton::p4_prix_par_essence()`](https://pobsteta.github.io/nemeton/reference/p4_prix_par_essence.html)
  et ne remplit que les cases vides ; une essence sans référence reste «
  à saisir », une correspondance approchée (laricio → PINI) est
  signalée. Enregistré dans `metadata$p4_parametres$prix` (`provisoire`,
  `par_essence`, `origine`), P4 se recalcule. Prix validés côté service
  (nombre, au moins 0, fini) ; un refus est une clé i18n, jamais le
  texte anglais du cœur. Le bouton Enregistrer est désactivé pendant
  l’opération. Demande le cœur **nemeton \>= 2026.11.56** : avec la
  2026.11.55, `p4_calculer()` rendait `p4_err_generique` une fois les
  prix posés (ruine en échec, synthèse sans capital), corrigé par
  `p4_capital` du cœur. Les libellés d’essence sont français : le cœur
  ne fournit pas encore `libelle_en`. La lecture de
  `p4_prix_essences.csv` du cœur est isolée dans
  `.p4_prix_correspondance()`, à remplacer par l’API cœur (mission 122).
  Un projet sans prix se charge à l’identique.
- **Suivi sanitaire : onglet « Plan de validation ICD »** (mission 116),
  en mode ICD, sur le modèle des plans FAST, FORDEAD et RECONFORT :
  tirage `nemeton::create_validation_sampling_plan(source = "ICD")` sur
  la couche `niveau` de l’ICD de l’année choisie dans l’onglet ICD (lue
  sur la zone `_tot`, découpée à la strate), classes 3 et 4 en
  validation et 0 en témoin par défaut, libellés des niveaux
  `icd_niv_*`, pondération uniforme seulement, mêmes exports (QGIS,
  persistance). Sans ICD calculé, message invitant à lancer l’ICD. Clés
  i18n `validation_sampling_title_icd`, `validation_icd_annee_fmt`,
  `validation_no_icd_*`. Demande le cœur \>= 2026.11.55.
- **Suivi sanitaire : l’onglet ICD affiche les messages d’attente des
  autres cartes** (mission 114) : chargement de la carte (pastille sur
  la carte), calcul du graphique au clic sur un pixel et calcul de la
  comparaison avec FAST, tous affichés avant le travail long et retirés
  à la fin, y compris en cas d’erreur. Clé i18n `icd_carte_chargement`.
- **Suivi sanitaire : la ligne Source et le bandeau bleu d’information
  passent sous la carte** (mission 113) dans Alertes FAST, Carte FAST,
  Carte FORDEAD, ICD et Carte RECONFORT (ordre : carte, bandeau bleu,
  Source). Les bandeaux d’avertissement ou d’erreur restent au-dessus ;
  la carte reste en UI statique.
- **Tableau des UGF : colonne « Vocation »** (mission 107), juste après
  le groupe : libellé i18n de la vocation déclarée
  (`p4_vocation_<cle>`), « — » sans vocation ; toujours affichée, elle
  suit la langue et se met à jour après « Appliquer la vocation ».
  Construction du tableau extraite dans `.ug_table_affichage()` (testée
  hors Shiny). Clé i18n `ug_col_vocation`.
- **Plan d’actions P4 rédigé par l’IA et validé par l’utilisateur
  (partie B du brief, spec 072)** : dans l’onglet Synthèse, sous la
  synthèse P4, une carte demande au LLM, profil par profil, de retenir
  **une option fournie par UGF** (options, priorités et valeurs P4
  viennent du cœur, l’app ne recalcule rien et ne réordonne rien) et de
  la rédiger. Le contexte transmis ne contient que des identifiants
  `ugf_<n>` ; les noms d’UGF sont rétablis après la réponse.
- **Sortie structurée** (`ugf`, `option`, `tableau`, `libelle`, `annee`,
  `justification`, `arbitrage`, `conflit_profils`,
  `statut = "proposee"`) validée contre un schéma strict. Toute réponse
  non conforme (option inventée, UGF inconnue ou manquante, tableau
  incohérent avec « récolte = coupes », coupe hors vocation production
  ou mixte, autre option que l’acquisition en « signal seulement »…) est
  rejetée **en bloc** et remplacée par le plan dégradé du cœur, sans
  rédaction ; les motifs du rejet sont affichés. Même repli sans clé
  d’API ou en cas d’erreur de l’API.
- **Validation** : accepter, modifier (intitulé, année ou période) ou
  rejeter chaque action. Le plan est enregistré dans `data/plan_p4.json`
  (format versionné, version 1, lecture stricte, chaîne de migration
  prête, aller-retour testé) avec, par action, la règle, les valeurs P4,
  les versions des paramètres et des règles, le profil, l’origine (`llm`
  ou `repli`) et le statut. Un projet existant n’a pas ce fichier et se
  charge à l’identique ; `action_plan.json` n’est ni lu ni écrit.
- **Profils experts** : bloc `p4` (six règles FR et EN, `poids_p4` fort,
  moyen ou faible, **valeurs provisoires à relire**) dans chaque
  `inst/experts/*.yml`, `generalist` compris, et dans le gabarit. Champ
  facultatif `p4.seuil_p4_net_min` : seuil d’alerte d’un profil,
  transmis au cœur par `garde_profil`.
- UI : contenu rédigé par l’IA en ambre (`bg-ia`, icône `stars`), plan
  dégradé en neutre ; bouton lié à la tâche asynchrone (`ExtendedTask`)
  avec retour immédiat. Clés i18n FR/EN `p4p_*`, `p4r_*`, `p4s_*`,
  `p4t_*`, `p4_opt_*`.
- **Décisions de Pascal du 2026-11-28 (plan P4)** : le plan dégradé ne
  retient plus aucune option, l’utilisateur choisit parmi celles du cœur
  (avec `p4_net_apres`, effets, dominée ou non) ; accepter et modifier
  sont refusés tant qu’aucune option n’est choisie ; les trois listes de
  priorité du cœur (classement principal, UGF concentrantes,
  acquisitions) sont montrées en blocs séparés, chacune dans l’ordre du
  cœur, sans ordre fondu ; chaque candidate du cœur d’une UGF sans
  option entre au plan comme action `coeur` à valider, sans rédaction du
  LLM. Champs `liste`, `options`, `action_id` ; origine d’action
  `coeur`. Le pont vers le Kanban reste à part.
- **Robustesse du plan P4 (relecture de la mission 105)** : une erreur
  du cœur à la préparation est attrapée (toast, aucun plan écrit) ;
  régénérer un plan qui porte des actions validées ou modifiées demande
  confirmation et garde une copie `data/plan_p4.<horodatage>.json` ;
  accepter, modifier et rejeter sont désactivés pendant la rédaction ;
  une erreur interne ou une tâche en erreur donne le plan dégradé du
  cœur (motif `erreur`) ; le tableau de l’option est celui du cœur
  (`tableau_modifie`) ; lecture stricte de `plan_p4.json` (listes
  fermées, `id` obligatoire, textes `null` lus comme vides), un fichier
  invalide est renommé et non écrasé ; extraction du JSON en bloc
  \`\``json d'abord ;`garde_profil\` transmis aussi aux candidates.
- Tests : `tests/testthat/test-p4_plan.R` (LLM simulé), forêt de
  référence de la spec 072 partagée dans `helper-p4_reference.R`. Note
  d’alignement : `pilotage/notes/105-alignement-plan-actions.md`.

## nemetonshiny 2026.11.6.9030 (en développement)

Demande le cœur **nemeton \>= 2026.11.48** (`Imports`, P4). Aucun
changement cassant côté API (mission 103).

**Compatibilité de format (à lire)** : un projet qui déclare une
vocation ou une perte saisie écrit `ugs.json` en schéma 2 (`schema_ug` =
2). **Une version antérieure de l’application ne lit plus un tel
projet** (elle met le fichier de côté et recrée un découpage par
défaut). Un projet sans vocation garde le fichier d’avant, octet pour
octet. Cette version, elle, refuse avec un message un fichier d’une
version future et le met de côté (notification dans l’onglet UGF).

### Changements

- **P4, rendement net du risque (spec 072 du cœur, partie A du brief)**
  : deux champs par UGF, `vocation` (liste fermée lue dans
  [`nemeton::p4_parametres()`](https://pobsteta.github.io/nemeton/reference/p4_parametres.html)
  : production, mixte, protection, accueil, naturalité) et
  `perte_saisie` (proportion par an, facultative), saisis dans l’onglet
  UGF. Format `ugs.json` versionné (lecture stricte, migration 1 vers 2,
  aller-retour testé).
- **Service `R/service_p4.R`** : assemble les entrées (scores `R*_norm`
  par `normalize_indicator()`) et appelle le cœur
  (`indicateur_p4_rendement_net()`, `p4_synthese_foret()`,
  `p4_ruine_foret()`, `p4_selectionner_axes()`, `p4_pareto()`). Sans
  vocation, P4 est absent et rien ne change.
- **Affichage** (`R/mod_p4.R`) : détail de la famille P (brut = net +
  pertes, taux exigé, décision, aléa dominant, Pareto, rendement
  géométrique), synthèse forêt et risque de ruine par aléa. « Signal
  seulement » (NDP \< 3) : aucune décision de coupe affichée.
- **Export** : colonnes P4 du cœur dans le GeoPackage de la synthèse,
  section P4 du rapport Quarto. Clés i18n FR/EN `p4_*` et
  `ug_vocation*`.
- **P4 dans la famille Production** (décision de Pascal) : dès qu’une
  UGF a une vocation et un P4 calculé, `P4` entre dans
  `famille_production` et donc dans le score global, par
  `create_family_index()` du cœur (colonne
  `indicateur_p4_rendement_net`). Sans vocation, aucun changement.
- Une UGF sans vocation dans un projet qui en déclare ailleurs s’affiche
  « vocation non déclarée » (écran, rapport) : ni décision, ni drapeau «
  signal seulement », ni poids dans la famille, la synthèse ou le
  Pareto.
- Sans capital, gain ni prix : message clair (« à fournir ») au lieu
  d’une erreur ; pas de saisie des prix dans l’interface pour l’instant
  (surcharge `metadata$p4_parametres`).
- Robustesse : P4 ne fait jamais échouer le calcul des familles ni
  l’export GeoPackage (export sans colonnes P4 et notification). Le
  bouton « Appliquer » n’écrit que les champs modifiés (formulaire
  pré-rempli depuis la sélection). Schéma : `schema_ug` 1 explicite
  accepté ; 2.5, nul, vide, [`{}`](https://rdrr.io/r/base/Paren.html) et
  `[]` refusés (classes `nemetonshiny_schema_ug_invalide` et
  `nemetonshiny_schema_ug_futur`).

## nemetonshiny 2026.11.6.9029 (en développement)

Aucun changement cassant (mission 100).

### Changements

- **Versions dans l’aide** : la fenêtre ouverte par le « ? » du bandeau
  affiche, en bas, les versions installées de `nemetonshiny` et de
  `nemeton` (lues à l’exécution ; « inconnue » si un paquet est
  introuvable). Helper de service `R/service_versions.R`, clés i18n
  `help_versions` et `version_unknown`.

## nemetonshiny 2026.11.6.9028 (en développement)

Demande le cœur **nemeton \>= 2026.11.47** (`Imports`). Aucun changement
cassant (mission 099).

### Changements

- **Source Sentinel-2 du suivi sanitaire, au choix par projet** (mission
  099 ; décisions de Pascal du 2026-11-27, cœur 2026.11.47). Aucune
  logique métier : `R/service_source_s2.R` passe `source_s2` aux appels
  `nemeton::` et lit les métadonnées du dernier run.
  - **Réglage** (Sources & paramètres) : « par méthode (recommandé) »
    (défaut, y compris pour les projets existants : la clé `source_s2`
    des métadonnées est absente), « THEIA (MAJA) » ou « Sen2Cor
    (Planetary Computer) ». Aucune migration : un projet sans réglage se
    comporte comme avant.
  - **Transmission** : `source_s2` est passé à FAST (ingestion),
    FORDEAD, RECONFORT et l’ICD seulement quand un choix existe ; « par
    méthode » laisse les appels inchangés.
  - **Lecture** : avec THEIA, l’ICD est lu dans `<result_dir>_theia`,
    FORDEAD dans `<mask_cache_dir>_theia`, FAST dans `<cache>_theia`
    (repli sur le dossier d’origine si le run a basculé sur Sen2Cor).
  - **Affichage** : sur FAST, FORDEAD, RECONFORT et l’ICD, une ligne «
    Source : … », le badge d’avertissement « indicatif » quand
    `calee_sur` diffère de la source effective (la `mention` du cœur en
    infobulle), et une ligne « repli : … » quand il a eu lieu. Pas de
    champ `validee`.
  - **Correctifs de relecture** : toutes les lectures FAST, FORDEAD et
    ICD (plan de validation, réconciliation FORDEAD, dossier de sortie
    FORDEAD) suivent la source ; quand le dossier d’origine et son frère
    `_theia` portent un résultat, le plus récent (métadonnée du run,
    témoin FAST) est lu ; un run ancien sans `source_s2` est lu sur le
    défaut de la méthode ; le témoin FAST est invalidé au lancement ;
    les replis de voie RECONFORT (THEIA vers GEODES) ont leur message et
    « repli : » n’est jamais affiché sans cause. Les appels du cœur de
    FAST, FORDEAD et RECONFORT passent par des fonctions d’arguments
    testées par stubs.
  - **Messages** : les repli et résultats hors calage deviennent des
    notifications lisibles ; un refus ou une absence de clés THEIA
    renvoie vers Sources & paramètres, sans pile d’appels.

## nemetonshiny 2026.11.6.9027 (en développement)

Demande le cœur **nemeton \>= 2026.11.46** (`Imports`). Aucun changement
cassant (missions 043, 048, 063, 066, 067, 068, 069, 070, 072, 073, 075,
077, 078, 080, 083, 084, 086, 088 et 097).

### Changements

- **Import Marculus : format CSV 9, bois fort renommé et volume aérien
  EMERGE** (mission 097 ; Marculus v2026.11.4, brief
  `brief-nemetonshiny-marculus-format-csv-9`).
  `R/service_marculus_import.R` lit `VolumeBoisFortTotalM3` /
  `volumeBoisFortTotalM3` en priorité, sinon l’ancien `VolumeTotalM3` /
  `volumeTotalM3`, toujours compris comme le bois fort total (tige +
  houppier, découpe 7 cm) : un fichier des formats 2 à 8 s’importe à
  l’identique. Le champ interne est renommé `volumeBoisFortTotalM3` ;
  les tiges déjà enregistrées dans `marculus_tiges.json` sous l’ancien
  nom sont reprises à la lecture. La clé `volume_total_m3` de l’action
  est gardée (projets existants).

  - **Volume aérien** : `VolumeAerienTotalM3` (tige, 23e colonne du
    journal, lue par nom, et contexte) et `NbTigesVolumeAerien`
    (contexte) sont lus, NA quand absents (formats \<= 8, contexte sans
    EMERGE) ; copiés dans l’action (`volume_aerien_total_m3`,
    `nb_tiges_volume_aerien`) seulement s’ils sont présents, jamais
    sommés avec du Schaeffer. Aucun affichage n’est ajouté.
  - **`FormatCsv;9`** est accepté (un format plus récent ne l’est pas
    moins : seul le format 1 est refusé) ; texte d’aide « FormatCsv;2 à
    9 ». Le CSV foncier n’est pas lu par l’application : rien à changer.

- **Onglet ICD du suivi sanitaire : l’indicateur composite de
  décoloration** (mission 088, décisions de Pascal du 2026-11-26 ; cœur
  2026.11.46, spec 071). Aucune logique métier : tout passe par
  `R/service_icd.R`, qui appelle
  [`nemeton::run_icd_decoloration()`](https://pobsteta.github.io/nemeton/reference/run_icd_decoloration.html),
  `icd_poids_defaut()`, `icd_poids_valider()`, `read_icd_raster()`,
  `read_icd_pixel_series()` et `comparer_fast_icd()`. FAST est inchangé.

  - **Onglet « ICD » après RECONFORT** (`R/mod_monitoring.R`,
    `R/mod_monitoring_icd.R`) : bouton « Calculer l’ICD »
    (`input_task_button` lié à un `ExtendedTask`, vert), toast de
    progression alimenté par les événements `s2:*` et `icd:*`, chrono,
    bouton d’arrêt (drapeau coopératif lu par le cœur). Le toast et le
    chrono sont retirés à la fin, à l’arrêt, à l’annulation et sur
    erreur ; l’arrêt pose aussi `app_state$cancel_computation`. Le
    calcul porte sur la zone `_tot` ; il refuse de partir sans la BD
    Forêt V2 du projet (les essences).
  - **Carte** : niveau 0 à 4 de l’année choisie (l’année en cours est
    dite « provisoire »), palette ordonnée et légende, pixels sans ICD
    transparents avec une ligne qui dit combien et pourquoi (hors des
    quatre peuplements purs).
  - **Clic** : modale à deux graphiques plotly. 1) les anomalies z (ou
    les valeurs brutes) des indices de la formule, par mois et par
    année, mois sensibles en gris, CRre absent pour sapin/épicéa et
    douglas ; 2) l’ICD mensuel avec les seuils −1,5, −2 et −3, l’année
    courante en pointillé à points creux, les mois d’alerte en losange
    rouge. En tête : essence, poids utilisés, classe et niveau de
    l’année, date d’alerte.
  - **Comparaison avec FAST** (bouton, à la demande) : tableau croisé
    FAST 0-4 × ICD 0-4 en hectares, accord global, kappa (présenté comme
    indicateur, pas comme validation), comparaison à surface alertée
    égale ; message si FAST n’a pas tourné ou si l’ICD n’est pas
    calculé.
  - **Poids dans Sources & paramètres** : tableau 4 essences × 5 indices
    (pas 0,05 ; CRre figé à 0 pour les résineux), somme saisie et poids
    effectivement utilisés affichés en direct, « Valeurs par défaut » et
    « Enregistrer », enregistrés par projet (`metadata$icd_poids`). Un
    témoin `app_icd.json` à côté des sorties du cœur garde les poids du
    dernier calcul : s’ils changent, la carte se masque et dit «
    relancer le calcul ».
  - **« Tout calculer »** : étape `sante_icd` après `sante_reconfort`
    (sautée sans zone, sans BD Forêt ou si le calcul tourne déjà).
  - **Mémoire plafonnée, comme RECONFORT et FORDEAD** (décision de
    Pascal) : le calcul tourne dans un enfant R sous cgroup
    (`nemeton::run_memory_capped(fun = ".icd_enfant", package = "nemetonshiny")`
    via `.run_capped()`), qui ouvre sa connexion depuis `db_url` et
    écrit la progression dans le fichier relu par l’app ; journal de
    l’enfant (`icd`), marqueur de run `cache/layers/icd/engine_run.json`
    et **arrêt dur** (`stop_memory_capped`, en plus du drapeau
    coopératif, `icd` rejoint `.moteurs_sante_plafonnes`) ; second
    lancement refusé tant qu’un enfant vit (`monitoring_icd_verrou`).
    Repli : appel direct dans le worker sur un cœur qui ne sait pas
    lancer une fonction d’un autre paquet. Les erreurs de l’enfant
    passent par `.monitoring_run_error_msg` (texte lisible, cause
    racine).
  - **Poids modifiés : la carte reste visible**, avec un bandeau « poids
    modifiés depuis ce calcul : relancez ».
  - **SUFOSAT branché** : si le projet a le couple `dates_*.tif` /
    `proba_*.tif` déjà en cache (`cache/layers/sufosat/`, écrit par le
    calcul des indicateurs) et la source activée, il est passé au cœur
    (`sufosat_dates`, `sufosat_proba`) ; l’ICD ne télécharge rien. Sinon
    la carte et la modale disent « coupes rases non retirées » (le
    témoin `app_icd.json` garde `coupes_retirees`).
  - **Alertes en base** : `write_alerts` reste au défaut du cœur (TRUE)
    : les alertes de la dernière année sont écrites dans la table
    `alert` (`alert_type = "icd_decoloration"`).
  - **Limites** : le calcul de l’ICD n’est pas prouvé sur imagerie
    réelle (voir le rapport de la mission 088).

- **Erreurs des calculs longs : un texte lisible, avec la cause racine**
  (mission 090). La notification « Erreur lors du diagnostic RECONFORT »
  (et FORDEAD, FAST) affichait des codes de terminal et la pile
  d’appels, sans la cause réelle (délai dépassé vers
  `api.stac.teledetection.fr`, visible seulement dans le journal de
  l’enfant). Nouveau `.message_erreur_lisible()` (`R/utils_notif.R`),
  utilisé par `.monitoring_run_error_msg()` : retire l’ANSI et la pile,
  ajoute la cause « Caused by » la plus profonde lue dans la fin
  (bornée, lecture seule) du journal indiqué, et la ligne « Journal :
  chemin » (clé i18n `erreur_journal_prefixe`). Le message complet reste
  en console (`cli_verbatim`).

- **Houppiers : une erreur du cœur est dite telle qu’elle est, plus
  déguisée en « pas de LiDAR HD »** (mission 086). `.project_chm()`
  avalait toute erreur de
  [`nemeton::resolve_project_chm()`](https://pobsteta.github.io/nemeton/reference/resolve_project_layers.html)
  et affichait « aucun modèle de hauteur exploitable (pas de LiDAR HD…)
  » ; sur Couchey l’erreur réelle était `nemeton_mosaique_srs`.
  Désormais `.project_chm_detail()` distingue NULL (rien trouvé :
  message inchangé, statut `sans_chm`) de l’erreur (avertissement
  `cli_warn` avec le message et la classe du cœur ;
  `precompute_houppiers()` persiste le statut `erreur_chm` avec la
  classe et le message en détail ; clé i18n `houppier_erreur_chm` pour
  le récapitulatif d’export). Même correction pour
  `resolve_project_dem()` dans la Sélection (`mod_sampling`). Aucun
  changement de choix de source (mission 085, côté cœur).

- **Synthèse : trois onglets, construits comme ceux de la Sélection**
  (mission 084, décision de Pascal). « Synthèse du projet » (par
  défaut), « Ce que la gestion a produit sur ce massif » (mission 067)
  et « Ce que les modèles voient » (mission 078) : `navset_card_tab`,
  déplacement d’UI seulement. Les modules gardent leurs identifiants
  (`effet_gestion`, `sondes_embedding`). Sorties d’un onglet masqué
  suspendues jusqu’à son affichage ; les calculs lancés se poursuivent.

- **Schéma SQL : une virgule de commentaire ne coupe plus
  l’initialisation ; la mosaïque MNT de la reGénération ne perd plus de
  dalle en silence** (mission 083). Défaut, pas un choix.

  - **Cause** :
    [`db_init_schema()`](https://pobsteta.github.io/nemetonshiny/reference/db_init_schema.md)
    découpait `schema.sql` sur `;` sans retirer les commentaires `--`.
    Le commentaire de la ligne 197 (« une ligne par version ; creees
    aussi… ») coupait une instruction, la suite partait en SQL
    (`syntax error at or near "creees"`), et le `tryCatch` unique
    arrêtait la boucle : les quatre dernières instructions (tables
    `nemeton.regeneration_states` et `nemeton.action_plan_states` et
    leurs deux index) n’étaient jamais exécutées par l’initialisation.
  - **Correctif** : `.sql_decouper()` retire les commentaires `--` avant
    de couper ; le `;` du commentaire est aussi retiré de `schema.sql`.
    Les chaînes SQL du fichier ne contiennent ni `--` ni `;` (vérifié
    par un test).
  - **Mosaïque** : `.regen_vrt_dalles()` remplace
    [`terra::vrt()`](https://rspatial.github.io/terra/reference/vrt.html)
    dans `.regen_grille_pai()` : VRT construit par
    `sf::gdal_utils("buildvrt")` avec `-allow_projection_difference`
    (terra 1.7 ne transmet pas l’option), SRS équivalents si
    [`terra::same.crs()`](https://rspatial.github.io/terra/reference/same.crs.html)
    ou chaînes PROJ identiques sans `+towgs84` nul (alignement sur la
    mission 082 du cœur), erreur nommant la dalle d’un autre système
    (classe `nemetonshiny_mosaique_srs`), contrôle du nombre de dalles
    retenues (`nemetonshiny_mosaique_sources`).

- **Vue « Ce que les modèles voient » : les sondes d’embedding**
  (mission 078, écart n° 25 du `PLAN.md` du cœur ; cœur 2026.11.3, spec
  066 § 6). Aucune logique métier : R², lecture, statut et
  `source_commune` viennent de
  [`nemeton::probe_indicator()`](https://pobsteta.github.io/nemeton/reference/probe_indicator.html).

  - **Où** : une carte sous « l’effet de la gestion », dans l’onglet
    Synthèse (la spec 066 ne place pas la vue ; choix à confirmer par
    Pascal). Un bouton « Sonder les indicateurs » lance le calcul à la
    demande (`ExtendedTask`, bouton lié à la tâche, toast de
    progression).
  - **Entrées** : les indicateurs déjà calculés du projet (colonnes
    `indicateur_*` renommées par code, statuts `.xx_status` en
    `xx_status`) et l’embedding AlphaEarth **déjà en cache**
    (`cache/layers/aef/courant.json`, mission 080) : la vue ne
    télécharge rien. **L’option AlphaEarth du projet est respectée**
    (décision de Pascal du 2026-11-26) : option éteinte (ou paquet
    absent, `project_aef_active()` faux), la vue ne sonde pas même si un
    ancien cache existe, dit « Activez AlphaEarth dans Sources &
    paramètres » et n’appelle pas le cœur. L’année de l’embedding est
    dite au-dessus du bouton.
  - **Table** triée par R² décroissant, sondes non calculées à la suite
    : indicateur, famille, nombre d’UGF, R² en validation croisée, RMSE,
    lecture (« Le modèle le voit » / « en partie » / « Angle mort du
    modèle », ou le statut du cœur traduit : trop peu d’UGF, aucune
    variation, indicateur absent) et colonne « Source commune » (« Oui :
    le R² ne prouve rien » pour C2, B4, L3, A1, R5, T2 d’après le cœur).
    Sous la table : les seuils 0,5 et 0,2 donnés comme des conventions,
    le piège de la source commune et la mention « une sonde est un
    diagnostic, pas un estimateur ».
  - **Sans embedding en cache** : message (activer la source dans
    Sources & paramètres puis relancer le calcul), aucune table, aucun
    appel au cœur. **Erreur du cœur** (par exemple toutes les UGF dans
    un seul bloc de 2 km) : message, pas de plantage, rien en cache.
  - **Cache par projet** : `cache/sondes/courant.rds`, valable tant que
    les valeurs des indicateurs, les géométries, l’embedding (fichier,
    taille, date, année) et la version du cœur sont les mêmes ; un
    second clic relit le cache sans rappeler le cœur. Si les données
    changent après le calcul, la table disparaît et l’écran dit de
    relancer.
  - **Refactor** : `.aef_relire_cache()` (relecture du cache AlphaEarth)
    est extrait de `build_aef_layer()`, sans changement de comportement.
  - **Limites** : l’embedding est celui d’AlphaEarth seul (MAESTRO et
    ForPT ne sont pas encore branchés dans l’app) ; les paramètres du
    cœur (blocs de 2 km, 5 plis, 50 UGF minimum) ne sont pas exposés ;
    le critère n° 3 de la spec 066 (table AlphaEarth sur un projet réel
    d’au moins 50 UGF) reste à lancer sur le poste de Pascal.

- **Source d’embedding AlphaEarth : N5 se calcule, B4/L3 passent en mode
  embedding, le badge « Embedding ML » s’allume** (mission 080, décision
  de Pascal du 2026-11-26 ; suite de la 077). Aucune logique métier :
  [`alphaearthnemeton::aef_fetch()`](https://rdrr.io/pkg/alphaearthnemeton/man/aef_fetch.html)
  rend l’embedding, le cœur calcule.

  - **Option « Embedding AlphaEarth » dans Sources & paramètres, éteinte
    par défaut** (`metadata$aef$enabled`). Au calcul,
    `aef_fetch(aoi, years = NULL, crs = 2154, cache_dir = <projet>/cache/layers/aef)`
    prend l’année la plus récente disponible sur l’emprise des UGF ; la
    couche passe au cœur comme `aef_embedding`,
    `embedding_source = "aef"` est posé (attribut et métadonnées :
    `detect_ndp()` rend `embedding_ml`), N5 entre dans la liste des
    indicateurs (en dernier ; `N1` lui est donné par
    `.COMPOSANTES_LUES`) et B4/L3 reçoivent `embedding =`.
  - **Mesure réelle** (réseau de la session, accès anonyme HTTP) : 0,9
    km² en 17 s et 1,0 Mo ; 18 km² en 21 s et 14,5 Mo (environ 1
    Mo/km²), d’où l’option éteinte.
  - **Cache** : l’emprise (Lambert-93) et le fichier sont notés dans
    `cache/layers/aef/courant.json` ; un second calcul sur la même
    emprise relit le COG sans rappeler le paquet.
  - **Échec** (réseau, tuile absente) : message traduit
    (`aef_fetch_echec`) dans les avertissements du calcul, calcul
    poursuivi, N5 `skipped_no_embedding`, aucun drapeau NDP.
  - **Sans le paquet ou option éteinte : rien ne change.**
    `alphaearthnemeton` est en `Suggests`, et
    `Remotes: pobsteta/alphaearthnemeton@*release` (décision de Pascal
    du 2026-11-26 : release 2026.11.1 publiée par la mission 081,
    `@*release` ne tire que le tag le plus élevé ; tant que ce tag
    n’existe pas, `@*release` ne résout rien pour ce seul paquet, il
    reste facultatif) ; la vue dit alors que N5 demande AlphaEarth. Le
    toast de récupération suit les règles des calculs longs
    (`task_aef_embedding`, arrêt vérifié avant et après).
  - **Avertissement avant téléchargement** (décision de Pascal du
    2026-11-26) : si l’emprise des UGF (boîte englobante, Lambert-93)
    dépasse `AEF_SEUIL_KM2` (100 km²) et n’est pas déjà dans le cache,
    une notification traduite (`aef_taille_avertissement`) donne la
    surface et la taille estimée (`AEF_MO_PAR_KM2`, environ 1 Mo/km²)
    AVANT l’appel à `aef_fetch()` ; le téléchargement n’est pas bloqué.
  - **Année affichée** (décision de Pascal du 2026-11-26) : l’année de
    l’embedding utilisé est lue dans le cache (`courant.json`) ou
    l’attribut `annee` du raster (`aef_annee()`) ; elle est dite dans
    Sources & paramètres (« Année AlphaEarth utilisée ») et à côté de N5
    (bandeau sous la carte, fiche de l’UGF). Année inconnue : rien n’est
    affiché.
  - **B4 / L3 : règle du cœur gardée** (décision de Pascal du
    2026-11-26) : biodivMapR prime quand son cube Sentinel-2 est
    disponible ; AlphaEarth ne sert à B4/L3 qu’en son absence.
  - **Reprise** : B4, L3 et N5 déjà calculés sont recalculés quand
    l’état AlphaEarth du projet change (source activée, coupée ou autre
    année ; marqueur `data/aef_etat.json`, écrit en fin de calcul non
    arrêté) ; un projet sans marqueur compte comme « sans source ».
  - **Limites** : `aef_fetch()` est synchrone et ne s’interrompt pas en
    cours de route : l’arrêt n’agit qu’avant l’étape (l’étape n’est pas
    lancée si l’arrêt est demandé) et après (contrôle existant après les
    téléchargements) ; B4/L3 gardent biodivMapR si un cube Sentinel-2
    est en cache (le cœur ne bascule en embedding que sans `spectral`) ;
    la référence par défaut de N5 demande la forêt ancienne, construite
    quand N2 est calculé.

- **Modèles de fondation : statuts de N5, méthode de B4/L3, drapeau NDP
  `embedding_ml`** (mission 077, écarts 20, 21 et 22 du `PLAN.md` du
  cœur ; cœur 2026.11.1). Aucune logique métier : tout vient de
  `nemeton`.

  - **N5** : les quatre statuts qui vident N5 (`skipped_no_embedding`,
    `skipped_no_reference`, `skipped_reference_too_small`,
    `skipped_no_coverage`) sont traduits FR/EN sous la carte (clés
    `n5_skipped_*`, même mécanisme que `r5_status` ; un statut inconnu
    retombe sur la phrase générique). N5 calculé dit que la famille N
    compte un indicateur de plus et que son score peut différer d’un
    calcul sans embedding (`n5_calculated`). Libellé et sens de N5
    viennent déjà du cœur.
  - **B4 / L3** : `b4_methode` / `l3_methode` (`biodivmapr`,
    `embedding`) sont gardées en colonnes annexes `.b4_methode` /
    `.l3_methode` et affichées sous la carte de la famille et dans la
    fiche de l’UGF, à côté de la valeur ; sans méthode, rien n’est
    affiché. Le statut `calculated_embedding` passait déjà à
    `normalize_indicator(statut =)` par `.b4_status` / `.l3_status`
    (même chemin que P2) : un test le verrouille. Aucun écran ne compare
    les projets (écart n° 6 : l’interdit tient) ;
    `methodes_comparables()` (`service_synthesis.R`) porte la règle pour
    le jour où il y en aura un : comparables seulement si les deux
    méthodes sont `embedding`.
  - **NDP** : le badge « Embedding ML » s’affiche à côté du badge NDP
    quand
    [`nemeton::detect_ndp()`](https://pobsteta.github.io/nemeton/reference/detect_ndp.html)
    rend `embedding_ml`, à partir de `metadata$embedding_source` (`aef`,
    `maestro`, `forpt`), posée au calcul si `layers$embedding_source`
    existe (sans source, la clé n’est pas écrite et celle d’un calcul
    précédent est retirée). Les libellés de méthode sont « biodivMapR
    (Sentinel-2) » et « AlphaEarth (modèle de fondation) » (décision de
    Pascal).
  - **Limite** : l’app n’a pas encore de source d’embedding (rien ne
    renseigne `layers$embedding_source` ni la couche `aef_embedding`) ;
    N5 n’est donc pas ajouté à la liste des indicateurs calculés
    (mission 080), et le drapeau NDP reste éteint tant que cette source
    n’existe pas. *(Levée par la mission 080, ci-dessus.)*

- **Marculus : choix des actions à l’export** (mission 070, décision 10
  de Pascal du 2026-11-26). « Télécharger vers Marculus » ouvre une
  fenêtre qui liste les actions éligibles (UGF, type, année, statut)
  avec une case chacune, et « Tout cocher » / « Tout décocher ». Cochées
  par défaut : les actions de l’année en cours et des suivantes qui ne
  sont ni réalisées ni abandonnées (`marculus_selection_defaut()`, date
  injectable ; une année illisible reste cochée). « Exporter » est
  inactif tant que rien n’est coché ; seules les actions cochées passent
  à la préparation des fonds ortho, aux tarifs et au fichier
  (`marculus_export_bundle_choix()` ; la signature de
  `marculus_export_bundle()`, figée par le contrat nemetonmcp, ne bouge
  pas). Jusque-là, toutes les actions éligibles partaient, quels que
  soient leur année et leur statut.

- **Itinéraires : pente, desserte et aires protégées fournies au cœur**
  (mission 069, décision 3 de Pascal du 2026-11-26).
  [`nemeton::itineraires_admissibles()`](https://pobsteta.github.io/nemeton/reference/itineraires_admissibles.html)
  reçoit désormais, tirées des caches du projet (rien n’est téléchargé)
  : `pente_pct`, moyenne par UGF de la pente en %
  ([`terra::terrain`](https://rspatial.github.io/terra/reference/terrain.html)
  sur le MNT en cache, LiDAR HD sinon BD ALTI, moyenne des pixels de
  l’UGF) ; `desserte_m`, distance du centroïde de l’UGF à la desserte
  existante la plus proche (couche `desserte_existante` du dernier
  calcul de la vue Desserte ; le réseau créé par le moteur, qui n’est
  qu’une proposition, n’est pas compté) ; et `protected_areas`, la
  couche de zonages que B1 a déjà téléchargée. Une donnée absente du
  cache reste absente (« donnée manquante » côté cœur), jamais inventée.
  Pente et desserte sont gardées dans
  `cache/itineraires/donnees_ugf.rds`, recalculées seulement si le MNT,
  le réseau ou les UGF changent. Un bandeau de la vue dit, pour chacune
  des trois, si elle est fournie ou manquante et comment l’obtenir (clé
  `itin_desserte_absente` remplacée par `itin_don_*`). Une colonne
  `pente_pct` ou `desserte_m` déjà portée par le projet prime sur le
  cache.

- **« Tout calculer » lance FORDEAD hors de la zone de calibration
  ONF/DSF** (mission 073, option A de Pascal du 2026-11-26). L’étape ne
  saute plus que si la part de résineux est insuffisante
  (`species_valid` FALSE, motif `pipeline_skip_resineux`), comme R5 ;
  hors calibration (ou géographie indéterminable, par prudence), avec
  résineux suffisants ou espèce indéterminée, FORDEAD tourne et la
  réponse de l’étape (statut `ok`) porte l’avertissement « Hors zone de
  calibration ONF/DSF : classes extrapolées »
  (`pipeline_warn_hors_calib`). Lancement manuel depuis l’onglet :
  inchangé, la modale G3 reste. Clé `pipeline_skip_hors_domaine`
  retirée. Jusque-là, tout projet hors Vosges-Jura-Alpes du Nord perdait
  FORDEAD dans la chaîne.

- **L’arrêt tue vraiment RECONFORT et FORDEAD** (mission 075, suite de
  la 072).

  - Les deux moteurs tournent dans un enfant plafonné
    (`run_memory_capped()`) que le seul drapeau coopératif n’atteignait
    qu’aux frontières de phase : un calcul « arrêté » continuait de
    télécharger et tenait son verrou. Chaque lancement dépose maintenant
    un marqueur de run propre au moteur et au projet
    (`cache/layers/<moteur>/engine_run.json`, `marker_path` du cœur,
    retiré sur un cœur qui ne le connaît pas), et l’arrêt (bouton de
    l’onglet Santé ou « Tout calculer ») appelle `stop_memory_capped()`
    en plus du drapeau, qui reste posé. Rien n’est appelé s’il ne vit
    aucun moteur.
  - Relancer RECONFORT ou FORDEAD pendant que le moteur du même type vit
    ne lance plus un second enfant : message clair
    (`monitoring_reconfort_verrou`, nouvelle clé
    `monitoring_fordead_verrou`) avec un lien « Arrêter ce calcul ».
  - L’erreur de sortie de l’enfant tué (« killed », que l’app lit comme
    un dépassement mémoire) est ignorée après un arrêt dur, au lieu
    d’afficher un faux « mémoire insuffisante ».
  - Limites : entre le clic sur « Lancer » et le démarrage de l’enfant
    il n’existe pas encore de marqueur, donc un arrêt dans cette courte
    fenêtre ne dispose que du drapeau coopératif ; et
    `capped_run_alive()` / `stop_memory_capped()` sont « Experimental »
    dans le cœur (leur signature peut changer). L’arrêt des moteurs
    Santé attend au plus 3 s avant SIGKILL (`timeout` du cœur, si
    accepté) ; reGénération garde le défaut.
  - Helpers communs `.capped_marker_alive()` / `.capped_marker_stop()`
    (`service_monitoring.R`), sur lesquels reGénération s’appuie
    désormais (comportement inchangé).

- **Arrêt d’un calcul : les toasts de progression disparaissent et leur
  chrono s’arrête, l’arrêt dit « calcul arrêté », le moteur Open-Canopy
  est tué** (mission 072, constat de Pascal du 2026-11-26).

  - Le toast RECONFORT (« Scène 64/269 — téléchargement… ») restait à
    l’écran, chrono vivant, après l’arrêt de « Tout calculer » : le
    fichier de progression n’était pas lâché, donc un événement tardif
    du worker reposait le toast. L’arrêt lâche désormais ce fichier
    (comme FAST et FORDEAD), et le dispatcher ignore les événements de
    phase, `ingest_listed` et `ingest_item` d’un run arrêté. Les
    événements terminaux (`complete`, `cancelled`, `error`) restent
    traités.
  - Une fonction unique, `.retirer_toasts_progression()`, tient la liste
    des toasts persistants de FAST, FORDEAD et RECONFORT ; les trois
    arrêts l’utilisent.
  - Un arrêt qui trouve un run vivant affiche « Calculs annulés » (clé
    existante `computation_cancelled`), sous un id commun avec le toast
    de « Tout calculer » : un seul toast.
  - `run_with_python()` reçoit `annule` (lu à chaque tour du sondage) :
    sur arrêt de l’utilisateur, il tue l’arbre de processus de l’enfant
    et lève une erreur de classe `nemeton_arret_utilisateur` (« arrêté
    par l’utilisateur »). Branché sur le CHM Open-Canopy via le drapeau
    `cancel_requested` de `cancel_computation()`.
  - Verrou du dossier de travail RECONFORT tenu par un processus vivant
    : message clair `monitoring_reconfort_verrou` (« Un calcul RECONFORT
    tourne encore sur ce projet : attendez sa fin ou arrêtez-le ») au
    lieu de la pile d’appels.
  - **Limite** : le processus enfant RECONFORT/FORDEAD est lancé par
    [`nemeton::run_memory_capped()`](https://pobsteta.github.io/nemeton/reference/run_memory_capped.html)
    (cœur) ; l’app ne peut pas le tuer d’ici, et le cœur ne sonde le
    drapeau d’annulation qu’aux frontières de phase, pas dans la boucle
    d’ingestion des scènes.

- **Itinéraires et effet de la gestion : le détail des exclusions
  traduit, les 15 profils nommés en entier, la référence de comparaison
  choisie, les UGF exclues comptées** (mission 068, décisions de Pascal
  du 2026-11-26 ; suites des missions 066 et 067). Aucune logique métier
  : tout vient de `nemeton`.

  - **Itinéraires, détail traduit** : le `detail` du cœur s’affiche en
    infobulle sur la raison de chaque exclusion, en français et en
    anglais, valeur observée contre seuil (P2, pente, distance de
    débardage, essence, sylvoécorégion, protection, source, donnée
    manquante). Les codes sont remplacés par des noms : essence par son
    libellé
    ([`nemeton::ifn_espar_correspondance()`](https://pobsteta.github.io/nemeton/reference/ifn_espar_correspondance.html)),
    sylvoécorégion par son nom (`ser.csv` du cœur) ou, à défaut, « SER
    ` ». Un ``detail`` de forme inconnue s’affiche tel quel. Clés ``itin_d_*``, ``itin_q_*``, ``itin_prot_*``.`
  - **Itinéraires, libellés complets** : les 15 profils du sélecteur
    portent leur nom entier (« Propriétaire privé », « Propriétaire
    public », « Chasseur »…), FR et EN, par des clés propres à la vue
    (`itin_prof_*`) et non plus par l’alias des profils experts, qui
    rendait « Propriétaire » seul.
  - **Effet, référence de comparaison** : un sélecteur liste les types
    de gestion renseignés (hors `non_renseigne`, effectif entre
    parenthèses), par défaut le plus fréquent ; sa valeur est passée en
    `reference =` à
    [`nemeton::effet_gestion()`](https://pobsteta.github.io/nemeton/reference/effet_gestion.html).
    Changer de référence efface le tableau.
  - **Effet, UGF exclues** : sous le texte d’introduction, « n UGF sans
    type déclaré, exclues » quand n \> 0.
  - **Effet, bouton** : « Calculer l’effet de la gestion » passe en
    `btn-outline-primary` (le PDF reste l’action principale de la
    Synthèse), toujours lié à l’`ExtendedTask`.

- **Type de gestion déclaré par UGF et tableau « ce que la gestion a
  produit sur ce massif » dans la Synthèse** (mission 067, spec 068 du
  cœur, brief `068-trajectoires-finn`, écart 27 ; décision de Pascal du
  2026-11-25). Aucune logique métier : l’effet, l’intervalle à 90 % et
  le statut viennent de
  [`nemeton::effet_gestion()`](https://pobsteta.github.io/nemeton/reference/effet_gestion.html).

  - **Saisie** (onglet Unités de gestion, volet du tableau) : un
    sélecteur « Type de gestion » à liste fermée (`reguliere`,
    `irreguliere`, `taillis`, `taillis_sous_futaie`, `libre_evolution`,
    `non_renseigne` par défaut), appliqué aux UGF sélectionnées.
    Enregistré dans `ugs.json` (colonne `type_gestion`, écrite seulement
    si au moins une UGF en déclare un) et relu avec le projet ; une
    valeur hors liste est refusée à la saisie et ramenée à
    `non_renseigne` à la lecture. Une fusion garde le type si les UGF
    fusionnées le déclarent pareil, une scission le laisse aux morceaux.
    Libellés FR/EN (`ug_gestion_*`).
  - **Calcul à la demande** (`R/mod_effet_gestion.R`,
    `R/service_effet_gestion.R`) : nouveau bloc sous le récapitulatif de
    la Synthèse, un bouton lié à une `ExtendedTask` (grisé pendant le
    calcul, notification, jamais à l’affichage). Le cœur reçoit
    `traitement = "type_gestion"` ; les UGF `non_renseigne` sont
    laissées hors du contraste. Covariables passées au cœur : P2
    (`indicateur_p2_station`), SER (`.p2_ser`), altitude et pente si le
    projet les porte ; sans aucune, le calcul est refusé et le dit.
  - **Affichage** : seulement si au moins deux types sont renseignés,
    sinon un message qui dit quoi saisir et aucun appel au cœur. Une
    ligne par famille, l’intervalle à 90 % avant l’effet,
    `n_traite / n_reference` ; un contraste dont le statut n’est pas
    `calcule` (`recouvrement_insuffisant`, `trop_peu_unites`) tient en
    une ligne avec le statut traduit et rien d’autre. Mention fixe sous
    le tableau : « Association ajustée sur la station, pas une preuve
    causale. » Le tableau disparaît si les types déclarés changent après
    le calcul. Hors mission : déduire le type de la BD Forêt, le skill
    `aigora`.

- **Inventaire vidéo : carte des placettes agrandie**
  (`R/mod_inventaire_video.R`, demande de Pascal du 2026-11-25) : 70 %
  de la hauteur de la fenêtre au lieu de 320 px.

- **Plan d’actions : onglet « Itinéraires », les itinéraires sylvicoles
  admissibles par UGF et leur classement sous un profil** (mission 066,
  spec 065 du cœur, brief `064-alphaearth-n5` § spec 065). Nouvel onglet
  à côté de « Carte + Tableau » et « Kanban » (`R/mod_itineraires.R`,
  calcul dans `R/service_itineraires.R`, aucune logique métier : tout
  vient de
  [`nemeton::itineraires_admissibles()`](https://pobsteta.github.io/nemeton/reference/itineraires_admissibles.html),
  `comparer_itineraires()` et `profils_poids()`).

  - **Admissibles et exclus** : une ligne par UGF et par itinéraire du
    catalogue, aucune perdue ; la raison de chaque exclusion
    (`station_insuffisante`, `hors_ser`, `essence_absente`, `pente`,
    `desserte`, `statut_protection`, `source_manquante`,
    `donnee_manquante`) est traduite en FR et EN (clés `itin_r_*`),
    jamais le code brut. `donnee_manquante` garde sa ligne (« Donnée
    manquante »). Le détail du cœur (valeur contre seuil, en anglais,
    avec codes bruts) n’est pas repris.
  - **Classement sous le profil** : colonnes rang, familles évaluées,
    gagnantes, perdantes, front de Pareto. `score_global` n’est jamais
    affiché : seul le **rang** l’est, avec la mention qu’il n’est pas
    une note. Le sélecteur propose les 15 profils de `profils_poids()`
    (libellés des profils experts de l’app), par défaut
    `profil_gestionnaire_expert` (poids égaux).
  - **Deux mentions toujours visibles** : « Poids provisoires »
    (décision de Pascal du 2026-11-25) et « Catalogue en cours de
    sourçage : n itinéraire(s) sur N… », calculée sur le catalogue du
    cœur et masquée s’il est entièrement sourcé.
  - **Données lues dans le projet** : `ug_id`, P2
    (`indicateur_p2_station`), SER (`.p2_ser`), `essence`, `pente_pct`,
    `desserte_m`. La pente et la distance de desserte ne sont calculées
    nulle part dans l’app aujourd’hui : sans elles, les itinéraires qui
    les exigent restent en « donnée manquante », et une ligne le dit
    pour la desserte. Les aires protégées ne sont pas passées :
    `statut_protection` reste `donnee_manquante` tant qu’elles ne le
    sont pas. Hors mission : type de gestion (écart 27), remplissage du
    catalogue, poids.

- **B5, stratification verticale du nuage LiDAR : calcul, statuts, carte
  et fiche de l’UGF** (mission 063, spec 067 du cœur, brief
  `067-forpt-lidar-latent`). B5 rejoint la famille B (conditionnel).
  `R/service_compute.R` lui passe le dossier
  `<projet>/cache/layers/lidar_nuage` en `nuage =` avec
  `normaliser = TRUE` (dalles brutes de l’IGN, lidR requis) quand ce
  dossier contient au moins une dalle de plus de 1 Ko ; sans nuage, rien
  n’est passé et le cœur rend NA avec `skipped_no_lidar`, la famille B
  reste inchangée. Les trois causes de NA (`skipped_no_lidar`,
  `skipped_no_coverage`, `skipped_low_density`) sont traduites en FR et
  EN (`b5_skipped_*`) et dites sous la carte grise. La couche B5
  apparaît sur la carte de la famille B quand la colonne est renseignée,
  comme tout indicateur. La fiche de l’UGF (fenêtre qui s’ouvre sur la
  carte au clic d’une ligne du tableau) ajoute un histogramme horizontal
  des cinq strates (0,5-2, 2-5, 5-10, 10-20, \> 20 m ; parts en %,
  somme 1) et la densité de retours ; sous 10 retours/m², elle rappelle
  que les sous-étages des peuplements fermés sont sous-estimés ; si B5
  n’est pas calculé, le statut traduit remplace l’histogramme. Colonnes
  annexes `.b5_s1` à `.b5_s5`, `.b5_densite`, `.b5_points`,
  `.b5_profil`, `.b5_status`. Libellé, infobulle et sens viennent du
  cœur. Hors mission : badge de dimensionnement drone, `t1_source`. Le
  nuage n’est pas téléchargé par ce calcul : B5 lit celui que le projet
  a déjà en cache.

- **Inventaire vidéo : la liste des placettes passe sous le bouton «
  Générer le projet QField »** (`R/mod_inventaire_video.R`, demande de
  Pascal du 2026-11-25). La colonne de gauche porte le rappel des
  paramètres, la coche, l’état du relief, le bouton puis la liste à
  cocher ; la colonne de droite garde la carte seule. Aucun changement
  de comportement.

- **Inventaire vidéo : la création du projet QField montre où elle en
  est** (mission 058, `R/service_inventaire_video.R`,
  `R/mod_inventaire_video.R`, `R/utils_i18n.R`). Sous le bouton «
  Générer », une ligne donne l’étape en cours (sources, placettes,
  dalles du MNT, houppiers, relief CVAT, GeoPackage, assemblage), le
  compteur `i/n` pour les placettes, les dalles et les houppiers, et le
  temps écoulé depuis le clic. Le worker écrit l’étape dans un petit
  fichier que la session relit toutes les 500 ms (patron de la
  génération des fiches du plan d’action). Tant que rien n’est arrivé,
  la ligne dit « En attente d’un processus libre ». Le rappel
  `progress_callback` n’est passé au cœur que s’il l’accepte
  (nemeton 056) : avec un cœur plus ancien, aucun argument en plus,
  aucune ligne, génération inchangée. Un fichier de progression
  illisible ne fait jamais échouer la génération.

- **Inventaire vidéo : carte des placettes, paramètres déplacés, relief
  CVAT calculé s’il manque** (mission 050, `R/mod_inventaire_video.R`,
  `R/service_inventaire_video.R`, `R/mod_sources_config.R`).

  - La vue « Préparer » montre une carte Leaflet des placettes du plan :
    point vert plein = sélectionnée, point gris creux = désélectionnée,
    étiquette = identifiant. Un clic bascule la sélection ; la liste à
    cocher et la carte restent d’accord dans les deux sens. Le relief
    CVAT sert de fond s’il existe déjà. Placettes sans géométrie ou sans
    SCR déclaré : écartées de la carte (aucune position devinée).
  - Rayon, diamètre minimal, unité d’azimut et déclinaison quittent la
    vue pour **Paramètres › Sources & paramètres** (bloc « Inventaire
    vidéo », enregistré dans les métadonnées du projet sous
    `video_params`, comme les autres calibrages). Défauts inchangés : 15
    m, 7,5 cm, degrés, déclinaison vide (WMM2025 par placette). La vue
    n’en garde qu’un rappel d’une ligne. La coche « Inclure MNT, MNH et
    houppiers » reste dans la vue.
  - Une ligne d’état sous cette coche dit si le relief CVAT sera joint
    (« joint au projet », « calcul en cours », ou « absent » avec la
    raison). **Le CVAT est calculé en tâche de fond à l’arrivée sur la
    vue** quand il manque et que le MNT est le LiDAR HD natif (jamais
    sur le repli WMS ; un échec récent n’est pas rejoué). Le bouton «
    Générer » reste utilisable pendant le calcul : un projet généré à ce
    moment-là part sans relief, et la ligne le dit.

### Corrections

- **Tableau des actions : l’étape « Indicateurs » dit le même nombre que
  le calcul** (`R/service_pipeline.R`, signalé par Pascal le 2026-11-25
  : 37 dans le tableau, 36 dans « Calcul en cours »). Le compte reste lu
  sur les colonnes du projet (mission 048), mais seules comptent celles
  des indicateurs que le calcul traite (`list_available_indicators()`) :
  une colonne laissée par un ancien calcul (par exemple A5 après
  désactivation de sa source) n’est plus comptée.

- **Planchers de dépendances relevés : `shiny (>= 1.8.1)`,
  `bslib (>= 0.7.0)`** (`DESCRIPTION`). L’app utilise
  [`shiny::ExtendedTask`](https://rdrr.io/pkg/shiny/man/ExtendedTask.html)
  (apparu dans shiny 1.8.1) dans une vingtaine de fichiers et
  [`bslib::input_task_button()`](https://rstudio.github.io/bslib/reference/input_task_button.html)
  / `bind_task_button()` (apparus dans bslib 0.7.0, 25 appels hors
  commentaires au 2026-11-25) ; les anciens planchers (1.8.0, 0.6.0)
  laissaient installer une version où l’app ne démarre pas. Un test de
  contrat vérifie que le plancher déclaré dans `DESCRIPTION` est au
  moins la version qui introduit `ExtendedTask` (shiny 1.8.1) et
  `input_task_button()` / `bind_task_button()` (bslib 0.7.0) ; il ne
  vérifie pas que chaque fonction utilisée existe dans la version
  plancher.

- **Inventaire vidéo : la vue reprend le plan d’échantillonnage
  régénéré** (`R/mod_inventaire_video.R`). La liste et la carte des
  placettes lisaient `data/samples.gpkg` une seule fois, à l’ouverture
  du projet : un plan régénéré dans « Export terrain » n’apparaissait
  qu’après avoir rouvert le projet. La vue relit maintenant le plan à
  chaque incrément de `app_state$samples_refresh` et ne le remplace que
  s’il a changé : un enregistrement d’une autre couche (observations du
  plan d’actions, reGénération) ne remet ni la sélection ni la carte à
  zéro.

- **Inventaire vidéo : un CVAT au codage inconnu ne prive plus du projet
  QField** (mission 055, `R/service_inventaire_video.R`,
  `R/mod_inventaire_video.R`). Quand le cœur refuse le relief CVAT du
  projet (condition `nemeton_erreur_cvat_codage`, levée par
  `creer_projet_inventaire_video()` pour un fichier au codage inconnu,
  par exemple un `*_CVAT_8bit.tif` sans nodata déclaré), l’app relance
  la génération **une fois sans relief** au lieu d’échouer. Elle ne
  convertit rien : le codage reste l’affaire du cœur. La ligne d’état du
  relief passe à « absent — codage du fichier non reconnu » et une
  notification d’avertissement le dit. Toute autre erreur, ou un second
  échec, s’affiche comme avant. Sans effet avec le cœur 2026.11.45, qui
  ne lève pas cette condition.

- **reGénération : textes et test remis d’accord avec le forçage ERA5
  `timeseries`** (mission 050). L’infobulle du moteur annonce « jusqu’à
  4 requêtes au CDS » (une seule si le point tombe sur la grille 0,25°)
  et ne promet plus « quelques secondes ensuite », durée jamais mesurée
  (microclimf recalcule sur la grille même avec le forçage en cache), FR
  et EN. Les commentaires de `mod_regeneration.R` réservent les douze
  téléchargements mensuels au chemin classique. Le test d’échec
  `rsen_era5ts_echec` utilise la condition réellement levée par nemeton
  (message anglais). Aucun changement de comportement.

- **Étape « Indicateurs » de la chaîne : le nombre est celui du projet**
  (mission 048). Le panneau de progression, le rapport final et la
  modale de choix affichaient « 31 indicateurs, 12 familles » écrit en
  dur ; ils disent maintenant « Indicateurs (36 indicateurs, 12
  familles) » d’après les colonnes calculées du projet
  (`get_indicator_cols()`, jumeaux `_norm` exclus), familles comptées si
  elles ont au moins un indicateur. Avant tout calcul : « Indicateurs
  (12 familles) », sans nombre d’indicateurs. Singulier/pluriel gérés en
  FR et EN. L’aide du NDP ne cite plus « 31 indicateurs » ni « 12
  familles ».

### Dépendances

- Plancher relevé de 2026.11.42 à **2026.11.44** : les versions
  2026.11.42 et 2026.11.43 échouent sur une vraie réponse du CDS
  (variables scalaires, mission 042).
- Le test de contrat compare désormais la version de `nemeton` installée
  au plancher **lu dans `DESCRIPTION`** (et non plus à un chiffre
  recopié, 2026.11.35), pour que les deux ne divergent plus.

## nemetonshiny 2026.11.6 (2026-11-23)

Demande le cœur **nemeton \>= 2026.11.42** (`Imports`). Aucun changement
cassant.

### Changements

- **reGénération : suivi du forçage ERA5 par le jeu `timeseries`**
  (mission 040). Le compteur de téléchargement dit « requêtes i/n » (et
  non plus « mois i/n » : sur `timeseries` il compte des mailles-années,
  4 par point et par année). L’infobulle du moteur annonce quelques
  minutes par année et par point au premier calcul, quelques secondes
  ensuite.
- **Échec `timeseries` affiché tel quel.** Une erreur
  `rsen_era5ts_echec` du cœur arrive à l’utilisateur avec son message
  (cause et `options(nemeton.era5_source = "classique")`), au lieu du
  texte générique « acquisition interrompue ». L’app ne bascule jamais
  d’elle-même sur le chemin classique.

### Dépendances

- Plancher `Imports: nemeton (>= 2026.11.42)`.

## nemetonshiny 2026.11.5 (2026-11-23)

Release stable qui regroupe le cycle dev `2026.11.4.9001` à `.9002`
(missions 045 et 046, le détail de chaque entrée suit, plus bas). Elle
demande le cœur **nemeton \>= 2026.11.40** (`Imports`). Aucun changement
cassant.

### Ajouts

- **reGénération : l’attente dans la file du CDS s’affiche.** Pendant le
  téléchargement ERA5, la progression dit « mois 3/24 — en file CDS
  depuis 3 h 40 » ou « — en cours au CDS », au lieu d’un compteur figé
  pendant des heures ; sans notification ntfy (`.9002`).

### Correctifs

- **reGénération : textes ERA5 justes.** La source est nommée « ERA5 »
  (0,25°) et non ERA5-Land ; l’infobulle du moteur annonce plusieurs
  heures à deux jours au premier calcul (file du CDS), quelques minutes
  ensuite (`.9001`).

### Dépendances

- Plancher `Imports: nemeton (>= 2026.11.40)`.

### Détail du cycle dev 2026.11.4.9002 (2026-11-23) — publié dans 2026.11.5

> Mission 046.

### Ajouts

- **reGénération : l’attente dans la file du CDS s’affiche.** Pendant le
  téléchargement ERA5, la progression dit « mois 3/24 — en file CDS
  depuis 3 h 40 » (requête acceptée) ou « mois 3/24 — en cours au CDS »
  (requête en cours), au lieu d’un compteur figé pendant des heures. Le
  moteur traite `regen_expo:era5_attente` et `biljou:era5_attente` (un
  événement toutes les 5 min, sans notification ntfy).

### Dépendances

- `nemeton (>= 2026.11.40)` : émet l’événement `era5_attente`.

### Détail du cycle dev 2026.11.4.9001 (2026-11-23) — publié dans 2026.11.5

> Mission 045.

### Correctifs

- **reGénération : la source ERA5 est nommée correctement.** Le cœur
  télécharge `reanalysis-era5-single-levels` (ERA5, 0,25°), pas
  ERA5-Land : les textes (forçage, infobulle du moteur, aide,
  description BILJOU, commentaires) disent désormais « ERA5 ».
- **reGénération : durée annoncée réaliste.** L’infobulle du moteur
  annonce « plusieurs heures à deux jours au premier calcul (attente
  dans la file du CDS, ~12 requêtes par année), quelques minutes ensuite
  (cache partagé) » ; le message d’interruption ne parle plus de «
  throttle ».

## nemetonshiny 2026.11.4 (2026-11-23)

Release stable qui regroupe le cycle dev `2026.11.3.9001` à `.9003`
(missions 043 et 044, le détail de chaque entrée suit, plus bas). Elle
demande le cœur **nemeton \>= 2026.11.39** (`Imports`). Aucun changement
cassant. Le premier téléchargement E-OBS pèse **~4,3 Go par variable**,
puis il est partagé entre tous les projets.

### Correctifs

- **reGénération : un seul moteur vivant par projet.** Un nouveau
  lancement, l’arrêt du lancement enchaîné ou la fin de session arrêtent
  le moteur déjà actif sur le projet (marqueur
  `cache/regeneration/engine_run.json` passé au cœur) ; plus de moteurs
  ni de jobs CDS orphelins (`.9001`, `.9002`).
- **E-OBS : nouveau format du CDS.** Les téléchargements refonctionnent,
  par le cache global du cœur (un seul jeu de fichiers pour tous les
  projets) ; la détection des années n’est plus sautée ; `regen_eobs_rr`
  / `regen_eobs_tg` répondent `error` avec le motif du cœur quand rien
  n’est téléchargé, jamais `ok` ; le diagramme ombrothermique est
  calculé sur la fenêtre récente de dix ans (`.9003`).

### Dépendances

- Plancher `Imports: nemeton (>= 2026.11.39)`.

### Détail du cycle dev 2026.11.3.9003 (2026-11-23) — publié dans 2026.11.4

> Mission 044.

### Correctifs

- **E-OBS : nouveau format du CDS, cache partagé, plus de faux `ok`**
  (mission 044). Le CDS a retiré le champ `period` du jeu E-OBS : toutes
  les requêtes échouaient (« invalid request », run Colombière du
  2026-11-22), `regen_annees` était sauté et `regen_eobs_rr` /
  `regen_eobs_tg` affichaient `ok` sans rien avoir téléchargé. L’app ne
  passe plus de `cache_dir` projet à `load_eobs_source()` : le cœur
  utilise son **cache global** (un seul jeu de fichiers, ~4,3 Go par
  variable, partagé entre projets) ; `eobs_status.json` reste dans le
  projet. `regen_eobs_cached_nc()` retrouve le fichier par
  [`nemeton::eobs_cached_file()`](https://pobsteta.github.io/nemeton/reference/eobs_cached_file.html),
  avec repli sur l’ancien cache du projet. La fenêtre d’années se
  termine à l’année courante − 1. Les étapes `regen_eobs_rr` /
  `regen_eobs_tg` du « Tout calculer » et les toasts des boutons tirent
  leur statut de la valeur rendue par la tâche : `FALSE` donne `error`
  (message du cœur repris), jamais `ok`. Libellés : « ~4,3 Go au premier
  téléchargement, puis partagé entre projets ». Le cache contenant
  désormais la série depuis 1950, le **diagramme ombrothermique**
  (climatologie mensuelle du clic sur la maille) est calculé sur la
  **même fenêtre récente de dix ans** que le pipeline, et non plus sur
  1950-aujourd’hui ; l’étape `regen_eobs_tg` sans motif affiche son
  propre libellé d’échec.

### Dépendances

- **Plancher `nemeton (>= 2026.11.39)`** : nouvelle requête CDS (34.0e,
  `licence_type`), cache global par défaut (`cache_dir = NULL`) et
  export `eobs_cached_file()`.

### Détail du cycle dev 2026.11.3.9002 (2026-11-22) — publié dans 2026.11.4

> Plancher cœur.

### Dépendances

- **Plancher `nemeton (>= 2026.11.38)`** :
  `run_memory_capped(marker_path =)`, `capped_run_alive()`,
  `stop_memory_capped()` et l’enfant supervisé (mort avec son worker),
  plus la purge des jobs ERA5 orphelins. Sans eux, la protection « un
  seul moteur reGénération par projet » de la `.9001` reste inactive
  (garde de capacité, conservée).

### Détail du cycle dev 2026.11.3.9001 (2026-11-22) — publié dans 2026.11.4

> Mission 043.

### Correctifs

- **reGénération : un seul moteur vivant par projet** (mission 043). Un
  nouveau lancement (bouton ou étape du « Tout calculer ») arrête le
  moteur encore actif sur le projet et le dit
  (`regen_moteur_precedent_arrete`), avant d’effacer
  `engine_status.json` ; l’arrêt du lancement enchaîné pendant l’étape
  `regeneration` (bouton Arrêter, projet changé) arrête le moteur sans
  toast d’échec ; la fin de session arrête le moteur lancé par cette
  session. Le marqueur de run `cache/regeneration/engine_run.json` est
  passé au cœur. Tout est **sous garde de capacité** : un cœur sans
  `marker_path`, `capped_run_alive` ou `stop_memory_capped` (antérieur à
  2026.11.38, non encore tagué) garde le comportement actuel, sans
  erreur ; le plancher `nemeton` n’est pas modifié.

### Détail du cycle dev 2026.11.3.9000 (2026-11-22) — publié dans 2026.11.4

> Ouverture du cycle dev après la release v2026.11.3.

## nemetonshiny 2026.11.3 (2026-11-22)

Release stable qui regroupe le cycle dev `2026.11.2.9001` à `.9012`
(missions 005, 009 et 034 à 042, le détail de chaque entrée suit, plus
bas). Elle demande le cœur **nemeton \>= 2026.11.37** et **foretaccess
\>= 2.6.3** (`Imports`). Aucun changement cassant. **Relancez le
calcul** des projets existants pour que W1 et T4 en tiennent compte.

### Nouveautés

- **Inventaire vidéo : le CVAT du projet part dans le projet terrain**
  (`rasters/cvat.tif` du `.qgz`) quand il est déjà calculé ; rien n’est
  calculé sinon (`.9012`).
- **reGénération : le froid d’hiver écarte les essences gélives**
  (minimum décennal E-OBS par UGF, en tâche de fond et mis en cache) ;
  la fiche parcelle, le PDF et le prompt de l’IA affichent l’hiver
  décennal (`.9002`).
- **W1 lit les sources** BD TOPO (`water_points`) en plus du réseau
  hydrographique (`.9003`).
- **T4 : l’essence des libellés BD Forêt de groupe vient du cœur**
  (`resoudre_espar_bdforet()`, par SER) ; l’app ne tient plus de
  convention d’essence (`.9004`).

### Correctifs

- **Lancement enchaîné : chaque étape dit sa vraie erreur.** Desserte,
  typage, intégrité, accessibilité et correction LiDAR affichent le
  motif traduit et le détail du moteur au lieu d’un libellé générique ;
  une étape dont le service échoue n’est plus marquée « ok » ; le typage
  et l’intégrité sont ignorés, et non en échec, quand la desserte a
  échoué (`.9007`, `.9010`, `.9011`).
- **Typage de la desserte : un réseau sans route à créer finit « rien à
  typer »**, même sans volume P1 (`.9010`).
- **Une tuile IGN perdue n’est plus silencieuse** : l’étape réussit mais
  le rapport et l’onglet le disent ; l’alerte est reconnue par sa classe
  foretaccess et revient à chaque lancement tant que la couche est
  incomplète (`.9008`, `.9009`).
- Desserte sur une emprise de plus de 2 km : plus de plantage
  `.rbind_features` (foretaccess 2.6.1, `.9007`).
- Cadastre : le repli WFS IGN refonctionne avec happign 0.3 (`.9001`).
- [`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html)
  remplace
  [`future::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html),
  déprécié (`.9005`, `.9006`).

### Dépendances

- Plancher `Imports: nemeton (>= 2026.11.37)`, `foretaccess (>= 2.6.3)`
  ; `parallelly` passe en `Imports`.

### Détail du cycle dev 2026.11.2.9012 (2026-11-22) — publié dans 2026.11.3

> Mission 042.

### Ajouts

- **Inventaire vidéo : le CVAT du projet part dans le projet terrain.**
  `video_args_generation()` passe `cvat_path` à
  [`nemeton::creer_projet_inventaire_video()`](https://pobsteta.github.io/nemeton/reference/creer_projet_inventaire_video.html)
  quand le projet a déjà un CVAT précalculé (Byte 0-255 de
  `build_cvat_precomputed()`, à côté du MNT) ; le cœur l’écrit en
  `rasters/cvat.tif` du `.qgz`. Sans CVAT, l’argument n’est pas passé et
  rien n’est calculé (helper `.video_cvat_path()`). L’emprise du cœur
  est l’union des UGF + 50 m : hors du CVAT, la valeur est 0 (nodata).

### Dépendances

- `nemeton (>= 2026.11.37)` (argument `cvat_path`).

### Détail du cycle dev 2026.11.2.9011 (2026-11-22) — publié dans 2026.11.3

> Mission 041.

### Corrections

- **Le pipeline ne répond plus « ok » à une étape dont le service a
  échoué.** Les étapes enchaînées `desserte_integrite` et correction
  LiDAR de l’accessibilité répondaient « ok » dès que l’`ExtendedTask`
  réussissait, même quand `run_desserte_integrite()` /
  `run_desserte_lidar_correction()` rendaient
  `list(status = "error", reason = ...)`. Elles passent désormais par
  `pipeline_task_outcome()` (`R/service_pipeline.R`, décision pure) :
  erreur + motif traduit + `detail`, comme l’onglet ; les alertes de
  tuiles IGN perdues sur succès sont conservées (mission 038). Les deux
  `observe` orphelins deviennent des `observeEvent(task$status())`.
- **Motifs sans traduction.** `acc_correct_invariant_broken` (correction
  LiDAR ayant perdu des tronçons) s’affichait en clé brute : traduction
  FR/EN ajoutée, et un test vérifie que tout `reason = "..."` de
  `service_desserte.R` / `service_accessibility.R` a une entrée dans
  `TRANSLATIONS` (les `acc_profil_*` via la clé `profil_*`).

### Détail du cycle dev 2026.11.2.9010 (2026-11-21) — publié dans 2026.11.3

> Mission 040.

### Corrections

- **Typage de la desserte : un réseau sans route à créer finit « rien à
  typer » même sans volume P1.** Dans `run_desserte_typage()`, la
  lecture du réseau et le test `lignes` vide (`status = "empty"`,
  `desserte_typage_rien_a_typer`) passent désormais **avant** le bloc
  volume (préparation IFN, accès disque, comblement). Nouvel ordre :
  paquets, fichier réseau, parcelles, paramètres, **réseau vide**,
  préparation IFN / volume (`no_volume`), essence (`no_species`),
  vectorisation. Sur un parc urbain hors BD Forêt (« Parc de la
  colombière »), l’étape est ignorée au lieu d’échouer en `no_volume`.
- **Lancement enchaîné : le rapport du typage dit le vrai motif.**
  L’étape `desserte_typage` affichait toujours le libellé générique
  `desserte_typage_failed`. Un helper commun
  (`pipeline_reason_message()`, `R/service_pipeline.R`) construit le
  message à partir de `reason` (puis `detail`) ; il sert au rapport, à
  la notification de l’onglet et à `pipeline_engine_outcome()`.

### Détail du cycle dev 2026.11.2.9009 (2026-11-21) — publié dans 2026.11.3

> Mission 039. Demande **foretaccess \>= 2.6.3** (`Imports`).

### Corrections

- **L’alerte « tuile IGN perdue » est reconnue par sa classe, plus par
  son texte.** `.capturer_alertes_tuiles()` (`R/service_desserte.R`)
  intercepte la classe `foretaccess_tuiles_perdues` que foretaccess
  2.6.3 ajoute à l’avertissement : une reformulation du texte ne la fait
  plus échapper à la capture, et un autre avertissement qui parlerait de
  « tuile » et de « WFS » n’est plus étouffé à tort. Les autres
  avertissements passent inchangés.
- **L’alerte revient à chaque lancement tant que l’IGN ne rend pas la
  couche entière.** foretaccess 2.6.3 n’écrit plus de cache pour une
  couche incomplète (et supprime l’ancien) : le run suivant retente
  l’IGN au lieu de rejouer sans rien dire une couche amputée. Une fausse
  alarme est aussi corrigée : si toutes les tuiles échouent mais que
  l’emprise entière passe, aucune alerte.

### Dépendances

- **Plancher `foretaccess (>= 2.6.3)`** : classe
  `foretaccess_tuiles_perdues`, pas de cache pour une couche incomplète,
  fausse alarme corrigée.

### Détail du cycle dev 2026.11.2.9008 (2026-11-21) — publié dans 2026.11.3

> Mission 038. Demande **foretaccess \>= 2.6.2** (`Imports`).

### Corrections

- **Une tuile IGN perdue n’est plus silencieuse : l’étape réussit, mais
  son rapport et l’onglet le disent.** foretaccess 2.6.2 retente chaque
  tuile WFS 3 fois, puis, si elle reste perdue, rend une couche
  **incomplète** avec un simple avertissement (« N tuile(s) WFS sur M en
  echec… ») que les `tryCatch(error = )` de l’app laissaient se perdre.
  Un helper (`.capturer_alertes_tuiles()`, `R/service_desserte.R`)
  enveloppe les appels `acquire_desserte()` et `acquire_foret()` (les
  seuls à passer par le WFS ; `acquire_mnt()`, WMS, n’émet rien) dans
  [`withCallingHandlers()`](https://rdrr.io/r/base/conditions.html), ne
  retient et n’étouffe que ces avertissements, et les rend dans le champ
  `avertissements` du résultat (capture **dans** le worker, pas de
  relais `future`). Sites couverts : `run_desserte()`,
  `run_desserte_optimiser()`, `run_desserte_osm()`,
  `run_desserte_detection()`, `.acquire_mnt_desserte()` (donc
  `run_accessibility()` et `run_desserte_lidar_correction()`) et le
  masque forêt d’`run_accessibility()`. Le message complet (dernière
  ligne : l’erreur de l’IGN) est calculé une fois
  (`pipeline_alertes_message()`, clé `tuiles_en_echec`) : il va dans le
  rapport du lancement enchaîné **sur une étape `ok`**
  (`pipeline_answer(…, "ok", message)`, le rapport affiche déjà le
  message de toute étape) et dans une notification `warning` de
  l’onglet. `pipeline_engine_outcome()` expose `alerte`. L’alerte ne
  vaut que pour le run qui l’a vue : foretaccess met en cache la couche
  incomplète et la rejoue ensuite sans rien dire.

### Dépendances

- **Plancher `foretaccess (>= 2.6.2)`** : la 2.6.2 retente chaque
  requête IGN (WFS et WMS) 3 fois avant de perdre une tuile, et émet
  l’avertissement ci-dessus.

### Détail du cycle dev 2026.11.2.9007 (2026-11-21) — publié dans 2026.11.3

> Mission 037.

### Corrections

- **Lancement enchaîné : le rapport des étapes desserte, typage de la
  desserte et accessibilité montre la vraie erreur**, plus seulement «
  Vérifiez la connexion réseau ». Un helper commun
  (`pipeline_error_message()`, `R/service_pipeline.R`) ajoute au message
  traduit le `detail` du moteur (sans codes ANSI, tronqué à 300
  caractères) ; le même message sert à la notification de l’onglet et à
  `pipeline_answer()`. Les clés `desserte_desserte_failed` et
  `accessibility_desserte_failed` n’accusent plus le réseau d’office.
  Quand l’étape `desserte` échoue dans un run, `desserte_typage` du même
  run est marquée « ignorée » (clé `pipeline_skip_desserte_ko`) au lieu
  d’un échec en cascade ; `desserte_integrite` est ignorée de la même
  façon (sans lancer la tâche). La décision de fin de tâche des moteurs
  (statut, message, run à mémoriser) est un helper pur,
  `pipeline_engine_outcome()`, testé directement. Les étapes de
  correction d’accessibilité et de contrôle d’intégrité de la desserte
  remontent aussi l’erreur réelle de la tâche (`pipeline_task_error()`)
  au lieu d’un « Erreur » nu.

### Dépendances

- **Plancher `foretaccess (>= 2.6.1)`** : la 2.6.1 corrige
  `.rbind_features`, qui plantait
  (`character string is not in a standard unambiguous format`) dès que
  l’emprise de la desserte dépassait une tuile WFS de 2 km (projet «
  Parc de la colombière »).

### Détail du cycle dev 2026.11.2.9006 (2026-11-17) — publié dans 2026.11.3

> Mission 009.

### Corrections

- **Les deux derniers appels à
  [`future::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html)
  de `test-service_compute.R` passent à
  [`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html)**
  (tests de plafond de `.resolve_parallel_workers()`) : même plafond que
  le code depuis la mission 005, plus d’avertissement de dépréciation de
  `future`. Tests seuls, aucun changement dans `R/`.

### Détail du cycle dev 2026.11.2.9005 (2026-11-17) — publié dans 2026.11.3

> Mission 005.

### Corrections

- **`.resolve_parallel_workers()` appelle
  [`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html)**
  au lieu de
  [`future::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html),
  déprécié : l’avertissement émis une fois par session faisait échouer
  `test-service_monitoring_wiring.R` (`expect_silent`) lancé seul.
  `parallelly` passe en `Imports` (déjà installé via `future`). Les deux
  tests de plancher de `test-service_compute.R` simulent désormais
  [`parallelly::availableCores`](https://parallelly.futureverse.org/reference/availableCores.html).
  Le fichier revient dans le niveau rapide de `.claude/test-command`.

### Détail du cycle dev 2026.11.2.9004 (2026-11-16) — publié dans 2026.11.3

> Mission 036. Demande le cœur **nemeton \>= 2026.11.35** (`Imports`).

### Nouveautés

- **T4 : l’essence des libellés BD Forêt de groupe vient du cœur**
  ([`nemeton::resoudre_espar_bdforet()`](https://pobsteta.github.io/nemeton/reference/resoudre_espar_bdforet.html),
  2026.11.35). L’app lui passe le libellé et la **SER de chaque UGF** ;
  pour « Chênes décidus », « Pin laricio, pin noir », « Sapin, épicéa »…
  le cœur retient l’essence au plus fort volume à l’hectare de l’IFN
  dans la SER (puis la GRECO, puis la France). Les libellés génériques
  (Feuillus, Conifères, Mixte) restent `NA`, donc `skipped_no_essence`,
  et c’est juste. À Couchey (SER C20), « Chênes décidus » donne 03
  (chêne sessile) et « Pin laricio, pin noir » donne 54 (pin noir
  d’Autriche) : les 34 UGF `skipped_no_essence` redeviennent
  calculables, sauf Feuillus / Conifères / Mixte. Une `essence` déjà
  fournie sur les unités reste prioritaire.
- **Retrait de la convention « Sapin, épicéa » → ESPAR 61**
  (`.T4_ESPAR_SAPIN_EPICEA`, `.t4_essence_melange()`) : l’app ne tient
  plus aucune convention d’essence. Le cœur donne 61 au niveau national
  ; dans une SER où l’épicéa domine, il donne 62 : c’est voulu.
- **Relancez le calcul** des projets existants pour que T4 en tienne
  compte : l’app n’invalide pas les `indicators.parquet` d’elle-même.

### Détail du cycle dev 2026.11.2.9003 (2026-11-16) — publié dans 2026.11.3

> Demande le cœur **nemeton \>= 2026.11.34** (`Imports`).

### Nouveautés

- **W1 lit les sources** (mission 035, cœur 2026.11.34) : le calcul
  télécharge la couche BD TOPO `detail_hydrographique` entière, sans
  filtre (le cœur retient les natures `Source`, `Source captée` et
  `Résurgence` « En service »), sur la même emprise élargie de 500 m que
  le réseau hydrographique, et la passe au cœur sous le nom
  `water_points`. Une UGF sans cours d’eau prend alors sa distance au
  plus proche cours d’eau ou source. Couche vide : c’est une mesure,
  elle est passée. Échec du WFS : la couche est absente, W1 se replie
  sur le réseau de surface (pas de NA). **Relancez le calcul** des
  projets existants pour que W1 tienne compte des sources : l’app
  n’invalide pas les `indicators.parquet` d’elle-même. À Couchey, le
  Trou de Fiat donne un bonus à 6 UGF (de 3,5 à 40,6) ; les fontaines et
  le lavoir sont écartés par le cœur.

### Détail du cycle dev 2026.11.2.9002 (2026-11-16) — publié dans 2026.11.3

> Mission 034.

### Nouveautés

- **reGénération, le froid d’hiver écarte les essences gélives** (cœur
  **nemeton \>= 2026.11.32**, plancher `Imports` relevé). À Couchey, le
  classement des essences mettait en tête le Pin d’Alep, le Pin brutia
  et le Pin des Canaries : rien ne tenait compte du froid. Après
  l’analyse, une tâche de fond calcule une fois le minimum décennal
  E-OBS TN de chaque UGF
  ([`nemeton::regen_tmin_decennale()`](https://pobsteta.github.io/nemeton/reference/regen_tmin_decennale.html),
  environ 15 minutes au premier passage), le pose sur les unités, et
  `regen_rank_species()` écarte alors les essences qui ne tiennent pas
  ce froid. Le résultat est mis en cache dans le projet
  (`cache/regeneration/tmin_decennale.csv`, clé = UGF + position) et
  relu à la réouverture, sans recalcul. Si E-OBS est indisponible,
  l’avertissement est affiché et le classement reste celui d’avant.
- **Fiche parcelle** : la fiche affiche « hiver décennal : −13,2 °C » et
  le nombre d’essences écartées pour le froid. Une UGF où toutes les
  essences sont écartées (`rank = NA`, facteur `froid_hiver`) le dit en
  clair, sans « NA/100 », dans la fiche, l’export PDF et le prompt de
  l’IA. L’hiver décennal figure aussi dans les conditions de station du
  PDF et du prompt.
- Pendant ce calcul, les autres boutons de calcul de l’onglet sont
  grisés (un seul worker lourd à la fois).

### Détail du cycle dev 2026.11.2.9001 (2026-11-16) — publié dans 2026.11.3

### Correctifs

- **Cadastre, repli WFS cassé** : quand l’API Cadastre (Etalab) est
  indisponible, l’app se replie sur le WFS IGN par happign. Depuis
  happign 0.3, `get_wfs()` n’accepte plus `spatial_filter` (« unused
  argument ») : le repli échouait toujours et aucune parcelle ne se
  chargeait. L’appel passe par `predicate = happign::intersects()`. Vu
  en CI (`R-CMD-check-oldrel` sur `main`, API Cadastre indisponible le
  2026-11-15).

### Détail du cycle dev 2026.11.2.9000 (2026-11-15) — publié dans 2026.11.3

> Ouverture du cycle dev après la release v2026.11.2.

## nemetonshiny 2026.11.2 (2026-11-15)

Release stable qui regroupe le cycle dev `2026.11.1.9001` à `.9008`
(missions 027 à 033, le détail de chaque entrée suit, plus bas). Elle
demande le cœur **nemeton \>= 2026.11.30** (`Imports`). Aucun changement
cassant pour les clients MCP : le contrat `nemetonmcp` gagne seulement
le champ `indicateurs_perimes` ; `nemetonmcp` doit être réinstallé pour
en profiter.

### Nouveautés

- **T4, vitalité dynamique** (cœur 2026.11.28) : calculé avec l’essence
  dominante en code IFN `ESPAR` et la SER des UGF ; statuts traduits ;
  la vue famille T affiche l’accroissement observé et attendu (`.9004`).
- **Inventaire vidéo au schéma Groma 1.6.0** (cœur 2026.11.29 et
  2026.11.30) : réception du terrain et état « saisie reçue, sans vidéo
  » dans « Suivre » ; intégration de `terrain.zip` sans copie de QField
  ; trois nouvelles alertes traduites avec leur détail ; rayon 15 m
  (`.9005`). « Récupérer » ne retélécharge plus un `terrain.zip`
  inchangé et le bilan donne la part des arbres mesurés au ruban
  (`.9008`).
- **Import Marculus** des CSV `FormatCsv;6` à `;8` et des clés
  `.marsync` correspondantes, avec avertissement sur un lot aux formats
  mélangés (`.9002`).
- Synthèse : champ `indicateurs_perimes` (`.9003`).

### Changements visibles

- Tarifs proposés à Marculus : niveau forêt seul, numéros \> 0,
  millésime `2011-2025` sans « IFN », clé `tarifsProposes` omise quand
  rien ne reste ; message de fin d’export réécrit (`.9006`).

### Correctifs

- La synthèse (et `resume_projet`) compte les UGF du projet : plus de «
  0 unité de gestion » quand les indicateurs sont périmés (`.9003`).
- Une réponse BD TOPO vide est une mesure : W1 = 0, et non NA ; réseau
  hydrographique sur une emprise élargie de 500 m (`.9007`).
- Description de la famille T alignée sur le cœur 2026.11.28 (`.9001`).

### Dépendances

- Plancher `Imports: nemeton (>= 2026.11.30)`.

### Détail du cycle dev 2026.11.1.9008 (2026-11-15) — publié dans 2026.11.2

> Mission 033 : téléchargement incrémental de `terrain.zip` et part des
> diamètres au ruban (cœur nemeton 2026.11.30).

### Nouveautés

- **Inventaire vidéo — « Récupérer » incrémental** : les fichiers du
  serveur Groma sont téléchargés dans un dossier stable du projet
  (`data/inventaire_video/serveur`, plus de dossier temporaire) et le
  tableau d’état du serveur est transmis au cœur (`etat =`) : un
  `terrain.zip` dont `terrain_envoye_le` n’a pas changé n’est pas
  redemandé. Sans projet ouvert, repli sur un dossier temporaire.
- **Bilan d’intégration** : par placette, « x arbres sur n mesurés au
  ruban » (`dbh_ruban` du cœur) ; rien quand la part est inconnue
  (projet antérieur au schéma 1.4.0).

### Dépendances

- Plancher `Imports: nemeton (>= 2026.11.30)` (l’argument `etat`
  n’existe pas avant).

### Détail du cycle dev 2026.11.1.9007 (2026-11-15) — publié dans 2026.11.2

> Mission 032 : une réponse BD TOPO vide est une mesure.

### Correctifs

- **W1 = NA sur Couchey** : quand le WFS BD TOPO répond sans erreur avec
  0 objet (aucun cours d’eau, route ou bâtiment dans l’emprise),
  `download_ign_bdtopo()` écrit et rend une couche **vide** en
  Lambert-93 (avec son `.bbox.json`, donc pas de réinterrogation du WFS
  à chaque calcul) au lieu de `NULL`. Le cœur reçoit une couche fournie
  mais vide : W1 = 0, et non NA. Un échec (erreur réseau, `NULL` de
  happign) reste `NULL`, donc NA. Vaut pour `water_network`,
  `water_surfaces`, `roads` et `buildings` ; l’avertissement « aucune
  donnée trouvée » ne s’affiche plus pour une absence avérée.
- **Emprise du réseau hydrographique** : `water_network` est téléchargé
  sur l’emprise des parcelles élargie de 500 m (`proximity_m` de W1),
  pour qu’un tronçon à 100-500 m compte dans le bonus de proximité.
  L’emprise élargie est celle du cache : un ancien cache plus étroit est
  retéléchargé au prochain calcul (rien à migrer).
- Le masque du MNH (`sanitize_chm`, P2) saute une couche bâtiments ou
  eau vide au lieu de la lui passer.

### Détail du cycle dev 2026.11.1.9006 (2026-11-15) — publié dans 2026.11.2

### Correctifs

- Tarifs Schaeffer proposés à Marculus (mission 028) : le `.marsync`
  n’émet plus dans `tarifsProposes` que les propositions du niveau
  `foret` à numéro strictement positif ; le téléphone recalcule SER,
  GRECO et national. Les numéros ≤ 0 (formule sans borne basse sur un
  faible volume) sont écartés. `conseille` n’est gardé que s’il désigne
  un type conservé ; une essence sans type conservé disparaît ; la clé
  `tarifsProposes` est **omise** quand plus aucune essence ne reste (et
  non plus [`{}`](https://rdrr.io/r/base/Paren.html)). Le filtre
  s’applique à l’émission : un cache déjà écrit donne le bon lot sans
  recalcul, et le cache garde tous les niveaux.
- `millesimeTarifs` est émis sous la forme nue `2011-2025` (celle de
  Marculus), sans préfixe « IFN », caches anciens compris. Le contrôle
  croisé SER/millésime du Plan d’actions utilise le même helper.
- Cas « aucune essence au niveau forêt » (Couchey) : message dédié, clé
  `marculus_export_tarifs_aucun` (« Aucun numéro de tarif proposé au
  niveau forêt (N essences examinées) ; Marculus calcule les tarifs sur
  le téléphone. »), au lieu de « pour 0 essences sur N ».
- Message de fin d’export : « Numéros de tarif proposés au niveau forêt
  pour X essences sur Y ; les autres niveaux sont calculés sur le
  téléphone » (clé `marculus_export_tarifs_fmt` réécrite, deux
  paramètres au lieu de cinq).

### Détail du cycle dev 2026.11.1.9005 (2026-11-15) — publié dans 2026.11.2

> Mission 030 : inventaire vidéo, schéma Groma 1.6.0 (cœur nemeton
> 2026.11.29).

- **Plancher** `Imports: nemeton (>= 2026.11.29)` :
  `importer_inventaire_video(terrain = )` n’existe pas avant.
- **Suivre** : colonne « Terrain » (« Terrain reçu le jj/mm/aaaa hh:mm
  », heure de Paris, vide si rien reçu) ; état `sans_paquet` (« Saisie
  reçue, sans vidéo ») rangé entre « À faire » et « Provisoire ».
- **Intégrer** : « Récupérer les résultats » télécharge `terrain.zip`
  (placettes définitives : les quatre fichiers ; placettes à saisie
  seule : `terrain.zip` seul, sans avertissement 404) et le passe à
  l’import par `terrain =`. La copie de QField devient facultative ;
  sans elle, le `terrain_integre.gpkg` précédent (source de l’état local
  de « Suivre ») est conservé. Photos sous `data/photos/<plot_id>/` (le
  cœur les y copie ; rien dans l’app ne les efface).
- **Alertes d’import** affichées dans le bilan :
  `terrain_serveur_prefere`, `saisie_qfield_ignoree` et
  `centre_telephone` traduits fr/en, avec la colonne `detail` ; un motif
  inconnu reste tel quel. Un centre au GNSS du téléphone sort en
  avertissement de validation (`qualite_gnss`), jamais en erreur
  bloquante.
- **Rayon** proposé : 15 m (au lieu de 20).
- **Suivre sans copie QField** : l’état local lit aussi
  `etat_traitement` dans `data/field_data.gpkg` (lecture seule) ;
  `terrain_integre.gpkg` n’est ni recréé ni écrasé, et gagne pour une
  placette présente des deux côtés.
- **Téléchargement** : le repli de `video_telecharger()` ne retient plus
  que les fichiers `<plot_id>_<fichier>` de l’appel (plus tout le
  dossier).
- **Alertes d’import** : un motif sans clé i18n est regroupé sous «
  Autre alerte : ` » (jamais le code brut seul).`
- Non traités (hors plancher 2026.11.29) : téléchargement incrémental
  `etat =` et part `dbh_ruban` (cœur 2026.11.30).

### Détail du cycle dev 2026.11.1.9004 (2026-11-15) — publié dans 2026.11.2

### Nouveautés

- **T4, vitalité dynamique** (spec 068, `nemeton` \>= 2026.11.28,
  mission 029) : l’accroissement de la hauteur dominante observé sur la
  série FORMS-T est comparé à celui attendu de placettes IFN
  comparables. T4 est calculé après T3 et reste `NA` sans série FORMS-T
  ; il ne pèse alors sur aucun indice.
  - L’app fournit au cœur l’**essence dominante en code IFN `ESPAR`**
    (libellé BD Forêt passé par `resoudre_espar()`) et la **SER** des
    UGF (`ensure_ugf_ser()`, aussi hors mode IFN, cache
    `data/ugf_ser.rds`). Une essence sans correspondance reste `NA`
    (statut `skipped_no_essence`), jamais un code deviné, hormis la
    convention ci-dessous.
  - Les coupes sont lues dans la colonne T3 brute, déjà calculée ; la
    série FORMS-T chargée pour T2 sert aussi à T4 (un seul chargement).
  - Les six statuts `skipped_*` sont traduits (FR/EN) sous la carte
    grise de la vue famille T.
  - La vue famille T affiche, sous la carte T4, l’accroissement observé
    et attendu (m / 5 ans), la hauteur dominante, le nombre de placettes
    analogues, et la mention fixe « Référence construite en
    Bourgogne-Franche-Comté, climat 2019-2023 ». Ces colonnes (`.t4_*`)
    traversent la persistance des résultats.
- Convention : « Sapin, épicéa » (et variantes mêlant sapin et épicéa) →
  ESPAR 61, révisable (`.T4_ESPAR_SAPIN_EPICEA`).
- Plancher `Imports: nemeton (>= 2026.11.28)`.
- Hors périmètre : NDP 3 (`accroissement_hdom_finn()`).

### Détail du cycle dev 2026.11.1.9003 (2026-11-15) — publié dans 2026.11.2

### Correctifs

- La synthèse compte les UGF du projet, plus les lignes de scores :
  `project_synthesis_summary()` (donc `projet_lire()$synthese`,
  `resume_projet`) rendait `n_ugf = 0` quand les indicateurs étaient
  périmés ou jamais calculés (Couchey, 63 UGF, après `croiser_onf`).
  Source : `project$ugs`, à défaut `metadata$ug_count`, à défaut les
  scores, à défaut 0.

### Nouveautés

- Champ `indicateurs_perimes` (logique) dans la synthèse : `TRUE` quand
  il n’y a plus d’`indicators.parquet` mais au moins un
  `indicators.perime-*.parquet` (scores à recalculer). Ajout seul au
  contrat `nemetonmcp` (`CONTRAT.md`) ; `nemetonmcp` doit être
  réinstallé pour que sa fiche en profite.

### Détail du cycle dev 2026.11.1.9002 (2026-11-15) — publié dans 2026.11.2

> Mission 027 : import Marculus des CSV `FormatCsv;6` à `;8` et des clés
> `.marsync` correspondantes.

- **Lecture** de `TarifsEssence`, `SteresParM3` (format 6),
  `CommuneInsee`, `Ser`, `MillesimeTarifs` (7), `PartsLot` (8) et de
  `partsLot` du `.marsync` (une essence absente compte tige et
  houppier), rangées dans `reglages_terrain` (`tarifs_essence`,
  `steres_par_m3`, `commune_insee`, `ser`, `millesime_tarifs`,
  `parts_lot`, `format_csv`). Numéro de tarif ignoré pour `AUCUN` et
  `EMERGE` ; `SCHAEFFER_INTERMEDIAIRE` et `SCHAEFFER_TRES_LENT`
  acceptés. Aucune de ces clés n’est réémise vers le téléphone.
- **Sens du volume au lot** : le résumé de martelage indique les parties
  comptées au lot (format 8) ou la règle ancienne (formats 5 à 7).
  Contrôle croisé : mention si la SER ou le millésime relus diffèrent de
  ceux émis par l’application, sans rien corriger.
- **Formats mélangés** : chaque tige garde le numéro de format du
  fichier d’où elle vient (`formatCsv` ; `.marsync` : 8 si `partsLot`
  est présent, sinon inconnu). Si un contexte mêle des tiges des formats
  ≤ 7 et ≥ 8 (second fichier ne portant qu’une partie des tiges), le
  résumé affiche un avertissement « réexportez tout le contexte depuis
  Marculus » et n’affiche plus la ligne des parties comptées.
- Le contrôle SER/millésime compare au cache de tarifs **actuel** du
  projet : fausse alerte possible si ce cache a été recalculé depuis
  l’émission.
- Texte d’aide d’import : « FormatCsv;2 à 8 ».

### Détail du cycle dev 2026.11.1.9001 (2026-11-15) — publié dans 2026.11.2

### Correctifs

- Description statique de la famille T alignée sur nemeton 2026.11.28 («
  … pression de coupe rase et vitalité dynamique ») :
  `test-utils_i18n_families.R` échouait sur `main` depuis la sortie du
  cœur, tiré par `@*release`.

## nemetonshiny 2026.11.1 (2026-11-15)

Release stable qui regroupe le cycle dev `2026.10.18.9001` à `.9018` (le
détail de chaque entrée suit, plus bas). Elle accompagne l’adaptation de
`nemetonmcp` (branche `adaptation-nemetonshiny-2026-11`, essai VICTOR
sur Couchey validé le 2026-11-14).

### Changements cassants

Pour les clients MCP (VICTOR, AIGORA, `nemetonmcp`) et pour tout code
qui lit les objets internes du contrat (`CONTRAT.md`, section « API pour
nemetonmcp »).

- **Forme des erreurs MCP** : une erreur d’outil est marquée `isError`
  côté client ; JSON
  `{ok, classe, code, langue, erreur, action, candidats}`, messages et
  actions suivantes en FR ou EN (`.9002`). Un job de fond en échec rend
  `ok = false` et ces champs au premier niveau d’`etat_calcul`, sans
  `isError` (`.9009`).
- **Jeton de confirmation des écritures** : `appliquer_ugf` et
  `croiser_onf` n’écrivent plus au premier appel ; sans `jeton` ils
  rendent `confirmation_requise` (`apercu`, `jeton`, `expire_a`), et
  seul un second appel portant le jeton écrit (ADR 0002, `.9005`). Jeton
  à usage unique, valable 10 minutes, conservé sur disque pour survivre
  au redémarrage du serveur (`.9007`). Un client qui enchaînait un seul
  appel ne modifie plus le projet. `mcp_appliquer_ugf()` et
  `mcp_croiser_onf()` gagnent l’argument `jeton`.
- **Outils longs en tâche de fond** : `generer_rapport` et le 2e appel
  de `croiser_onf` rendent aussitôt `ok`, `projet`, `job_id`, `type` ;
  le résultat se lit dans `etat_calcul` (`statut = "termine"`, nouveau
  champ `type`). Un seul job à la fois par projet (`calcul_en_cours`) ;
  `annuler_calcul` répond `annule = false` pendant un rapport ou un
  croisement ONF (`.9009`).
- **Formats de `resume_projet` et de la Synthèse** : `updated_at` passe
  en ISO 8601 avec fuseau Europe/Paris ; les scores de famille passent à
  2 décimales (53,3 devient 53,33), y compris
  `projet_lire()$synthese$families$score` (`.9006`, `.9008`).
- **Contrat `nemetonmcp`** : 33 objets internes. `lock_status` et
  `find_action_index` en sortent (plus appelés par `nemetonmcp`) ;
  `.mcp_vers_outil`, `.mcp_garde_ecriture`, `.mcp_jeton_emettre` et
  `.mcp_jeton_consommer` y entrent, désormais appelés (`.9018`, mission
  025).
- **FAST** : choisir une strate ne recalcule plus FAST, les quartiles
  sont ceux de l’union des UGF (`_tot`) (`.9010`).

### Nouveautés

- Fiches PDF par UGF du Plan d’actions, un PDF ou un ZIP (mission 024,
  `.9017`).
- Serveur MCP : annotations des dix outils (`.9003`), noms de projet
  dictés résolus de façon tolérante (`.9004`), `resume_projet` rend tout
  l’écran Synthèse (`.9006`), outils longs en tâche de fond (`.9009`).
- Table des familles unique pour l’écran, l’API et le MCP (`.9008`).

### Changements visibles

- Plan de validation : classe saine transparente et couleurs propres à
  chaque moteur (`.9016`) ; « Aucune alerte dans cette strate » au lieu
  de « zone saine » (`.9015`).
- Alignement sur nemeton 2026.11.14 : N5 et B5 existent dans le cœur,
  pas encore dans l’interface (`.9001`).

### Correctifs

- Plan de validation FORDEAD et RECONFORT lus sur `_tot` puis découpés à
  la strate (`.9012`, `.9014`).
- Tests de comptage des indicateurs dérivés du cœur (`.9001`).
- Nettoyage de code mort FAST (`.9011`, `.9013`).

### Détail du cycle dev 2026.10.18.9018 (2026-11-15) — publié dans 2026.11.1

### Changements cassants : contrat nemetonmcp ramené à 33 objets (mission 025)

- `lock_status` et `find_action_index` sortent du contrat `nemetonmcp`
  (CONTRAT.md, section « API pour nemetonmcp ») : `nemetonmcp` (branche
  `adaptation-nemetonshiny-2026-11`, `5cc3364`) ne les appelle plus. Les
  fonctions restent dans l’app.
- L’exception `pas_encore` du test de contrat est retirée : `nemetonmcp`
  appelle désormais `.mcp_vers_outil`, `.mcp_garde_ecriture`,
  `.mcp_jeton_emettre` et `.mcp_jeton_consommer`. L’ensemble appelé
  égale l’ensemble du contrat (33 objets, vérifié sur l’arbre
  `nemetonmcp`).

### Détail du cycle dev 2026.10.18.9017 (2026-11-14) — publié dans 2026.11.1

### Nouveautés : fiche PDF par UGF du Plan d’actions (mission 024, issue [\#20](https://github.com/pobsteta/nemetonshiny/issues/20))

- Nouveau bouton « Fiches PDF par UGF » dans l’onglet Plan d’actions.
  Une seule UGF sélectionnée : un PDF. Plusieurs sélectionnées : un ZIP
  des seules UGF sélectionnées. Aucune sélection : un ZIP de toutes les
  UGF ayant des actions visibles. Une UGF sélectionnée sans action
  visible est ignorée ; s’il n’en reste aucune, erreur explicite (jamais
  de ZIP vide).
- Une UGF dont le rendu échoue est ignorée et listée dans `erreurs.txt`
  à l’intérieur du ZIP ; si toutes échouent, erreur. Plafond de 30 UGF
  par export. Noms de fichiers sans collision
  (`<projet>_fiche_<UGF>.pdf`, suffixe `ug_id` quand deux libellés
  s’aplatissent pareil).
- Copie archivée dans `exports/` (`<projet>_fiche_<UGF>.pdf` ou
  `<projet>_fiches_ugf.zip`), sans jamais écraser
  `<projet>_action_plan.pdf`.
- Gabarit PDF : paramètre `mode` (page de titre au nom et à la surface
  de l’UGF en mode fiche), nouvelle section « Sources » par action
  (seulement si l’extrait est renseigné ; origine `family_X` traduite
  avec les familles du cœur, autre code affiché tel quel), actions
  triées par année (PDF du projet compris), en-tête YAML traduit FR/EN.
- Préparation en tâche de fond (modèle Marculus, décision de Pascal) :
  le bouton visible fige la cible au clic, lance le rendu dans un worker
  (`ExtendedTask`), se désactive pendant le travail et refuse un 2e
  lancement ; un lien masqué, cliqué par le serveur à la fin, ne fait
  que copier le fichier prêt (+ archive `exports/`). Progression « Fiche
  i sur N » : le worker l’écrit dans un petit fichier lu par un
  `reactivePoll` (500 ms). Helpers `.action_plan_sheet_job()`,
  `.action_plan_progress_write/read()`, `.action_plan_sheets_run()`.
- Code : constructeur pur `.build_action_plan_pdf_data()` (testable sans
  Quarto), `generate_action_plan_ug_sheets()`, helper
  `.action_plan_sheet_targets()` appelé par `filename` et `content`.
  Clés i18n `action_plan_sheets_*`. Tests : `test-action_plan_sheets.R`.
- Hors périmètre : totaux de quantité (volume, surface) de l’issue
  [\#20](https://github.com/pobsteta/nemetonshiny/issues/20).

### Détail du cycle dev 2026.10.18.9016 (2026-11-14) — publié dans 2026.11.1

### Changements visibles : surcouche du Plan de validation, classe saine transparente et couleurs de chaque moteur (mission 023)

- Sur la carte du Plan de validation, la classe saine est transparente
  pour FAST, FORDEAD et RECONFORT (fond de carte visible sous la forêt
  saine). RECONFORT : sa classe saine (1) n’est plus peinte en jaune
  pâle, et 0 / sans donnée restent transparents.
- Les classes d’alerte ont la couleur de la carte de santé du même
  moteur : FAST prend sa palette (classe 4 « sévère » en rouge foncé,
  plus en quasi-noir « sol nu » de FORDEAD), RECONFORT prend orange /
  rouge, FORDEAD est inchangé.
- Nouvelle légende de la surcouche, limitée aux classes peintes
  (libellés existants de chaque moteur).
- Une seule source de vérité des couleurs par moteur :
  `.FAST_ALERT_CLASS_COLORS` et `.FORDEAD_SEVERITY_COLORS` (cartes de
  santé et surcouche), `.RECONFORT_CLASSIF_COLORS` existante. Helper
  `.validation_overlay_style()`.
- Inchangés : opacité de la surcouche, marqueurs, plan trend. Tests :
  `test-mod_validation_sampling_overlay.R`.

### Détail du cycle dev 2026.10.18.9015 (2026-11-14) — publié dans 2026.11.1

### Changements visibles : « Aucune alerte dans cette strate » au lieu de « zone saine » (mission 022)

- Sur une strate (`_res`, `_feu`, `_mix`) sans aucune alerte alors que
  la zone entière (`_tot`) en compte, les Alertes FAST, la Carte FORDEAD
  (couche sévérité) et la Carte RECONFORT (couche classification)
  affichent « Aucune alerte dans cette strate » avec le rappel « La zone
  entière (\_tot) compte N pixels en alerte (≈ H ha) », en bleu
  informatif (bandeau `alert-info`, carte `border-info`), au lieu d’un «
  zone saine » vert qui laissait croire que toute la forêt était saine.
- Inchangé : strate = `_tot`, projet sans `_tot`, strate sans aucune
  donnée (hors emprise), `_tot` sans alerte non plus (vert actuel pour
  FAST et FORDEAD, rien pour RECONFORT), couches score et probabilité de
  RECONFORT. Le sol nu FORDEAD (classe 4) compte comme alerte, comme
  avant.
- Nouveau `R/utils_sante_strate.R` (comptage de pixels déjà classés par
  le cœur, aucune règle métier). RECONFORT relit la seule couche
  `classification` de `_tot` (bornée à l’AOI de `_tot`), une fois par
  run ; FORDEAD conserve le masque `_tot` complet de sa lecture.
- Clés i18n : `sante_strate_sans_alerte_titre`,
  `sante_strate_rappel_tot`. Tests : `test-utils_sante_strate.R`.

### Détail du cycle dev 2026.10.18.9014 (2026-11-14) — publié dans 2026.11.1

### Correctifs : Plan de validation RECONFORT lu sur `_tot`, découpé à la strate (mission 021)

- Sur une strate (`_res`, `_feu`, `_mix`), le Plan de validation
  RECONFORT cherchait sa classification 1/2/3 et son `score` dans
  `zone_<id de la strate>`, alors que RECONFORT calcule et met en cache
  sur `_tot`. Ils sont maintenant lus sur `_tot`, comme la carte
  RECONFORT et comme FAST (mission 017) et FORDEAD (mission 019).
- La chaîne de la mission 019 est généralisée aux deux moteurs
  catégoriels (`.read_categorical_mask_chain`,
  `.read_categorical_mask_stratum`) : même repli double (pas de zone
  `_tot` en base, ou pas de masque `_tot` sur disque : relecture sur la
  strate). `.fordead_tot_zone_id` devient `.monitoring_tot_zone_id`.
  FORDEAD est inchangé.
- Génération : tirage borné par le polygone de la strate ;
  `source_run_id` et la pondération continue `score` suivent la zone
  réellement lue. Histogramme des classes, auto-relâchement des témoins
  et surcouche carte : masque `_tot` découpé à la strate. Strate =
  `_tot` : aucun changement.
- Test commun FAST / FORDEAD / RECONFORT : pour une strate différente de
  `_tot`, le lecteur de masque de chaque source est appelé sur `_tot` et
  le raster est découpé à la strate.
- Pondération continue FORDEAD (`anomaly_index`) alignée sur RECONFORT :
  lue sur la zone réellement lue par la chaîne (en repli sur la strate,
  poids et masque viennent de la même zone) ; la surcouche carte est
  couverte par le test commun.
- Constaté, non corrigé : la surcouche carte RECONFORT affiche la classe
  saine (1) en jaune pâle, comme une alerte faible (palette 0:4 de FAST
  / FORDEAD).
- Tests : `test-service_validation_sampling_reconfort_tot.R`.

### Détail du cycle dev 2026.10.18.9013 (2026-11-14) — publié dans 2026.11.1

### Nettoyage : retrait du code FAST sans lecteur des libellés de classes (mission 020)

- Aucun changement visible. Retirés : la branche FAST de
  `.fast_class_labels` (la fonction devient
  `.fordead_class_labels(i18n)`, mêmes libellés FORDEAD),
  `.classify_alert_count`, `.alert_count_palette` et les sept clés i18n
  `validation_class_fast_1..4` et
  `validation_class_unit_days|deficit|trend`, que l’application
  n’appelait plus depuis la mission 018.
- `.fast_raster_is_empty` est conservé (autres lecteurs dans l’onglet
  Alertes FAST).
- Tests : neuf tests du code retiré supprimés ; le test FORDEAD compare
  les quatre libellés en fr et en en aux clés i18n, plus un littéral.

### Détail du cycle dev 2026.10.18.9012 (2026-11-14) — publié dans 2026.11.1

### Correctifs : Plan de validation FORDEAD lu sur `_tot`, découpé à la strate (mission 019)

- Sur une strate (`_res`, `_feu`, `_mix`), le Plan de validation FORDEAD
  cherchait le masque de dépérissement dans `zone_<id de la strate>`,
  alors que FORDEAD le calcule et le met en cache sur `_tot` : le masque
  était introuvable (« pas de masque ») ou ancien. Il est maintenant lu
  sur `_tot`, comme la carte FORDEAD et la pondération continue.
- Génération : le tirage reste borné par le polygone de la strate (le
  cœur y restreint déjà le raster) ; `source_run_id` suit la zone
  réellement lue. Histogramme des classes, auto-relâchement des témoins
  et surcouche carte : masque `_tot` découpé à la strate
  (`.read_fordead_mask_stratum`).
- Repli double, jamais pire qu’avant : sans zone `_tot` en base, ou si
  `_tot` n’a pas de masque sur disque (ancien run fait sur la strate),
  relecture sur la strate sans découpe. Strate = `_tot` : aucun
  changement.
- Constaté, non corrigé (périmètre à décider) : le Plan de validation
  RECONFORT lit encore sa classification et son score sur la strate,
  alors que RECONFORT tourne sur `_tot`.
- Test : `test-service_validation_sampling_fordead_tot.R`.

### Détail du cycle dev 2026.10.18.9011 (2026-11-14) — publié dans 2026.11.1

### Nettoyage : retrait de l’aperçu FAST mort du Plan de validation (mission 018)

- Aucun changement visible. `preview_raster_r`
  (`R/mod_validation_sampling.R`) est supprimée : son seul lecteur,
  l’observateur des libellés de classes, sort avant de l’appeler pour
  FAST et RECONFORT, et pour FORDEAD elle valait toujours `NULL`.
  L’observateur passe maintenant `NULL` à `.fast_class_labels()`
  (libellés FORDEAD statiques, traduits dans la langue courante).
- Commentaires devenus faux corrigés (`mod_monitoring_fast_alerts.R`,
  `mod_monitoring.R`, `utils_i18n.R`), aucun code touché.
- Resté sans lecteur dans l’app, signalé et non retiré : branche FAST de
  `.fast_class_labels`, `.classify_alert_count`, `.alert_count_palette`,
  clés i18n `validation_class_fast_1..4` et
  `validation_class_unit_days|deficit|trend`.
- Test : `test-mod_validation_sampling.R` (libellés FORDEAD anglais,
  ordre 4, 3, 2, 1).

### Détail du cycle dev 2026.10.18.9010 (2026-11-13) — publié dans 2026.11.1

### FAST calculé sur `_tot`, découpé par strate à l’affichage (mission 017)

- **Changement de comportement : choisir une strate (`_res`, `_feu`,
  `_mix`) ne recalcule plus FAST ; les quartiles du masque 0-4 sont ceux
  de l’union des UGF (`_tot`), donc les cartes `_tot` et strate sont
  comparables.** La strate ne fait que découper l’affichage
  ([`terra::mask`](https://rspatial.github.io/terra/reference/mask.html)
  après calcul, comme FORDEAD et RECONFORT). Sans zone `_tot`, repli sur
  la zone du menu.
- Alertes FAST : le masque, son cache, la signature (pas de toast au
  changement de strate) et le préchauffage trend portent la zone `_tot`
  (`run_zone_id_r`). Bandeau, carte, sévérité au clic et export lisent
  le raster découpé.
- Ingestion FAST manuelle (bouton Lancer) : part sur `_tot`, comme le
  pipeline.
- Plan de validation FAST : chemin trend,
  `create_trend_sanitary_plan(zone_id = _tot, mask_polygon = strate)`
  (le tirage reste dans la strate, `plan$zone_id` reste la strate) ;
  chemin classes, masque lu/calculé sur `_tot` ; histogramme et
  surcouche du masque lus sur `_tot` puis découpés à la strate.
- Hors périmètre, constaté : le Plan de validation FORDEAD lit
  `read_fordead_dieback_mask()` sur la strate alors que son cache est
  sous `zone_<id_tot>` (voir la PR).
- Tests : `test-mod_monitoring_fast_alerts_strate.R`,
  `test-mod_monitoring_fast_ingest_tot.R`,
  `test-service_validation_sampling_tot.R` ;
  `test-mod_validation_sampling.R` : le mock de
  `generate_trend_sanitary_plan` accepte le nouvel argument
  `run_zone_id`.

### Détail du cycle dev 2026.10.18.9009 (2026-11-11) — publié dans 2026.11.1

### Changements cassants

- Serveur MCP : `generer_rapport` et le **2e appel** de `croiser_onf`
  (avec `jeton`) ne rendent plus leur résultat : ils lancent un job de
  fond et rendent `ok`, `projet`, `job_id`, `type` (`rapport` ou `onf`)
  aussitôt. Le résultat (`fichier` ; `n_ugf`, `n_tenements`,
  `n_parcelles`, `n_cad`, `ecartees`, `ecart_median_m`,
  `indicateurs_perimes`) se lit dans `etat_calcul` quand
  `statut = "termine"`. Le 1er appel de `croiser_onf` (aperçu) reste
  synchrone.
- `etat_calcul` : nouveau champ `type` (`calcul`, `rapport`, `onf`) ; un
  job en échec rend désormais `ok = false` et les champs d’erreur MCP
  (`classe`, `code`, `langue`, `erreur`, `action`) au premier niveau, à
  côté de `statut`, **sans marquage `isError`** (l’outil a réussi, c’est
  le job qui a échoué). `erreur` est le texte classé (avant : le message
  brut) ; `statut` vaut `en_cours` dès le lancement (avant :
  `lancement`).
- Un seul job à la fois par projet : un second lancement (calcul,
  rapport ou croisement ONF) est refusé en `calcul_en_cours`.
  `generer_rapport` suit le même critère que les écritures : refusé
  aussi pendant un calcul lancé depuis l’application (`calcul_en_cours`)
  ou un verrou d’édition (`projet_verrouille`).
- `annuler_calcul` pendant un rapport ou un croisement ONF répond
  `annule = false` (non annulable) au lieu de « annulation demandée »
  sans effet.
- `.mcp_jeton_consommer()` rejoue la garde **avant** de consommer le
  jeton : un refus `calcul_en_cours` ou `projet_verrouille` au 2e appel
  (`appliquer_ugf` comme `croiser_onf`) laisse le jeton valable. Un
  jeton inconnu ou déjà utilisé reste `jeton_invalide`, sans passer par
  la garde.

### Serveur MCP : les outils longs mesurés partent en tâche de fond (mission 012)

- Mesures de la mission 011 : `croiser_onf` 79-160 s, `generer_rapport`
  49 s (220 s sur un process neuf) ; ADR 0004, aucun appel ne doit
  dépasser 600 s.
- Modèle de `lancer_calcul` : `data/compute_job.json` (champs `type`,
  `args`), `Rscript` détaché (`setsid`), `.mcp_child_job()` aiguille par
  `type`. En développement (`load_all`), l’enfant charge les sources du
  dépôt, pas le paquet installé.
- L’aperçu de `croiser_onf` (1er appel) reste **synchrone** : durée
  mesurée 38 à 70 s sur Couchey et Marsannay (DGFiP en cache), jusqu’à
  ~160 s à froid (mission 011).
- L’enfant détaché reçoit le `job_id` et sort sans rien faire s’il ne
  correspond pas à celui de `compute_job.json` (course entre deux
  serveurs).
- Descriptions d’outils : `generer_rapport`, `croiser_onf` et
  `etat_calcul` renvoient les uns aux autres ; `inst/mcp/README.md` et
  `CONTRAT.md` § 6 bis à jour.

### Détail du cycle dev 2026.10.18.9008 (2026-11-11) — publié dans 2026.11.1

Changements cassants : `projet_lire()$synthese$families$score` passe de
1 à **2 décimales** (53,3 → 53,33), comme l’écran Synthèse et
`resume_projet` ; `families` gagne les colonnes `ndp` et `n_indicateurs`
(ajout).

### Une seule table des familles pour l’écran, l’API et le MCP (mission 015)

- Nouveau helper `project_family_table(project, family_sf, language)`
  (`R/service_synthesis.R`) : les 12 familles avec nom, score (2
  décimales), NDP et nombre d’indicateurs présents (à défaut prévus).
  Utilisé par le tableau de l’onglet Synthèse, par
  `project_synthesis_summary()` (donc `projet_lire()$synthese`) et par
  `mcp_resume_projet()` : plus de comptage en double ni de repli
  divergent quand `indicators_sf` n’est pas un sf (repli sur la config
  partout).
- Test corrigé : `test-service_synthesis.R` figeait l’arrondi à 1
  décimale ; il attend désormais 2 décimales.

### Détail du cycle dev 2026.10.18.9007 (2026-11-11) — publié dans 2026.11.1

Changements cassants : aucun (contrat client inchangé : forme de
`confirmation_requise`, usage unique, 10 minutes, empreinte).

### Serveur MCP : le jeton de confirmation survit au redémarrage du serveur (mission 016)

- Le registre des jetons de la mission 010 n’est plus en mémoire mais
  **sur disque**, un fichier `<jeton>.rds` par jeton dans
  `NEMETON_MCP_JETONS_DIR` (défaut
  `tools::R_user_dir("nemetonshiny", "data")/mcp/jetons`), hors du
  dossier projet. VICTOR lance un `claude -p` neuf par tâche, donc un
  serveur MCP neuf : l’aperçu (tâche 1) et le « oui » (tâche 2)
  passaient par deux processus et le second rendait `jeton_invalide`.
- Écriture atomique (fichier temporaire dans le même répertoire puis
  `file.rename`), répertoire `0700` et fichiers `0600` sous Unix.
  Consommation : la suppression du fichier fait foi, deux serveurs
  (VICTOR et AIGORA) ne consomment pas le même jeton.
- Jetons périmés, fichiers illisibles et temporaires abandonnés purgés à
  l’émission et à la consommation ; un fichier corrompu vaut un jeton
  inconnu (`jeton_invalide`). Registre impossible à créer ou à écrire :
  erreur classée (`erreur`), rien d’écrit.
- Jeton tiré de `/dev/urandom` (insensible à
  [`set.seed()`](https://rdrr.io/r/base/Random.html), ne touche pas
  `.Random.seed`) ; repli sans `/dev/urandom` (Windows) : md5 d’aléa
  interne de R, de l’heure et du PID, plus faible. Aucune dépendance
  ajoutée. Seul un jeton de la forme émise (24 caractères `[0-9a-z]`)
  désigne un fichier.
- Sur disque : jeton, outil, id du projet, empreinte (md5 des parcelles,
  chemin et md5 du fichier, réglages résolus), échéance. Ni géométrie ni
  aperçu.

### Détail du cycle dev 2026.10.18.9006 (2026-11-10) — publié dans 2026.11.1

Changements cassants : `updated_at` n’est pas un champ nouveau, seul son
**format** change (heure naïve → ISO 8601 avec fuseau Europe/Paris) ;
`score` des familles de `resume_projet` passe à 2 décimales, comme la
Synthèse. Autres champs : ajoutés.

### MCP : `resume_projet` rend tout l’écran Synthèse (mission 008)

- Nouveaux champs : `description`, `created_at`, `updated_at` et
  `calcule_le` (ISO 8601, fuseau Europe/Paris ; heures naïves lues dans
  le fuseau du process), `chm_suspect`, `chm_suspect_max`, et par
  famille `ndp` et `n_indicateurs` (présents, à défaut prévus).
- Le serveur MCP force `TZ = "Europe/Paris"` au lancement
  (`inst/mcp/server.R`), donc les heures naïves sont lues en heure de
  Paris quel que soit le fuseau du poste.
- `calcule_le` : `completed_at` \> `fin_a` (job `termine`) \> date de
  `indicators.parquet` \> `null`.

### Détail du cycle dev 2026.10.18.9005 (2026-11-10) — publié dans 2026.11.1

### Changements cassants

- Serveur MCP : `appliquer_ugf` et `croiser_onf` **n’écrivent plus au
  premier appel**. Sans `jeton`, ils font tous les contrôles, n’écrivent
  rien et rendent l’erreur `confirmation_requise` avec `apercu`, `jeton`
  et `expire_a` ; seul un second appel portant ce jeton écrit (ADR
  0002). Un client qui enchaînait un seul appel ne modifie plus le
  projet. `mcp_appliquer_ugf()` et `mcp_croiser_onf()` gagnent un
  argument `jeton` (en dernier). La release qui embarquera ce changement
  demandera la confirmation de Pascal.

### Serveur MCP : confirmation des écritures par jeton (mission 010)

- Jeton à usage unique, 24 caractères `[0-9a-z]`, valable 10 minutes
  (une seule constante, `.MCP_JETON_DUREE`, provisoire jusqu’à l’essai
  VICTOR), gardé en mémoire du serveur : rien n’est écrit dans le
  dossier du projet à l’aperçu.
- Lien du jeton : outil, projet, md5 des fichiers de parcelles du projet
  ; `appliquer_ugf` : fichier (chemin normalisé et md5) et `remplacer` ;
  `croiser_onf` : tous les réglages ONF résolus (`purger` compris). Tout
  jeton connu présenté est consommé, même refusé, **sauf** si le projet
  est introuvable ou ambigu, ou si les métadonnées ONF sont illisibles
  (erreurs levées avant la lecture du jeton : il reste valable).
  L’aperçu nomme le projet : le message cite le nom résolu et
  l’identifiant, le JSON porte `projet` et `projet_nom`.
- Ordre : gardes (calcul en cours, verrou, projet ancien) puis jeton,
  puis fichier ou croisement (recalculé à la confirmation), puis
  écriture. Au premier appel, erreurs métier et gardes passent avant
  l’aperçu, sans jeton.
- Aperçu : `appliquer_ugf` → `n_ugf_remplacees`, `n_ugf_nouvelles` ;
  `croiser_onf` → `ecartees` (IDU), `n_ecartees`, `n_retenues` (rien
  d’écarté si `purger` résolu vaut `FALSE`).
- Deux classes d’erreur : `confirmation_requise`, `jeton_invalide` (16
  messages `mcp_err_*`, 11 actions `mcp_act_*`).
- Contrat `nemetonmcp` (CONTRAT.md § 6 bis, 35 objets) :
  `.mcp_garde_ecriture()`, `.mcp_jeton_emettre()`,
  `.mcp_jeton_consommer()`, pour ses propres écritures (plan d’actions)
  ; pas encore appelés par `nemetonmcp` (brief de la mission 013).

### Détail du cycle dev 2026.10.18.9004 (2026-11-10) — publié dans 2026.11.1

Changements cassants : aucun.

### Noms de projet dictés : résolution tolérante (mission 007)

- `.mcp_resolve_project` rapproche un nom approximatif du mot-clé de la
  commune du projet (« Forêt communale de Couchey (ONF) » -\> « couchey
  »). Accents et casse ignorés (normalisation par points de code,
  indépendante de la locale, y compris `LC_ALL=C`). L’introduction «
  Forêt \[communale\] de/du/des/d’ » (apostrophe droite ou
  typographique) est retirée des deux côtés (« Forêt de Dabot » trouve «
  Forêt de Dabo »). Un projet correspond si le nom dicté égale le
  mot-clé, ou en est une suite de mots entiers en tête, ou en est à une
  distance d’édition \<= 2 (seuil provisoire) ; cette distance ne
  s’applique que si le nom dicté ET le mot-clé ont au moins 4 lettres («
  de », « du » ne rapprochent jamais « Forêt de Bé » ; « la » ne
  rapproche pas « Laix »). Une égalité exacte avec un mot-clé l’emporte
  sur les rapprochements approchés, sauf si un autre projet est à
  distance \<= 1 du nom dicté (alors `projet_ambigu` avec les candidats
  : « Écouché » face à Couchey trouve Écouché ; « Couchey » face à
  Couchay rend les deux). Ligatures œ/æ lues oe/ae. Le serveur MCP est
  forcé en locale UTF-8 au lancement.
- Un seul projet : il est retenu ; plusieurs : `projet_ambigu` avec les
  candidats (« nom (id) ») ; aucun : `projet_introuvable`. Plus de
  simple sous-chaîne (« de », « onf » ne rapprochent rien).

### Détail du cycle dev 2026.10.18.9003 (2026-11-10) — publié dans 2026.11.1

Changements cassants : aucun.

### MCP : annotations des dix outils

- Chaque outil de `mcp_tools()` porte `read_only_hint`,
  `destructive_hint` et `idempotent_hint` : lecture seule pour
  `lister_projets`, `resume_projet`, `etat_calcul`, `url_app` ;
  destructifs `appliquer_ugf` et `croiser_onf` ; non idempotent
  `lancer_calcul` seul.

### Détail du cycle dev 2026.10.18.9002 (2026-11-10) — publié dans 2026.11.1

Changements cassants : aucun pour les fonctions `mcp_*` (elles rendent
toujours une chaîne JSON) ; côté client MCP, une erreur d’outil est
désormais marquée `isError`.

### Serveur MCP : erreurs marquées, classées, bilingues (mission 003)

- Une erreur d’outil MCP n’est plus lue comme un succès : `mcp_tools()`
  la rend en
  [`ellmer::ContentToolResult`](https://ellmer.tidyverse.org/reference/Content.html)
  en erreur (`isError: true` côté mcptools).
- Forme JSON : `{ok, classe, code, langue, erreur, action, candidats}` ;
  `classe` = nom R complet (`nemetonshiny_projet_introuvable`), `code` =
  nom court.
- Message et action suivante en FR (défaut) ou EN : 14 messages
  `mcp_err_*` et 9 actions `mcp_act_*` dans `TRANSLATIONS`. `langue`
  n’est lue que par `resume_projet` et `generer_rapport` (aucune
  signature d’outil changée).
- `confirmation_requise` et `jeton_invalide` restent à la mission 010.
- Dette connue : le détail technique (cause brute) reste en français
  dans une erreur rendue en anglais.
- Hygiène : retrait de `tests/testthat/_problems/` du suivi git (ignoré
  par `.gitignore` et `.Rbuildignore`).

### Détail du cycle dev 2026.10.18.9001 (2026-11-10) — publié dans 2026.11.1

Changements cassants : aucun.

### Alignement sur nemeton 2026.11.14 (CI rouge)

- Le cœur 2026.11.14 ajoute N5 et B5 (43 indicateurs) et complète la
  description de la famille Biodiversité (« stratification verticale »).
- `famille_biodiversite_desc` (repli statique FR/EN) suit la description
  du cœur.
- Les tests de comptage (`get_all_indicator_codes`,
  `get_column_family_map`) dérivent désormais le nombre attendu de
  [`nemeton::indicator_labels()`](https://pobsteta.github.io/nemeton/reference/indicator_labels.html)
  au lieu d’un chiffre figé.
- Hors périmètre : N5/B5 ne sont pas encore intégrés à l’interface.

## nemetonshiny 2026.10.18 (2026-10-19)

Changements cassants : aucun.

### Santé : zone de suivi invalide réparée à la lecture

- `get_monitoring_zone_aoi()` répare désormais une géométrie de zone
  invalide dès sa lecture, comme `.get_zone_aoi()` dans le cœur depuis
  nemeton 2026.10.18 : les coordonnées sont arrondies à 1 cm en
  Lambert-93, puis passées à `st_make_valid()`. Sur la forêt communale
  de Couchey (zone 63, sommet dupliqué), la validation FORDEAD et les
  cartes RECONFORT et FORDEAD affichaient l’avertissement «
  check_fordead_validity failed: TopologyException: side location
  conflict ».

## nemetonshiny 2026.10.17 (2026-10-18)

Changements cassants : aucun.

### « Tout calculer » : contexte climatique

- Nouvelle étape `regen_climat` après le moteur reGénération : les
  cartes E-OBS, CHELSA et SAFRAN sont calculées l’une après l’autre,
  avec le rayon et la période affichés dans l’onglet. Une carte déjà en
  cache n’est pas relancée. Une source hors couverture ou en échec
  n’arrête pas les suivantes. Le rapport donne le bilan par source, par
  exemple « E-OBS : déjà en cache · CHELSA : calculée · SAFRAN : hors
  couverture ». L’étape échoue seulement si aucune des trois cartes n’a
  pu être produite. La première carte E-OBS d’un poste télécharge
  environ 8 Go. Les nuages annuels restent hors de la chaîne.
- Nouvelles clés i18n `pipeline_step_regen_climat`,
  `regen_climat_bilan_ok`, `regen_climat_bilan_cache`,
  `regen_climat_bilan_hors` et `regen_climat_bilan_echec`.

## nemetonshiny 2026.10.16 (2026-10-18)

Changements cassants : aucun.

### reGénération : période du contexte climatique

- L’option « 2006-2020 (L’IF n° 49) » disparaît. La période se règle au
  curseur « Choix des années », sélectionné par défaut sur
  **2006-2020**, ou sur « Complète ». Les cartes 2006-2020 utilisent
  donc les bornes France, comme toute période choisie, et non plus les
  bornes fixes de la figure.
- Retrait des clés i18n `regen_climat_periode_if49` et
  `regen_climat_bornes_if49`.
- **Nuages annuels** : le graphe animé (bouton Play, curseur d’année)
  occupe toute la hauteur utile de l’écran ; la grille de toutes les
  années, dessous, est retirée (clé `regen_climat_nuages_grille`
  retirée).
- Les dernières mentions d’`eobs_downscale*()` sont retirées (un
  commentaire de section i18n, un commentaire de test) : brief `nemeton`
  du 2026-10-18 sur la dépréciation de ces fonctions, que l’app
  n’appelle plus depuis 2026.10.14.

## nemetonshiny 2026.10.15 (2026-10-18)

Changements cassants : aucun.

### Plans d’échantillonnage : le projet QGIS livré s’ouvre avec ses couches

Brief `nemeton` du 2026-10-17 (`plan-echantillonnage-dossier-projet`).
Depuis le cœur 2026.10.14, `create_qgis_project()` écrit à côté du
`.qgz` un dossier ouvrable `<nom>/` (`<nom>.qgs` et `<nom>.gpkg`). Le
`.qgz` téléchargé seul s’ouvrait sans aucune couche : QGIS cherche
`./<nom>.gpkg` dans le dossier du projet, pas dans l’archive.

- **Plan d’échantillonnage** (« Télécharger le projet QGIS ») et **Plan
  de validation** (« Exporter pour QGIS ») livrent désormais un `.zip`
  contenant ce dossier à la racine, comme l’inventaire vidéo depuis
  2026.10.12.
- Sans dossier (cœur plus ancien), le `.qgz` part seul dans le zip.
- Helper commun `qgis_zip_livraison()`, que `video_zip_livraison()`
  réutilise.

## nemetonshiny 2026.10.14 (2026-10-18)

Changements cassants : aucun (format de projet inchangé ; les anciens
caches `cache/regeneration/eobs/context_*.tif` sont simplement ignorés).

### reGénération : contexte climatique estival sur un cercle (spec 063)

Brief `nemeton` du 2026-10-18 (`contexte-climatique-cercle-cablage`), en
réponse au brief de l’app du même jour. La carte « Contexte régional
(E-OBS) » était fausse : tendance sur 12 étés seulement (2013-2024),
recalculée sur le relief par krigeage (précipitations comprises), en
pente par décennie, sur juin-août et en palette 5 × 5. Elle est
remplacée par la méthode des scripts de référence (L’IF n° 49).

- **Onglet « Contexte climatique »** (même place, même icône) à quatre
  sous-onglets : *Tendances E-OBS (0,1°)*, *Tendances CHELSA (1 km)*,
  *Tendances SAFRAN (8 km)* et *Nuages annuels*.
- **Cercle de 10 à 100 km** autour du centroïde du projet (défaut 25
  km), tracé sur la carte. Les données sont affichées **à leur
  résolution native**, maille par maille (plus proche voisin, jamais
  d’interpolation), mailles du bord entières.
- **Période** : complète, 2006-2020 (L’IF n° 49) ou libre. Saison mai à
  septembre. La carte croise les **variations totales** sur la période
  (pente × durée) de la T°max et des précipitations, en palette 10 × 10
  relevée sur la Figure 1 de L’IF n° 49. Bornes France métropolitaine
  (couleurs comparables d’un projet à l’autre), bornes de la figure pour
  2006-2020 ; repli signalé sur des bornes relatives au cercle tant
  qu’E-OBS n’est pas préparé.
- **Calcul au clic seulement** (« Calculer », toast avec l’étape du cœur
  et bouton désactivé). Sans clic, l’onglet ne fait que relire le cache
  du projet. Le premier usage d’E-OBS télécharge 8 Go dans un cache
  partagé par le poste (avertissement affiché) ; les projets suivants
  prennent quelques secondes. « Recalculer cette carte » ne purge que la
  carte courante.
- **Nuages annuels** : un point par maille, écart à 1981-2010 ou
  tendance cumulée, curseur d’année animé (plotly) et grille de toutes
  les années.
- Le **clic sur une maille** (4 graphes, spec 036) lit désormais les
  séries estivales du sous-onglet. Le diagramme ombrothermique garde ses
  deux boutons de téléchargement, visibles sur le sous-onglet E-OBS.
- **Légende bivariée** : les cellules débordaient de leur cadre (bordure
  en plus de leur taille, 160 px pour 140 en 10 × 10) et recouvraient
  l’axe des précipitations, dont les bornes n’étaient plus lisibles.
  Défaut déjà présent en 5 × 5, moins visible. Les bornes de l’axe sont
  maintenant sur leur propre ligne, le libellé dessous.
- Le rayon du risque de gel tardif (R7) suit le rayon de l’onglet.
- Retirés : la chaîne `run_regeneration_context_raster()` / downscaling,
  le sélecteur de vue tx / rr / bivariée et 25 clés i18n devenues
  inutiles.
- Plancher `nemeton (>= 2026.10.15)` (`climat_ete_series()`,
  `climat_tendance_bivariee()`, `climat_nuages_annuels()`).

## nemetonshiny 2026.10.13 (2026-10-17)

Changements cassants : aucun.

### Plan d’action : programme et réalisé de la tournée de travaux (Surculus)

Brief `surculus` du 2026-10-15. Surculus, l’application Android de la
tournée de travaux, propose sur le terrain les actions prévues au plan.
Les saisies vont à sommieR. nemetonshiny fournit le prévu et reçoit le
réalisé, jamais les saisies elles-mêmes. C’est le pendant de l’export
Marculus, qui exclut la plantation.

- **Programme de travaux (sommieR)** : le GeoPackage de
  `export_action_plan_gpkg()` (couches `actions` et `ugf`), restreint
  aux actions *validées* ou *planifiées* hors coupes rases, éclaircies
  et observations. Fichier `<projet>-programme-travaux.gpkg`. Aucun
  nouveau format : sommieR lit ce fichier tel quel (brief `travaux-3`).
- **Relire le réalisé (sommieR)** : importe le CSV écrit par
  `sommier_actions_realisees()`
  (`action_id, travaux_id, code_travaux, date_reception, quantite, unite`).
  Une action citée par plusieurs travaux est proposée une seule fois,
  avec la somme de ses quantités (sauf si les unités diffèrent). Chaque
  passage en *réalisée* est proposé dans une fenêtre à cases à cocher,
  puis confirmé.
- Le passage respecte le Kanban (`is_valid_status_transition()`) et
  écrit l’audit (`op = update`, utilisateur, date). Une action *validée*
  passe par *planifiée*, chaque pas étant autorisé et audité. Une action
  *proposée* ou *abandonnée* est refusée, une action inconnue est
  ignorée, une action déjà *réalisée* reste intacte. Chacun de ces cas
  est signalé.
- Les saisies du téléphone ne font jamais passer une action en
  *réalisée* : seul le fichier de sommieR fait foi.
- Côté sommieR, l’écriture du CSV (`sommier_actions_realisees()`, brief
  `travaux-3`) n’est pas encore livrée. En attendant, la relecture est
  testée sur le contrat du brief.
- Nouveau service `R/service_tournee_travaux.R`, 17 clés i18n FR/EN.

## nemetonshiny 2026.10.12 (2026-10-17)

Changements cassants : aucun.

### Inventaire vidéo : le zip livré contient le dossier ouvrable du projet

Brief `nemeton` du 2026-10-17. QGIS résout `./inventaire_video.gpkg`
depuis le dossier du fichier projet, pas dans l’archive `.qgz` : le zip
de « Télécharger » (`.qgz` + `.qml`), une fois décompressé dans QField
ou QGIS, ouvrait un projet dont toutes les couches étaient introuvables.

- Depuis `nemeton` 2026.10.12, le cœur écrit à côté du `.qgz` un dossier
  `<nom>/` (`<nom>.qgs`, `inventaire_video.gpkg`, `rasters/`,
  `<nom>.qml`). Quand il existe, `video_zip_livraison()` zippe ce
  dossier, à la racine de l’archive, à la place du `.qgz`. Vaut pour le
  projet initial et pour le projet de retour.
- Avec un cœur plus ancien (pas de dossier), rien ne change : le `.qgz`
  et son `.qml` partent à plat. Le plancher `nemeton (>= 2026.10.11)`
  n’est donc pas relevé.
- « Envoyer au téléphone » ne change pas : le serveur Groma lit le
  `.qgz`.

## nemetonshiny 2026.10.11 (2026-10-17)

Changements cassants : aucun.

### Inventaire vidéo : « Envoyer au téléphone » via le serveur Groma

Brief `groma_nemeton` du 2026-10-17. Après « Générer le projet QField »,
un bouton **Envoyer au téléphone** apparaît à côté de « Télécharger ».
Il publie le projet (le `.qgz` et le plugin `.qml`) sur le serveur
Groma. Sur le téléphone, Groma → ⋮ → « Projets du serveur… » le
télécharge et l’ouvre dans QField : plus de copie par câble.

- L’envoi passe par
  [`nemeton::groma_envoyer_projet()`](https://pobsteta.github.io/nemeton/reference/groma_envoyer_projet.html)
  et tourne en tâche de fond (`ExtendedTask`), avec le toast « Envoi en
  cours… » et le bouton désactivé pendant l’opération. Après un succès,
  un message donne la version publiée. Après un échec, il donne la
  raison renvoyée par le cœur (jeton refusé, projet trop gros, serveur
  injoignable).
- Le serveur est le même que pour « Actualiser » et « Récupérer les
  résultats » (`groma_url` du projet ou `GROMA_URL`, jeton
  `GROMA_JETON`). Sans serveur configuré, le bouton est désactivé, avec
  une info-bulle.
- **Requiert `nemeton (>= 2026.10.11)`** : c’est la première release du
  cœur qui exporte `groma_envoyer_projet()` avec des empreintes SHA-256
  sérialisables (brief `2026-10-17-groma-sha256-json.md`). Avec un cœur
  plus ancien déjà installé, le bouton reste désactivé et dit pourquoi.
  Côté Groma, les routes `/projets/…/qfield` du serveur sont en cours.
- Un changement de projet efface l’état de l’envoi.
- Les erreurs connues du cœur, en anglais par convention, sont traduites
  d’après leur texte stable (réponse du cœur du 2026-10-17) : jeton
  refusé (401/403, avec un renvoi à `GROMA_JETON`), projet trop
  volumineux (413), fichier altéré pendant l’envoi (422) et serveur
  injoignable (avec l’adresse). Une erreur inconnue s’affiche telle
  quelle.
- Une erreur s’affiche réduite à sa première ligne, la raison donnée par
  le cœur, sans la chaîne « Caused by » de curl et httr2. Une version
  absente s’affiche « ? ».
- Essai de bout en bout contre un faux serveur Groma, avec le cœur
  publié 2026.10.11 installé (aucune surcharge). L’envoi du `.qgz`, puis
  du `.qml`, puis la publication passent, avec un JSON aux empreintes en
  chaînes, et la version arrive dans le message. Un 401 arrête l’envoi
  dès le premier fichier, et un port fermé s’affiche « serveur
  injoignable ».

## nemetonshiny 2026.10.10 (2026-10-16)

Changements cassants : aucun.

### Marculus : numéros de tarif Schaeffer proposés dans les lots (spec 062)

Brief `nemetonshiny` de la spec 062 du cœur (2026-10-16). Le marteleur
retrouve sur le téléphone, hors ligne, un numéro de tarif Schaeffer par
essence et par type (rapide, intermédiaire, lent, très lent).

- Calcul **une fois par projet**, sur toutes les parcelles, par
  [`nemeton::tarif_schaeffer_local()`](https://pobsteta.github.io/nemeton/reference/tarif_schaeffer_local.html)
  : placettes IFN de la forêt élargie (~2 000 ha), repli sur la SER
  majoritaire (`localiser_ser()`), la GRECO ou la France. Il tourne dans
  le worker « Préparer pour Marculus » qui construit déjà les fonds
  ortho, et il est mis en cache dans `cache/marculus_tarifs.json`.
  L’export, qui est un téléchargement bloquant, ne fait que lire ce
  cache. Un changement d’essences ou de périmètre invalide le cache, et
  un échec (réseau IFN, couche SER) est retenté au clic suivant.
- Les noms d’essence sont convertis en codes IFN par
  [`nemeton::resoudre_espar()`](https://pobsteta.github.io/nemeton/reference/resoudre_espar.html),
  qui lit les libellés français depuis le cœur 2026.10.7. Un nom de
  genre (« Frêne », « Peuplier »…) recouvre plusieurs espèces : il reste
  sans proposition.
- Chaque contexte du `.marsync` reçoit trois clés nouvelles, `ser`,
  `millesimeTarifs` et `tarifsProposes` (filtrées sur ses essences, `cv`
  en fraction, niveaux `foret` / `ser` / `greco` / `national`). Les
  versions de Marculus d’avant la spec 062 les ignorent. `tarif`,
  `tarifNumero` et `tarifNumeroParEssence` ne sont jamais émis : ce sont
  des réglages du terrain.
- Message de fin d’export : « numéros de tarif proposés pour X essences
  sur Y (niveau forêt : a, SER : b, repli : c) ». Sans cache, l’export
  réussit sans les trois clés et le dit.

### Inventaire vidéo : plugin QField et déclinaison facultative (cœur 2026.10.7)

- Le projet QField se télécharge en `.zip` contenant le `.qgz` et le
  plugin Groma `<nom>.qml` côte à côte, à la création comme au renvoi.
  Sans ce plugin, le bouton Groma n’existe pas dans QField. Avec un cœur
  plus ancien, qui n’écrit pas de `.qml`, le `.qgz` part seul.
- La déclinaison magnétique devient facultative : un champ vide est
  transmis à `NULL` (le cœur écrit `NA`, jamais 0) et Groma la calcule à
  la placette avec le modèle WMM2025. Une valeur saisie reste
  prioritaire. La clé `video_declinaison_requise` est retirée, le lien
  NOAA aussi.
- Validation : plusieurs centres mesurés pour une même placette sont
  signalés `severity = "info"`. Ce signalement s’affiche dans un bloc «
  Informations » et ne compte plus comme un avertissement.

Plancher `Imports: nemeton (>= 2026.10.8)`.

## nemetonshiny 2026.10.9 (2026-10-16)

Changements cassants : aucun.

### Marculus : CSV `FormatCsv;5`, houppier et volume des lots d’affouage

Brief `marculus` du 2026-10-15 (Marculus v0.59.0). En Schaeffer, une
part de houppier par essence ajoute le houppier au bois fort tige ; en
affouage, une tige n’apporte au lot que son houppier quand elle en a un
(la tige est vendue à part), l’arbre entier sinon.

- Lecture du format 5 : `VolumeHouppierTotalM3`, `PartHouppier` et
  `AffouageLotTotalM3` dans l’en-tête, colonne `AffouageLotM3` dans le
  journal ; mêmes clés dans le `.marsync` (`partHouppier`,
  `volumeHouppierTotalM3`, `affouageLotTotalM3`, `affouageLotM3`). Un
  fichier au format 4 ou plus ancien se lit comme avant.
- Bilan par lot : le volume d’un lot est la somme des volumes comptés au
  lot (`AffouageLotM3 × Quantite`, nets des annulations), lu et jamais
  recalculé ; repli sur le volume tige pour un fichier au format 4. Dès
  qu’un houppier existe, le tableau ajoute les colonnes « Tige » et «
  Houppier », comme l’onglet « Par lot » de Marculus.
- `partHouppier` rejoint les réglages du terrain de l’action (affiché
  sous le titre des lots) ; il n’est jamais réémis vers le téléphone.
- L’action reçoit aussi `volume_houppier_m3` et
  `volume_lots_affouage_m3` quand le fichier les porte.
- Le rapport « bilan par lot » est reconnu sous son nouvel en-tête
  (`Lot;Tiges;VolumeTige_m3;VolumeHouppier_m3;VolumeLot_m3;Etat`) comme
  sous l’ancien, et toujours refusé à l’import.
- Aide de l’import : « format 2 ou supérieur (FormatCsv;2 à 5) ».

## nemetonshiny 2026.10.8 (2026-10-15)

Changements cassants : aucun.

### reGénération : cache ERA5 partagé entre projets (cœur 2026.10.6)

Réponse du cœur au brief du 2026-10-14 : sur Couchey, 7 h 40 des 9 h 04
de l’étape étaient de l’attente dans la file Copernicus.

- `regen_sensibilite()` et `load_biljou_forcing()` reçoivent
  `era5_cache_dir = <R_user_dir("nemeton", "cache")>/era5`. Les fichiers
  ERA5 sont nommés par position et par année : un second projet de la
  même zone ne repaie plus l’attente. Les caches microclimat `.tif`
  restent dans le projet.
- Le cœur envoie désormais les requêtes mensuelles en lot. La
  notification affiche une phase « Téléchargement ERA5 (Copernicus) —
  mois i/n », avec `n` la taille du lot (12 × années manquantes).
  L’année n’y figure plus, car les années se mélangent dans le lot. Côté
  BILJOU, `biljou:era5_download` sans `id` alimente la même phase.
- Plancher `Imports: nemeton (>= 2026.10.6)`.

## nemetonshiny 2026.10.7 (2026-10-13)

Changements cassants : aucun.

### Nouveau sous-onglet Terrain \> Inventaire vidéo (Groma)

Brief `groma` du 2026-10-12. L’app n’en fait que l’interface : tout le
métier (projet QField, rapprochement provisoire → définitif, validation,
agrégats, fusion par `plot_id`) vient du cœur.

- **Préparer** : placettes du plan d’échantillonnage (toutes cochées),
  rayon, seuil de diamètre, unité d’azimut, déclinaison magnétique
  obligatoire (lien vers le calculateur NOAA), MNT/MNH/houppiers (case
  grisée sans MNH). `creer_projet_inventaire_video()` tourne dans un
  `ExtendedTask`, puis le `.qgz` est proposé au téléchargement.
- **Suivre** : état des placettes sur le serveur Groma
  (`groma_etat_placettes()`), croisé avec `etat_traitement` du dernier
  GeoPackage intégré ; clic sur une placette → rapport HTML dans une
  modale, alertes en tête. Bouton « Actualiser », pas de scrutation. URL
  du serveur dans les métadonnées du projet (`groma_url`) ou `GROMA_URL`
  ; le jeton uniquement dans `GROMA_JETON` (`.Renviron`), jamais
  affiché.
- **Intégrer** : GeoPackage revenu du terrain + résultats définitifs
  (téléchargés du serveur ou déposés), `importer_inventaire_video()` sur
  `data/field_data.gpkg` ; bilan de validation, arbres à compléter / à
  vérifier, numéros modifiés (`ancien → nouveau`), nouveau NDP persisté.

### Inventaire vidéo branché sur le cœur 2026.10.5

Réponse `nemeton` du 2026-10-12 aux formes de retour. Plancher
`Imports: nemeton (>= 2026.10.5)`.

- Le test d’intégration réelle tourne désormais contre le vrai cœur
  (P002 classique conservé, P001 vidéo ajouté, NDP 3).
- `creer_projet_inventaire_video()` reçoit `project_path` : le cœur
  résout lui-même le MNT manquant ; l’app ne lui passe plus que le MNH.
- Numéros modifiés affichés par placette (`P001 : 5 → 4`), le cœur
  rendant désormais `plot_id` en tête.
- **Renvoyer sur le terrain** : après une intégration valide qui laisse
  des arbres à compléter ou à vérifier, un bouton construit un nouveau
  projet QField (`renvoyer_inventaire_video()`) avec ces seules
  placettes, rasters repris du premier `.qgz`, puis le propose au
  téléchargement.

### T2 sans proxy N2 / T1

Brief `nemeton` du 2026-10-13 (spec 060 § 9) : le cœur ne recopie plus
N2 ni l’âge T1 dans T2. Sans série FORMS-T, T2 est vide et la famille T
est la moyenne de T1 et T3.

- L’app ne passe plus les colonnes `N2` / `T1` à T2 et ne force plus N2
  avant T2 (`.order_indicators_for_dependencies()` retirée).
- Clé `t2_proxy` retirée (plus aucun cas ne la déclenche) ;
  `t2_no_source` dit seulement que la série FORMS-T manque.

## nemetonshiny 2026.10.6 (2026-10-12)

Changements cassants : aucun.

### Synthèse IA : la progression (i/13) revient

Régression du lot 5 de l’audit 1.0 (`3179dbc9`). Pour ne plus geler les
autres sessions, les 13 appels IA de la synthèse sont partis dans un
worker `future`. La boucle qui annonçait « Biodiversité (2/13)… » a
disparu avec eux : la notification ne disait plus que « Analyse en cours
(13) ».

- Le worker écrit, avant chaque appel, sa position dans un petit fichier
  temporaire (`.llm_batch_run(progress_file =)`).
- L’onglet Synthèse relit ce fichier chaque seconde, seulement pendant
  la génération, et met à jour la notification en place : « Analyse en
  cours : Biodiversité (2/13)… ». Le fichier est supprimé à la fin.
- Vérifié avec un vrai worker `multisession` ; un test du module échoue
  si la relecture est retirée.

## nemetonshiny 2026.10.5 (2026-10-12)

Changements cassants : aucun. Plancher
`Imports: nemeton (>= 2026.10.3)`.

### Les notes 0-100 des indicateurs sont enfin enregistrées

Brief `nemetonclaude` du 2026-10-12. `.add_normalized_indicators()`
n’était appelée nulle part depuis son ajout (`a43833ff`, 25/08) :
`indicators.parquet` n’avait aucune colonne `_norm`, et
[`projet_lire()`](https://pobsteta.github.io/nemetonshiny/reference/projet_lire.md),
l’Atlas, la base et les exports voyaient les notes manquantes (C1 «
manquant » à Couchey alors que Carbone & Vitalité valait environ 23).

- Chaque écriture du parquet (enregistrement final et incrémental, donc
  app, calcul enfant / MCP et recalcul partiel) ajoute le jumeau `_norm`
  de chaque indicateur, normalisé par
  [`nemeton::normalize_indicator()`](https://pobsteta.github.io/nemeton/reference/normalize_indicator.html)
  avec son statut.
- À la lecture, un projet enregistré sans `_norm` les reçoit ; ceux déjà
  enregistrés sont gardés.
- R5, R6 et R7, injectés à l’affichage, reçoivent aussi leur `_norm`,
  dans la vue Famille comme dans `projet_lire()$familles`.
- **Effet visible** : la vue Famille, écrite pour préférer les `_norm`,
  affiche désormais les notes 0-100 (cartes, tableau, statistiques
  envoyées à l’IA) au lieu des valeurs brutes. Les scores de famille et
  le radar ne bougent pas : le cœur part toujours de la valeur brute.
- Vérifié sur Couchey : 35 notes `_norm` rendues par
  [`projet_lire()`](https://pobsteta.github.io/nemetonshiny/reference/projet_lire.md),
  sans écriture du parquet.

### T2 mesuré sur FORMS-T (spec 060 du cœur)

Brief `nemeton` du 2026-10-11. T2 recopiait N2 ou T1 : la famille T
comptait deux fois la même information. Avec `nemeton >= 2026.10.3`, T2
mesure la stabilité du couvert sur la série annuelle des hauteurs
FORMS-T.

- La série est chargée une fois par calcul, quand T2 est demandé, par
  [`nemeton::charger_forms_t_hauteurs()`](https://pobsteta.github.io/nemeton/reference/charger_forms_t_hauteurs.html)
  : copie locale si `NEMETON_FORMS_T_DIR` est posée, sinon Theia. Elle
  est mise en cache dans `cache/layers/forms_t/forms_t_2019-2024.tif`,
  avec une clé d’emprise, puis posée dans `layers$rasters$forms_t` et
  passée à T2 par `forms_t =`.
- Sans série (ni Theia ni copie locale, moins de trois années, erreur),
  T2 garde son repli N2 / T1, comme avant.
- Les diagnostics `t2_perte_pct`, `t2_croissance_m_an` et `t2_annees`
  suivent T2 en colonnes annexes `.t2_*`. Sous la carte T2, la vue
  famille dit la fenêtre lue, la part du couvert perdu selon les unités
  et la croissance médiane : un T2 de 92 se lit « 8 % du couvert perdu
  ».
- Les statuts `proxy` et `no_source` ont leur libellé ; la mesure
  nominale `forms_t` n’affiche pas de réserve. Nouvelle étape de
  progression « chargement de la série FORMS-T ».
- Vérifié contre le cœur 2026.10.3 : Dabo, T2 de 95,5 à 99,95 ; Fordead,
  de 67 à 100 % du couvert perdu selon les parcelles. Deuxième passage
  lu depuis le cache.

## nemetonshiny 2026.10.4 (2026-10-11)

Changements cassants : aucun.

### MCP : plus de refus juste après un calcul

Brief `nemetonclaude` du 2026-10-11. Pendant 60 s après la fin d’un
calcul, `lancer_calcul` et tous les outils d’écriture MCP répondaient «
L’application calcule ce projet en ce moment ». La cause : le calcul qui
se termine écrit une dernière fois `progress_state.json`, et seul l’âge
du fichier comptait.

- Un fichier récent ne fait plus refuser s’il décrit un calcul fini :
  statut `completed`, `error`, `cancelled` ou `failed`, ou phase
  `complete`. Le statut est lu par `read_progress_state()`, comme dans
  l’app. Les statuts terminaux viennent de `COMPUTE_STATUS`.
- Un fichier illisible ou un statut inconnu fait toujours refuser, par
  prudence. Les refus pour un job MCP vivant ou pour le verrou d’édition
  ne changent pas.
- La reprise d’un calcul interrompu dans l’accueil n’est pas touchée :
  elle ne reprend déjà que `downloading` et `computing`.

## nemetonshiny 2026.10.3 (2026-10-11)

Changements cassants : aucun.

### Dalles LiDAR HD vides

Brief `nemetonclaude` du 2026-10-11. Une dalle MNH, MNT ou MNS que l’IGN
sert vide (100 % NoData, produit pas encore publié) n’est plus
retéléchargée à chaque calcul.

- **Mémo** `cache/layers/lidar_<produit>/vides.json`. Chaque entrée
  porte le nom de la dalle, le produit, la date du dernier constat, la
  `date_edition` du nuage et l’URL du produit, toutes deux lues dans la
  couche de métadonnées. Aucun raster n’y est stocké. Un mémo illisible
  ou d’un autre format est ignoré, puis réécrit.
- **Nouvel essai**, dans trois cas :
  - à l’échéance, 7 jours par défaut. Le délai se règle par
    `options(nemetonshiny.lidar_vide_ttl_jours =)` ou par la variable
    `NEMETON_LIDAR_VIDE_TTL_JOURS`, que le connecteur MCP peut poser ;
  - dès que la `date_edition` ou l’URL de la dalle change chez l’IGN ;
  - en forçant avec `NEMETON_LIDAR_VIDE_TTL_JOURS=0`, ou en supprimant
    le cache. L’app n’a pas de bouton de purge des sources.
- **Sonde.** À l’échéance, seule la dalle la plus centrale est
  redemandée. Si elle est encore vide, l’échéance des autres est
  repoussée sans les télécharger. Si elle est pleine, tout le lot est
  redemandé, et les dalles pleines quittent le mémo.
- **Journal** : « Tile i/n: vide (mémo du AAAA-MM-JJ, nouvel essai après
  le AAAA-MM-JJ) ».

## nemetonshiny 2026.10.2 (2026-10-10)

Changements cassants : aucun. Testée contre nemeton 2026.10.2, qui
retire `create_qfield_project()` et `theia_configure_s3()` : l’app ne
les appelle plus depuis la 2.0.1.

### lasR et la mémoire

- **Repli lasR sous le plafond mémoire du calcul** (brief du 2026-10-09,
  Couchey : 28 dalles COPC, tué deux fois par l’OOM à 12 Go après 16
  min).
  - Le nombre de workers se calcule sur le budget du calcul : le plus
    petit de `MemAvailable`, de la marge du cgroup où tourne le calcul
    (`memory.max - memory.current`) et du plafond du cœur
    (`NEMETON_MEMORY_MAX`, `options(nemeton.memory_max=)`). Ce n’est
    plus la moitié de la RAM libre.
  - Un worker est compté à 22 fois la taille de sa dalle COPC (3 Go au
    moins). Mesure sur Couchey : 7,3 Go pour une dalle de 342 Mo, 15,1
    Go à deux workers. Les 3 Go supposés jusqu’ici faisaient lancer deux
    workers sous 12 Go. À Couchey, le calcul prend maintenant 1 worker
    de lui-même.
  - lasR tourne dans son propre scope plafonné (`run_memory_capped()`) :
    un dépassement ne tue plus tout le calcul. Tué faute de mémoire, il
    est relancé une fois à 1 worker ; sinon la chaîne passe à Theia puis
    Open-Canopy. Le journal de l’enfant est dans `data/lasr_child.log`.
  - Le traitement du nuage de points drone suit la même règle.

### Indicateurs

- **E2, N3 et R4 ne sont plus vides** (brief du 2026-10-09, Couchey).
  - E2 et N3 étaient NA dans **tous** les projets. Le cœur lit `E1`
    (E2), et `N1`, `N2`, `L1`, `B3` (N3) dans les unités, et l’app ne
    les lui passait pas. Elle les transmet maintenant depuis les
    indicateurs calculés avant, comme elle le faisait déjà pour T2.
  - R4 ne lisait que le MNH LiDAR HD publié (`lidar_mnh`). Il reçoit
    maintenant le CHM retenu, quelle qu’en soit la source : lasR, Theia
    ou Open-Canopy. Le NDP et le statut de C1 lisent toujours le vrai
    MNH.
  - P2 sans âge du peuplement : le journal le dit (« stand age unknown
    »), au lieu du seul « Calculated » du cœur. La vue l’expliquait
    déjà.

## nemetonshiny 2026.10.1 (2026-10-09)

Première release au **versionnage calendaire `AAAA.M.N`**, comme le cœur
`nemeton` : la version dit l’année et le mois de la release, `N` son
rang dans le mois. Le cycle de dev reste en `.900x`, et
`version-consistency` vérifie le format et sa concordance avec la date
de cette entrée. Elle succède à la 2.0.1.

Changements cassants : aucun.

### Nuage de points drone

- **Nouveau sous-onglet Terrain › Import › « Nuage de points drone »**
  (spec 059 du cœur, `nemeton (>= 2.1.0)`).
  - On dépose le nuage d’un vol (`.las`, `.laz`, `.copc.laz`) : il est
    rangé dans `cache/layers/drone_nuage/` du projet.
  - On choisit LiDAR drone ou photogrammétrie, puis
    [`nemeton::traiter_nuage_points()`](https://pobsteta.github.io/nemeton/reference/traiter_nuage_points.html)
    produit le MNT, le MNS et le MNH, en tâche de fond (`ExtendedTask`).
  - En photogrammétrie, le MNT vient du LiDAR HD du projet (ou de la BD
    ALTI), et le MNH LiDAR HD sert à mesurer le décalage vertical sur
    sol nu. Les mosaïques LiDAR vides sont écartées.
  - Le MNH, le MNS et le MNT s’affichent sur une carte, avec les
    contrôles de qualité : points, densité, parts de sol et de bruit,
    décalage vertical retiré et son écart interquartile, et les
    avertissements du cœur. Le bilan est relu à la réouverture du
    projet.
  - Aucun code de plus pour la suite : `resolve_project_dem()` et
    `resolve_project_chm()` prennent les produits drone en premier, et
    le projet passe en NDP 2.
- Limite d’envoi de fichiers portée à 20 Go (`shiny.maxRequestSize`),
  pour les nuages de points.
- Plancher cœur `nemeton (>= 2.1.0)`.

### Marculus

- **Marculus : CSV au format 4 et lots d’affouage** (brief Marculus du
  2026-10-07, Marculus v0.52.0 à v0.55.1).
  - Chaque tige garde le `lot` attribué au martelage (colonne `Lot` du
    CSV, clé `lot` du `.marsync`). Il n’est jamais recalculé.
  - Les contextes portent `affouage`, `volumeMaxLotM3`, `Journal`, et,
    dans le CSV, `Tarif`, `TarifNumero` et `CoefficientForme`. Ces
    réglages sont gardés sur l’action (`reglages_terrain`) pour
    l’affichage, mais **jamais réémis** vers le téléphone : une clé
    absente laisse le terrain décider.
  - La synthèse du martelage montre, pour un contexte d’affouage, le
    bilan par lot : tiges, volume net, et état complet ou incomplet. Il
    suit la règle d’annulation des volumes : le lot de la tige retirée
    perd son volume. Un lot dont le volume atteint exactement le maximum
    est clos.
  - Un CSV `Journal;NET` (tiges à comptabiliser) est signalé comme un
    état de comptage. Il ne remplace jamais une tige lue dans un journal
    complet ou un `.marsync`.
  - Le CSV du bilan par lot (`Lot;Tiges;Volume_m3;Etat`) est reconnu et
    refusé, avec un message qui dit quoi importer.
  - Les textes d’aide parlent du « format 2 ou supérieur ».

### Caches et LiDAR

- **Caches contrôlés sur l’emprise** (brief LiDAR HD du 2026-10-07, §
  5). Ces caches étaient réutilisés sur la seule existence du fichier.
  Désormais :
  - `irc.tif` est contrôlé sur l’emprise, comme `ndvi.tif` ;
  - `ndvi_s2_v2.tif` et `spectral/<scène>/` portent une clé de géométrie
    (`<fichier>.cle`) et sont recalculés si les unités changent ;
  - un CHM Open-Canopy qui ne couvre plus les parcelles est mis de côté
    (`.perime`), puis la prédiction est relancée.
- **Repli lasR plafonné en mémoire.** Il dépassait le plafond de 12 Go
  avec 4 dalles. Il prend désormais au plus 4 workers, et un par 3 Go de
  la moitié de la RAM disponible. Réglable par
  `options(nemetonshiny.lasr_ncores =)` ou `NEMETON_LASR_NCORES`.
- Le reste du brief (la couche `IGNF_LIDAR-HD_METADONNEE:metadata`)
  était déjà livré par `0dbfaaeb`, gardé tel quel.

## nemetonshiny 2.0.1 (2026-10-09)

- **Dalles LiDAR HD vides refusées.** L’IGN publie parfois le nuage de
  points avant les rasters dérivés. Le WMS sert alors des dalles MNH/MNT
  valides au sens GeoTIFF, mais 100 % NoData, au lieu d’un 404. L’app
  les acceptait. Le calcul se terminait sans erreur, mais les familles
  Carbone, Risques, Production et Énergie restaient vides, et le MNT
  vide remplaçait la BD ALTI (Couchey, `20261008_212542_uywc`).
  Désormais :
  - une dalle sans pixel valide (moins de 1 %) est un échec, comme un
    404 : elle est supprimée du cache et le journal dit « vide (produit
    non encore publié par l’IGN) ». Les dalles et mosaïques vides déjà
    en cache sont purgées au recalcul suivant ;
  - une mosaïque qui couvre moins de 90 % de l’emprise n’est pas
    retenue. La chaîne passe alors à la source suivante : CHM dérivé du
    nuage COPC par lasR, puis Theia, puis Open-Canopy. Pour le terrain,
    elle prend le MNT lasR, sinon garde la BD ALTI ;
  - garde-fou final, quelle que soit la source : un CHM ou un MNT sans
    pixel valide sur l’emprise du projet n’est jamais retenu ;
  - l’accessibilité, la desserte et la reGénération (R3) ne prennent
    plus une mosaïque MNT LiDAR vide.
- **Cause des cases vides.** Un indicateur vide faute de CHM ou de MNT
  porte le statut `sans_chm` ou `sans_mnt`, et la vue famille explique
  pourquoi la case est vide.
- Brief cœur 2.0.0 : `create_qfield_project()` est remplacée par
  `create_qgis_project()` (plan d’échantillonnage). Le mock obsolète de
  `theia_configure_s3()` est retiré des tests SUFOSAT.

## nemetonshiny 2.0.0 (2026-10-08)

Jalon de la **spec 058** : la plateforme bâtit désormais les UGF d’une
forêt publique à partir du parcellaire ONF calé sur le cadastre. Elle
n’a plus d’autre façon de croiser l’ONF. Le code est celui de la 1.3.1.
Le numéro majeur marque la rupture livrée en 1.3.0 et 1.3.1 :

- **Ancien croisement ONF retiré, sans retour possible.** Ont disparu le
  calage « parcelle entière au-delà de 90 % », la purge sur la part
  forestière et le réglage `seuil_foret`. Un projet qui porte
  `seuil_foret` dans son `metadata.json` se relit sans erreur, mais ce
  réglage n’a plus d’effet. Les nouveaux réglages sont la couverture
  minimale, la tolérance d’accrochage, les largeurs et surfaces
  minimales, et le seuil de rattachement.
- **Nouveau modèle d’UGF** : chaque UGF peut porter sa parcelle
  forestière ONF dans les colonnes `onf_*`. Elles sont écrites dans
  `ugs.json` et dans l’export GeoPackage. Les fichiers antérieurs se
  lisent sans migration.
- **Deux chemins vers les UGF ONF** : croiser un projet existant
  (1.3.0), ou créer un projet depuis la forêt publique d’une commune
  (1.3.1).
- **API MCP** : nouveaux outils `appliquer_ugf` et `croiser_onf`.
- Plancher cœur `nemeton (>= 1.2.0)`.

## nemetonshiny 1.3.1 (2026-10-08)

- **Nouveau projet depuis la forêt ONF** (spec 058, chemin A) : un
  bouton du bloc ONF de la carte UGF ouvre une modale (département,
  commune). L’app retient les parcelles cadastrales de la commune qui
  touchent le parcellaire ONF, appartiennent à une personne publique
  (DGFiP) et sont couvertes au seuil des paramètres. Elle crée le projet
  avec ses UGF numérotées d’après les parcelles forestières, puis
  l’ouvre. Le projet courant est conservé, à la différence de l’import
  CSV. Le travail tourne en tâche asynchrone. Les parcelles non retenues
  sont listées de la plus couverte à la moins couverte. Mesuré sur
  Sombernon : « Forêt communale de Sombernon », 20 parcelles (204,7 ha),
  58 UGF, écart médian de calage 3,2 m, 48 à 70 s dans l’app.
- **Parcelles écartées** : une parcelle privée affiche aussi sa
  couverture ONF dès 1 %. À Sombernon, ZA 0029 est privée mais couverte
  à 99 %.
- Surfaces et écarts de calage des notifications ONF en notation
  française (virgule décimale).

## nemetonshiny 1.3.0 (2026-10-08)

- **Croisement ONF, chemin unique** (spec 058, briefs `ugf-depuis-onf`,
  `onf-nouveau-chemin-seul`, `onf-chemin-unique-api-coeur`) : le bouton
  « Croiser avec l’ONF » et l’import CSV ne passent plus que par
  [`nemeton::construire_ugf_onf()`](https://pobsteta.github.io/nemeton/reference/construire_ugf_onf.html).
  Le parcellaire ONF est recalé sur le cadastre (calage élastique), qui
  n’est jamais déformé. Un seul appel couvre tout le projet, communes
  voisines comprises. L’ancienne chaîne (calage « parcelle entière
  au-delà de 90 % », purge sur la part forestière, `seuil_foret`) est
  retirée. Le croisement tourne en tâche asynchrone, car le premier
  appel télécharge le fichier DGFiP (376 Mo).
- **Parcelles hors régime forestier** : avec la purge cochée, les
  parcelles privées, trop peu couvertes par l’ONF ou hors parcellaire
  ONF quittent le projet. La notification les liste avec leur raison et
  leur propriétaire DGFiP. L’import CSV garde toujours toutes ses
  parcelles.
- **Paramètres ONF** : couverture minimale, et en réglages avancés
  repliés la tolérance d’accrochage, la largeur et la surface minimales
  d’une UGF hors ONF et le seuil de rattachement, avec un bouton «
  Valeurs par défaut ». Les bornes sont contrôlées. Un ancien
  `metadata.json` qui contient `seuil_foret` se relit sans erreur.
- **N° ONF dans les UGF** : colonnes `onf_foret_id`, `onf_foret_nom`,
  `onf_parcelle`, `onf_domaniale` et `onf_part`. Elles sont conservées
  par l’import, la fusion (si même parcelle forestière) et la division,
  et affichées dans le tableau, la popup et l’export GeoPackage. Un
  `ugs.json` antérieur se lit sans erreur.
- **Outils MCP** `appliquer_ugf` et `croiser_onf` : refus si un calcul
  tourne ou si le projet est verrouillé. `appliquer_ugf` refuse aussi un
  IDU inconnu et un pavage inexact, sans modifier le projet. Le retour
  indique enfin que les indicateurs sont périmés : `save_ug_data()` les
  avait déjà mis de côté, et le second contrôle répondait « non ».
- **reGénération** : l’axe ombre du classement des essences s’active
  avec le LAI réellement utilisé par UGF (spec 039). Sans clé CDS, le
  `lai_max` de BILJOU est tiré du nuage LiDAR et mis en cache (brief
  lai-lidar).
- **R5** : un test verrouille le sens de l’inversion du score.
- Plancher `Imports: nemeton (>= 1.2.0)`.

## nemetonshiny 1.2.2 (2026-10-08)

- **reGénération, onglets en tête** : « Carte + Tableau » et « Contexte
  régional (E-OBS) » remontent en haut du panneau, soulignés et avec
  icône, comme dans le Plan d’actions. Le bandeau d’état (projet requis,
  modèle NDP, avertissements) passe sous les onglets au lieu de les
  repousser.

## nemetonshiny 1.2.1 (2026-10-08)

Reliquat de l’audit des briefs cœur → app du 2026-10-08, et pictogramme
feuillu de RECONFORT.

- **Carte bivariée E-OBS, cache périmé** (brief 034 bivariate-cache,
  bug A) : un `context_bivariate.tif` écrit sous un autre schéma (3 × 3
  hérité, ou `palette$ncol` absent) n’est plus servi ; il est recalculé
  en 5 × 5. La vue T°max et la vue précipitations ne sont pas
  concernées.
- **UGF nommées dans le bandeau de cause** (brief trois-derniers-points,
  point 1.3) : quand un indicateur n’est que partiellement vide et que
  le cœur en donne la cause (A5 `skipped_no_reference`, repli R1…), le
  bandeau de la vue famille cite les UGF concernées (cinq au plus, puis
  « (+n) »).
- **Libellés d’indicateurs lus dans le cœur seulement** (brief
  indicator-families, étape 4) : les 40 clés `indicator_<CODE>` retirées
  ; `clean_indicator_label()` résout aussi les codes courts (`C1`, `R5`)
  par
  [`nemeton::indicator_labels()`](https://pobsteta.github.io/nemeton/reference/indicator_labels.html).
- **R5** (brief 008 R5-brief-shiny-radar) : test « pas de double
  inversion » (R5 brut transmis au cœur, qui l’inverse) ; clés
  `r5_label` / `r5_tooltip` inutilisées et périmées (« FORDEAD seul »)
  retirées.
- **Nettoyage** : 15 clés `foret_ancienne_*` orphelines depuis la source
  nationale automatique (spec 031) ; commentaire périmé sur la colonne
  `P1` (brief 057 §4 bis) ; guide de l’application à jour de l’onglet
  **Atlas** (sous-onglets Sélection / Synthèse) et des sous-onglets du
  Suivi sanitaire.
- **Suivi sanitaire, pictogramme RECONFORT** : l’onglet RECONFORT et son
  sous-onglet de carte portaient un résineux (`tree-fill`), comme
  FORDEAD. RECONFORT suit les feuillus (chêne, châtaignier) : il porte
  désormais un arbre à houppier rond, dessiné en SVG au format des
  icônes Bootstrap (qui n’ont pas de feuillu).

## nemetonshiny 1.2.0 (2026-10-08)

Restes des briefs cœur → app (audit du 2026-10-07).

- **Badge canopée** (brief 033) : la provenance passe par
  [`nemeton::canopy_provenance()`](https://pobsteta.github.io/nemeton/reference/canopy_provenance.html)
  ; troisième état « CHM ML (Open-Canopy) ». Les clés internes
  deviennent celles du cœur (`lidar_hd`, `prosail_s2`, `opencanopy`).
- **Desserte, pistes OSM hors BD TOPO** (brief desserte-visualisation) :
  le calque montre enfin le gisement, `osm_hors_corridor` rendu par
  [`foretaccess::comparer_desserte_osm()`](https://pobsteta.github.io/foretaccess/reference/comparer_desserte_osm.html),
  et non plus l’acquisition brute.
- **Étapes E-OBS** (brief 034 §2.1) : requête CDS, décompression,
  lecture, réduction s’affichent sous le bouton « Auto (E-OBS) ».
- **Forçage BILJOU** (brief 027 biljou) : la notification du moteur
  nomme l’unité SAFRAN ou l’unité × année ERA5 en cours.
- **Licence E-OBS** (brief 027 brancheA §5) : attribution ECA&D /
  Copernicus et licence non commerciale sous la carte de contexte.
- **A5** (brief 032 a5-diagnostic) : cause nommée
  `skipped_no_reference`.
- **Carte reGénération, deux couches** : « ΔT°max × ΔVPD » (brief 027
  onglet §4.3), carte bivariée 3 × 3 en terciles des UGF du projet, et «
  Meilleure essence » (spec 039 §7), l’essence classée première par
  [`nemeton::regen_rank_species()`](https://pobsteta.github.io/nemeton/reference/regen_rank_species.html).
- **Typage de desserte, voie IFN** (brief 040) : choix « taux saisi /
  référentiel IFN (par essence) ». L’essence vient de la BD Forêt du
  projet, la SER de `ensure_ugf_ser()` ; en NDP 0, P1 vide est comblé
  par
  [`nemeton::completer_volume_ifn()`](https://pobsteta.github.io/nemeton/reference/completer_volume_ifn.html).
  Le résultat affiche l’échelon du taux (SER, GRECO ou national), la
  part du volume issue de la référence IFN et le nombre d’essences non
  reconnues. Mesuré sur Couchey : 13 parcelles sur 23 comblées, taux
  régional SER C20, moins d’une seconde.
- **Familles d’indicateurs** (brief indicator-families, points 2, 3
  et 5) : le menu des 12 familles est construit par boucle sur
  [`nemeton::indicator_families()`](https://pobsteta.github.io/nemeton/reference/indicator_families.html)
  ; `FAMILLE_NMT_MAP` (tiré par `getFromNamespace`) disparaît au profit
  de `get_famille_code()` ; l’ordre des familles de l’export PDF et des
  objectifs du plan d’actions vient du cœur ; code mort retiré dans
  `mod_synthesis.R`. Les clés i18n `famille_*` restent un repli, écrasé
  à l’exécution par le cœur et vérifié par un test.

## nemetonshiny 1.1.0 (2026-10-07)

- **Onglet Atlas à sous-onglets** : « Sélection » et « Synthèse »
  deviennent deux sous-onglets de l’onglet principal « Atlas », comme
  les quatre sous-onglets de « Terrain accessible ». La barre de
  navigation perd un onglet. Le bouton « Voir les résultats », les liens
  profonds (`?tab=synthesis`, et maintenant `?tab=atlas`), le tour guidé
  et la carte UGF suivent ; les messages qui renvoient à ces écrans
  disent « Atlas › Sélection » / « Atlas › Synthèse ». Nouveau
  `R/service_navigation.R` (onglet logique ↔︎ onglet parent).

- **Suivi sanitaire à sous-onglets** : les trois modes FAST, FORDEAD et
  RECONFORT deviennent des sous-onglets de « Suivi sanitaire » ; le
  bouton radio « Mode de suivi » de la barre latérale est retiré. Le
  navset reprend l’identifiant `mode` et ses valeurs (`quick` / `health`
  / `reconfort`) : paramètres de la barre latérale et sous-onglets
  internes (alertes, carte, plan de validation) suivent le mode
  exactement comme avant. Clés i18n `monitoring_onglet_*` ajoutées,
  `monitoring_mode_label` / `monitoring_mode_{quick,health,reconfort}`
  retirées.

- **LiDAR HD** : les dalles sont désormais listées par la couche WFS
  `IGNF_LIDAR-HD_METADONNEE:metadata` de la Géoplateforme (colonnes
  `url_mnh`, `url_mnt`, `url_mns`, `url_npl`). Les couches par produit
  (`IGNF_MNH-LIDAR-HD:dalle`, `IGNF_MNT-LIDAR-HD:dalle`,
  `IGNF_NUAGES-DE-POINTS-LIDAR-HD:dalle`) ont été retirées par l’IGN et
  répondent 404 : aucun projet ne trouvait plus de dalle, et le calcul
  basculait sur la reconstruction lasR depuis les nuages de points, qui
  dépasse le plafond mémoire de 12 Go. Les couches par produit restent
  essayées en repli. Les noms de fichiers sont inchangés : les dalles
  déjà en cache sont réutilisées.

## nemetonshiny 1.0.1 (2026-10-07)

- L’onglet « Sélection » s’appelle désormais **« Atlas »** (FR et EN).
  Les messages qui y renvoient (retrait des parcelles hors forêt ONF,
  plan d’échantillonnage, mode local SQLite) suivent. La clé technique
  `tab_selection` est inchangée.

## nemetonshiny 1.0.0 (2026-10-06)

Première version stable. Elle repart de zéro : les projets et les bases
créés avec une version 0.x ne sont pas repris.

Adoption du cœur **nemeton 1.0.0** (brief
`nemeton/specs/057-contrat-api-1.0/brief-nemetonshiny-1.0.0.md`).
Plancher `Imports: nemeton (>= 1.0.0)`.

#### Rupture : la 1.0.0 repart de zéro

- **Aucune migration des projets 0.x** (décision du 2026-10-06). Chaque
  projet porte désormais un marqueur `format_projet = 1`. Un projet sans
  marqueur apparaît « Antérieur à la 1.0 » dans la liste et ne propose
  que sa suppression ; l’API le refuse avec une erreur de classe
  `nemetonshiny_projet_ancien`. Il faut le recréer avec les mêmes
  parcelles.
- **Bases de données neuves** : le cœur 1.0.0 refuse toute base créée
  avant lui (erreur `nemeton_legacy_schema`). L’application l’explique
  maintenant en clair (« base antérieure à la 1.0.0 : la recréer »),
  pour la base de suivi sanitaire comme pour la base PostGIS.
  `inst/sql/schema.sql` décrit à lui seul le schéma complet (colonnes
  `_norm`, archives de reGénération et du plan d’actions) ; les six
  fichiers `migration_00N_*.sql` sont retirés.
- Supprimés :
  - le contrôle de « sens des indicateurs » (`indicator_sense_version`,
    invalidation et avertissement à l’ouverture) ;
  - la fonction exportée `projet_migrer()` et l’erreur
    `nemetonshiny_projet_perime` ;
  - la lecture des anciens formats de fichiers (`atomes.gpkg`,
    `atome_id`, métadonnées d’avant 0.16).

  L’initialisation des UGF à la première ouverture est conservée, sous
  son vrai nom (`ensure_project_ug()`), avec la mise de côté des
  fichiers UGF illisibles.
- [`projet_etat()`](https://pobsteta.github.io/nemetonshiny/reference/projet_etat.md)
  expose `format_projet` et `format_ok` à la place de `sens_vu`,
  `sens_courant` et `migration_necessaire` ;
  [`projets_lister()`](https://pobsteta.github.io/nemetonshiny/reference/projets_lister.md)
  expose `format_ok` à la place de `sens_a_jour`.

#### Valeurs du cœur 1.0.0 (spec 056) expliquées dans l’interface

- **P2 sans âge réel** : la BD Forêt ne fournit plus d’âge inventé, si
  bien que P2 (mode CHM) est vide. La fiche le dit (`p2_sans_age`) et
  propose le mode IFN. C1, retombé sur le NDVI faute d’âge et de modèle
  LiDAR, est signalé comme valeur indicative (`c1_ndvi_sans_age`).
- Nouveaux statuts traduits FR/EN :
  - P3 calculé sur le seul diamètre (ou diamètre et forme, ou diamètre
    et défauts) ;
  - P2 hors des courbes de station ;
  - indicateurs conditionnels sans leur source : microclimat (A3, A4,
    W4, R6), coupes rases SUFOSAT (T3), données spectrales (B4, L3), et
    zone non couverte.
- Couche INPN « zones humides » retirée : son motif ramenait surtout des
  ZNIEFF, et le cœur ne la lisait pas.
- FORDEAD exige **Python ≥ 3.11** (README, guide).

#### À faire par les utilisateurs

Recréer les projets, la base de suivi sanitaire (SQLite ou PostgreSQL)
et la base PostGIS si elle est utilisée. Les valeurs changent nettement
: W3 baisse de 50 à 70 points sur LiDAR, N1 d’environ 20 points, et P2
reste vide sans âge réel.

## nemetonshiny 0.157.1 (2026-10-06)

#### Added

- **Guide de l’application**
  ([`vignette("guide-application_fr")`](https://pobsteta.github.io/nemetonshiny/articles/guide-application_fr.md),
  article du site pkgdown), repris du cœur, qui le retire dans sa 1.0.0.
  Il est réécrit pour l’application actuelle : onglets et parcours
  (Sélection et UGF, Synthèse, Familles, Plan d’actions, Terrain, Suivi
  sanitaire FAST / FORDEAD / RECONFORT, reGénération), réglages, usage à
  plusieurs (rôles, verrou, pas d’isolation), API hors interface, liens
  profonds et serveur MCP. Brief
  `vers-nemetonshiny/2026-10-06-nemeton-guide-app-a-reprendre.md`.

## nemetonshiny 0.157.0 (2026-10-05)

Briefs du cœur `nemeton` 0.213.0 à 0.216.0. Plancher
`Imports: nemeton (>= 0.216.0)`.

#### Changed

- **Scores de famille et score global pondérés par la surface des UGF**
  (n° 66,
  [`nemeton::aggregate_family_scores()`](https://pobsteta.github.io/nemeton/reference/aggregate_family_scores.html)).
  Une UGF de 0,5 ha ne pèse plus autant qu’une UGF de 50 ha. **Les
  scores affichés changent** : onglet Synthèse (score global, radar,
  tableau), rapport PDF, prompt de synthèse IA,
  [`projet_etat()`](https://pobsteta.github.io/nemetonshiny/reference/projet_etat.md)
  et serveur MCP, qui donnent maintenant tous les mêmes chiffres. Le
  prompt IA citait jusque-là une moyenne simple des familles comme «
  score global », il reprend celui de l’onglet. Les valeurs des
  indicateurs ne changent pas : `indicator_sense_version` reste le même.
- **Composite NDVI Sentinel-2 de C2** construit par le cœur (n° 64,
  [`nemeton::build_ndvi_season_composite()`](https://pobsteta.github.io/nemeton/reference/build_ndvi_season_composite.html)),
  qui retire l’offset radiométrique des scènes traitées depuis 2022
  (0.215.0). L’ancien cache `ndvi_s2.tif`, biaisé (NDVI sous-estimé
  d’environ 0,3 en forêt), est supprimé ; le nouveau s’appelle
  `ndvi_s2_v2.tif`.
- **Indices ombrothermiques** (mois secs de Gaussen, De Martonne) du
  contexte reGénération calculés par le cœur (n° 65,
  [`nemeton::climate_ombrothermic_indices()`](https://pobsteta.github.io/nemeton/reference/climate_ombrothermic_indices.html)).

#### À faire par les utilisateurs

- **Recalculer les projets** : avec le cœur 0.212 à 0.216, R1
  (`fire_exp`), R5, S3, les indices de famille et C2 changent.
- **Relancer FORDEAD** sur les zones suivies, et s’attendre à des
  alertes FAST très différentes (mode tendance surtout) et à des courbes
  NDVI post-2022 nettement plus hautes : l’offset Sentinel-2 est
  corrigé. Les cartes FAST en cache sont recalculées seules (leur clé
  porte la version de radiométrie).

## nemetonshiny 0.156.1 (2026-10-05)

#### Added

- **Signal « page prête » pour VICTOR** (brief
  `vers-nemetonshiny/2026-10-05-signal-pret-pour-victor.md`). Ouverte
  par une autre page, l’application envoie une fois
  `postMessage({source: "nemetonshiny", type: "ready" | "invalid", project, tab})`
  à cette page. Le signal part quand le lien profond est appliqué et que
  Shiny est au repos depuis 1 s sans sortie recalculée, ou aussitôt pour
  un lien refusé. Origine `NEMETON_VICTOR_ORIGIN` (défaut
  `http://127.0.0.1:8788`, jamais `"*"`) ; rien n’est envoyé sans
  opener.

#### Fixed

- **Le serveur entier s’arrêtait** quand un onglet était fermé pendant
  la restauration d’un projet. Depuis shiny 1.14, lire un réactif d’une
  session fermée lève une erreur, et dans un rappel `later` elle
  remontait jusqu’à `runApp()`. Les 31 rappels passent par
  `.later_sur()`, qui ignore cette erreur et laisse remonter les autres.
- **Mode dev (`load_all(); run_app()`) cassé** :
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  source `tests/testthat/helper-*.R`, et un patch de test remplaçait
  [`promises::future_promise`](https://rstudio.github.io/promises/reference/future_promise.html)
  par une fonction rendant `NULL`. Toute tâche asynchrone rendait donc
  `NULL` ; la restauration de projet se relançait en boucle (des
  milliers de fois par minute). Les patches ne s’appliquent plus que
  sous testthat (`TESTTHAT=true`).

## nemetonshiny 0.156.0 (2026-10-05)

Mise en œuvre des constats ouverts de l’audit 1.0, en huit lots.

#### Fixed : sécurité et robustesse

- **Secrets** : fichiers de clés Theia/LLM lisibles par le seul
  propriétaire dès leur création ; `PGSSLMODE` imposé hors localhost
  pour la base de suivi ; identifiants masqués dans les erreurs de base
  et dans les messages ntfy ; avertissement unique pour un topic ntfy
  public sans jeton.
- **Keycloak de développement** : realm renommé
  `keycloak/realm-nemeton-dev.json`, sans aucun secret en clair. Secret
  client et mots de passe viennent de variables **obligatoires**
  (`.env.example`) : `docker compose` refuse de démarrer sans elles.
- **Lecture seule** : commentaires, actions de desserte et plan
  d’actions n’écrivent plus rien en lecture seule. Le statut est
  recalculé à chaque changement d’authentification (connexion,
  déconnexion, autre compte). Audit et validation sanitaire signés par
  l’utilisateur connecté.
- **Écritures atomiques** : rognage OSO, mosaïque et tuiles LiDAR
  (`.part`) ; une mosaïque ratée rend `NULL` et non plus la première
  tuile seule. Un calcul dont aucun indicateur n’aboutit est un échec,
  et non plus un projet « terminé » vide.

#### Fixed : multi-utilisateurs

- **Langue par session** : changer de langue ne touche plus l’option
  globale partagée par toutes les sessions (`?lang=` au rechargement).
- **Hors de la boucle Shiny** : analyse reGénération, appels LLM
  (synthèse, familles, plan d’actions, conseil reGénération) et
  battement du verrou passent en tâches asynchrones. Délais pour
  l’enfant Python (30 min d’inactivité, 12 h au total) et chien de garde
  par étape de la chaîne.

#### Fixed : suivi sanitaire, caches, desserte

- Zones de suivi : vrai échec en cas de problème, garde sur le backend
  réel (SQLite local compris). G3 contrôlé avant FORDEAD. Annulations
  RECONFORT/FORDEAD/FAST fiables. RECONFORT calculé sur la zone `_tot`.
- Caches de couches indexés sur l’emprise. Réseau de desserte invalidé
  quand le tampon ou les parcelles changent, un GeoPackage par moteur.
  Rayon pris en compte dans le contexte reGénération. RVT régénéré si
  périmé.
- Import de ténements : CRS deviné et signalé ; éléments hors des
  parcelles rejetés et comptés (ils étaient rattachés en silence à la
  première parcelle). Une contenance absente ou nulle retombe sur la
  surface géométrique, et la migration UGF n’avorte plus.
- Configuration des sources : enregistrer un bloc ne fait plus perdre
  les saisies en cours des autres blocs.
- Score global indisponible : état « pas de données » au lieu d’un
  plantage.

#### Changed : interface et qualité

- Badges NDP lisibles (texte sombre, contraste AA) et traduits. Un seul
  bouton principal dans la Synthèse (GeoPackage en
  `btn-outline-primary`).
- Avertissements de téléchargement, rapport PDF et derniers textes en
  dur passés par l’i18n ; trois clés en double supprimées ; balisage cli
  retiré d’un message.
- Annonces de sélection au lecteur d’écran rétablies ; écouteurs
  JavaScript qui s’empilaient (piège de focus des modales, validation)
  dédoublonnés ; noms d’indicateurs échappés.
- Code mort supprimé (radar et palettes de `utils_theme.R`,
  `tenement_split_by_line()`, `db_load_parcels()`, `needs_migration()`,
  sept helpers cadastre/communes, `DATA_SOURCES` en double). Blocs
  roxygen remis sur leur fonction. Méthode `print` de l’i18n
  enregistrée.
- Logo allégé (1,1 Mo → 210 Ko). NEWS et CHANGELOG archivés avant
  0.130.0 (`NEWS-archive.md`, `CHANGELOG-archive.md`).
- CI : job `R-CMD-check-oldrel` (version précédente de R), non bloquant.
  Quatre tests vides supprimés, un test du formulaire projet réparé.

#### Documenté, pas corrigé

- **Pas d’isolation entre utilisateurs** dans une même instance (CONTRAT
  §2) : une instance correspond à un collectif de confiance.
- Trois calculs métier à rapatrier dans le cœur (composite NDVI, indices
  Gaussen et De Martonne, moyenne des UGF non pondérée par la surface) :
  brief `vers-nemeton/2026-10-05-logique-metier-a-rapatrier.md`.
- Reporté après la 1.0 : factoriser `mod_monitoring.R` (3 400 lignes,
  trois machineries de tâche presque identiques) et `mod_action_plan.R`.

## nemetonshiny 0.155.0 (2026-10-05)

#### Fixed — Briefs coeur 0.208 a 0.212 (audit 1.0) soldes cote app

- **T2 n’est plus NA sur tous les projets** (brief 0.212.0 §4). Depuis
  `nemeton 0.212.0`, T2 rend NA sans source ; l’app ne lui passait ni N2
  ni T1. N2 est desormais calcule avant T2 et transmis comme source
  prioritaire, T1 en repli (une source toute NA n’est pas transmise). Un
  T2 deja enregistre tout NA est recalcule au prochain lancement.
- **Methode de R1 expliquee** : `r1_status` (repli sans fireexposuR,
  sans BD Foret, echec de fireexposuR ; R1 non calcule faute de MNT ou
  de composante) traduit FR/EN dans la fiche de l’indicateur. Le bandeau
  retient le premier statut traduit : un repli sur une seule unite n’est
  plus masque par la methode nominale des autres.
- **Purge des caches de zones** :
  `prune_orphan_zone_caches(project_uuid =)` (brief 0.209.0) - rien
  n’est purge si la base connectee ne connait aucune zone du projet (app
  pointee sur une autre base).
- **Corpus RAG** : la racine du corpus (`nemeton.corpus_root` /
  `NEMETON_CORPUS_ROOT`) est resolue dans la session et transmise au
  worker d’import, qui ne recevait pas l’option (brief 0.210.0).
- **Sources documentaires et reponses IA rendues sans HTML brut**
  (`markdown_safe()`) :
  [`shiny::markdown()`](https://rdrr.io/pkg/shiny/man/markdown.html)
  laissait passer `<img onerror=...>` ; les citations Markdown du coeur
  ne sont pas echappees (brief 0.210.0). Les liens `<https://...>` des
  citations sont conserves.
- **Motifs du rapport d’import des validations** traduits
  (`unknown_stade`, `missing_stade`, `no_alert_within_snap`).

#### Added — Pilotage par un assistant (brief `specs/BRIEF-pilotage-victor-aigora.md`, lot A)

- **Serveur MCP** (`inst/mcp/server.R`, `mcptools` en `Suggests`) : huit
  outils pour Claude Code / AIGORA / VICTOR - `lister_projets`,
  `resume_projet`, `lancer_calcul`, `etat_calcul`, `annuler_calcul`,
  `generer_rapport`, `exporter_gpkg`, `url_app`. Fines enveloppes de
  l’API hors interface ; un projet se designe par son id ou son nom
  (casse et accents ignores ; plusieurs candidats -\> liste, jamais de
  choix silencieux). Reponses JSON `{"ok": ...}`.
  `session_tools = FALSE` : sans lui, mcptools transferait les appels
  vers la session RStudio ouverte. Verifie en stdio de bout en bout.
- **Calcul detache** : `lancer_calcul` demarre un `Rscript` en session
  propre (`setsid`) qui survit a la tache de l’assistant, par le meme
  chemin que l’application (plafond memoire, journal).
  `data/compute_job.json` suit pid, statut et erreur ; un processus
  disparu sans finir est signale `echec` avec la fin du journal. Refus
  si un calcul tourne (assistant ou application), si le projet est
  verrouille en edition, ou si une migration est necessaire.
- **Liens profonds** `?project=<id>&tab=<onglet>` : le projet s’ouvre
  par le meme chemin que les cartes ” projets recents “, l’onglet est
  selectionne une fois ce projet charge ; valeur inconnue ignoree avec
  un avertissement. `NEMETON_APP_PORT` fixe le port des liens construits
  par `url_app`.

#### A savoir

Les releases coeur 0.208 a 0.212 changent beaucoup de valeurs (volumes
de desserte, indice de regeneration, R3, R4, B1, B3, L1, L2, A1, A2, W1,
W2, R1, R5, R7, S1, S2, T1, T2, essences resineuses) : **recalculer les
projets**. Calibrages coeur a valider : borne B1 = 4 statuts, cout B3,
reference A2 = 100, contrastes OSO de L1, borne E1/E2 = 2,64.

## nemetonshiny 0.154.0 (2026-10-04)

#### Fixed — Une lecture ne detruit plus les indicateurs

- **`invalidate_indicators()` renomme au lieu de supprimer.** Un simple
  chargement d’un projet calcule avant un changement de sens (spec 048)
  supprimait `data/indicators.parquet` sans retour possible (incident du
  2026-10-04 sur Couchey, via `load_project()` -\>
  `ensure_indicator_sense_current()`). Le fichier devient
  `data/indicators.perime-v<sens>-<date>.parquet` ; deux generations
  sont conservees et listees dans `metadata.json` (`indicateurs_perimes`
  : fichier, sens, motif, date). Vaut pour toutes les invalidations
  (sens, decoupage UGF). Si le renommage echoue, les indicateurs restent
  en place.
- **Un projet neuf porte le marqueur de sens courant.**
  `create_project()` ne posait pas `indicator_sense_version` : un projet
  cree puis calcule sans passer par l’ouverture dans l’application etait
  vu en sens v1, et ses indicateurs tout juste calcules etaient
  invalides a la premiere ouverture.

#### Changed — Plancher coeur

- **`Imports: nemeton (>= 0.212.0)`** (brief coeur 0.212.0, seconde
  passe sur les calculs) : la borne de normalisation d’E1/E2 double
  (2,64, densite seche) ; tests alignes. Les projets existants sont a
  recalculer, beaucoup d’indicateurs changent de valeur (cf. NEWS de
  `nemeton` 0.212.0).

#### Added — API hors interface (brief aigora-nemeton du 2026-10-04)

- **Neuf fonctions exportees** pour piloter un diagnostic sans
  l’application
  ([`?api_hors_interface`](https://pobsteta.github.io/nemetonshiny/reference/api_hors_interface.md))
  :
  [`projets_lister()`](https://pobsteta.github.io/nemetonshiny/reference/projets_lister.md),
  [`projet_etat()`](https://pobsteta.github.io/nemetonshiny/reference/projet_etat.md),
  [`projet_lire()`](https://pobsteta.github.io/nemetonshiny/reference/projet_lire.md),
  `projet_migrer()`,
  [`parcelles_commune()`](https://pobsteta.github.io/nemetonshiny/reference/parcelles_commune.md),
  [`projet_creer()`](https://pobsteta.github.io/nemetonshiny/reference/projet_creer.md),
  [`projet_calculer()`](https://pobsteta.github.io/nemetonshiny/reference/projet_calculer.md),
  [`projet_rapport()`](https://pobsteta.github.io/nemetonshiny/reference/projet_rapport.md),
  [`projet_gpkg()`](https://pobsteta.github.io/nemetonshiny/reference/projet_gpkg.md).
  Fines enveloppes des services existants.
- **[`projet_lire()`](https://pobsteta.github.io/nemetonshiny/reference/projet_lire.md)
  n’ecrit rien** : meme construction que l’onglet Synthese (R5, R6/R7,
  scores de famille du coeur), sans les migrations d’ouverture. Si une
  migration serait necessaire, erreur classee
  `nemetonshiny_projet_perime` ; `projet_migrer()` l’applique
  explicitement. Test d’empreinte : aucun fichier du projet ne change.
- **Erreurs classees** (`nemetonshiny_erreur` et sous-classes) et
  contrat des commentaires du rapport documentes dans `CONTRAT.md`
  (section 1 bis).
- **`NEMETON_PROJECT_DIR`** fixe le dossier des projets par defaut hors
  interface (`run_app(project_dir =)` l’emporte).

#### Changed — Pilotage VICTOR / AIGORA, etape 1 : service de synthese

- **Scores de famille et score global extraits dans
  `R/service_synthesis.R`** (`project_family_scores()`,
  `project_family_means()`, `project_global_index()`,
  `project_synthesis_summary()`). L’onglet Synthese les consomme ;
  comportement inchange. Prealable au serveur MCP du brief
  `specs/BRIEF-pilotage-victor-aigora.md` : un consommateur sans
  interface obtient exactement les memes chiffres que l’onglet, sans
  dupliquer le code. `project_synthesis_summary()` renvoie une liste
  serialisable (score global, 12 familles, NDP, confiance, nombre d’UGF
  et de parcelles).

## nemetonshiny 0.153.0 (2026-10-03)

#### Changed — Phase 3 de l’audit 1.0 : contrat public et packaging

- **`run_app(options = list(...))` fonctionne.** `options` est un
  argument a part entiere, fusionne avec les valeurs par defaut ; passe
  dans `...`, il entrait en conflit avec l’option fixe de `shinyApp()`,
  si bien qu’il etait impossible de choisir le port ou l’hote. Le
  navigateur ne s’ouvre plus qu’en session interactive, jamais sur un
  serveur.
- **L’image Docker se construit et sert l’application** (verifie : HTTP
  200, tous les paquets se chargent). Elle ne se construisait pas : base
  `rocker/r-ver:4.4.0`, dont le depot CRAN fige a mi-2024 ne contient ni
  `ellmer` ni `shinyOAuth` (passage en 4.6.1, la version de la CI),
  `devtools` absent de l’image (remplace par `remotes`), `git` manquant
  pour les paquets GitHub, `libuv` manquant pour `fs`. L’application
  tourne sous un utilisateur non root, avec les projets dans le volume
  `/data` a chemin fixe, et le CMD passe `options` et `project_dir`.
- **Licence : GPL-3 ou ulterieure**, alignee partout (`DESCRIPTION`
  `GPL (>= 3)`, texte complet dans `LICENSE.md`, README, ADR-006) ;
  `LICENSE-EUPL.md` marque comme historique.
- **`CONTRAT.md`** : le contrat public de la 1.0 (point d’entree,
  variables d’environnement, format des projets et ses garanties, schema
  PostGIS, profils d’experts, politique de compatibilite).
- **README** reecrit : prerequis reels (chaine Rust pour `foretaccess`,
  dependances GitHub), installation par `pak`, tous les parametres de
  [`run_app()`](https://pobsteta.github.io/nemetonshiny/reference/run_app.md),
  image Docker.
- **R CMD check sans WARNING** : plus aucun caractere non ASCII dans
  `R/` (chaines en `\uXXXX`, commentaires translitteres ; table des
  traductions verifiee identique), `future`, `arrow` et `geoarrow`
  passent en `Imports` (l’asynchrone et l’enregistrement des projets en
  dependent), `lidR` et `methods` declares, fichier `.s2.out` retire. Le
  moteur facultatif `opencanopy` (hors CRAN) n’est pas declare : il est
  resolu a l’execution
  ([`getExportedValue()`](https://rdrr.io/r/base/ns-reflect.html)),
  derriere son
  [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html), pour ne
  pas imposer son installation. La CI echoue desormais sur un WARNING.
- `main` est protegee : `version-consistency`, `R-CMD-check` et `tests`
  doivent etre verts avant un merge.
- `migration_001` signalee comme historique et destructive.

## nemetonshiny 0.152.5 (2026-10-03)

#### Fixed — Phase 2 de l’audit 1.0, lots B a D : ne plus perdre de donnees, ni les ecrire dans le mauvais projet

**Ecritures atomiques (lot B).** - `metadata.json`, parcelles
(GeoPackage et Parquet), tenements, `ugs.json`, indicateurs et
commentaires s’ecrivent sur une copie renommee ensuite sur la cible
(`R/utils_io.R` : `.write_json_atomic()`, `.st_write_atomic()`,
`.replace_file()`). Un worker tue en cours d’ecriture ne laisse plus un
JSON tronque (projet « corrompu ») ni un GeoPackage supprime sans
remplacant. - **Le decoupage UGF n’est plus ecrase sur une erreur de
lecture** : des fichiers UGF illisibles sont mis de cote dans
`data/ug_sauvegarde_<date>/` (trace dans `metadata$ug_sauvegarde`) avant
que la migration ne recree un decoupage par defaut. - **Un plan
d’actions illisible est copie** (`action_plan.illisible-<date>.json`)
avant d’etre remplace par un plan vide : la sauvegarde suivante ne
detruit plus les actions ni l’audit. - La synchronisation PostGIS d’un
projet est **transactionnelle** : un echec ne laisse plus le projet sans
parcelles, et deux synchronisations concurrentes ne dupliquent plus les
parcelles.

**Resultats asynchrones lies a leur projet (lot C).** - Fin ou
annulation d’un calcul : le projet n’est recharge que s’il est toujours
celui ouvert (`.est_projet_courant()`) ; l’affichage ne bascule plus sur
l’ancien projet pendant que verrou et sauvegardes suivent le nouveau. -
« Tout calculer » porte le projet qui l’a lance : l’etat du run s’ecrit
dans ce projet, et le run s’arrete si un autre projet est ouvert entre
deux etapes ; une reponse tardive ne rouvre plus un run clos. -
reGeneration (gel R7, contexte regional, moteur) : un resultat arrive
pendant qu’un autre projet est ouvert n’y est plus injecte. - Desserte
(OSM, detection, typage, optimisation), plan d’echantillonnage et
ingestion terrain sont remis a zero au changement de projet ;
l’ingestion attache le fichier **valide**, pour le projet de la
validation, et plus le fichier selectionne depuis. Appel
`import_qgis_gpkg()` au lieu de l’alias deprecie.

**Plan d’actions et UGF (lot D).** - **Le calendrier ne glisse plus au
1er janvier.** Les decalages `annee_cible` sont ancres sur
`plan$annee_base` (annee de creation ; pour un plan existant, annee de
sa premiere relecture, soit ce que l’utilisateur voit aujourd’hui). Une
seule conversion, `action_plan_annee_civile()`, pour la table, le
Kanban, le PDF, le GPKG et Marculus. **Le GPKG ne retranche plus un an**
: une action « 2028 » a l’ecran sort desormais « 2028 » dans le GPKG
terrain. - « Tout calculer » **n’efface plus jamais les actions** :
l’option « ecraser » restee cochee dans la modale IA n’est plus relue
par la chaine ; l’ecrasement manuel passe par la suppression auditee. -
**Editer le decoupage UGF invalide les indicateurs** (creation, fusion,
decoupe, deplacement : l’affectation tenement -\> UGF change) ; renommer
ou changer de groupe ne les touche pas. - **Changer les parcelles d’un
projet** met l’ancien decoupage UGF de cote, invalide les indicateurs et
le signale a l’utilisateur.

#### Fixed — Phase 2 de l’audit 1.0, lot A : plus de donnees inventees, plus de plantages francs

- **Plus de NDVI aleatoire.** Quand le WMS IGN echouait, l’app ecrivait
  dans `cache/layers/ndvi.tif` un raster `runif(0.5, 0.85)`, puis le
  relisait a chaque calcul comme une mesure (C1, masque du CHM).
  Desormais la couche est simplement absente (indicateur NA) et rien
  n’est mis en cache. Un ancien NDVI synthetique deja en cache est
  reconnu a sa signature (0,001 deg en EPSG:4326, valeurs entre 0,5 et
  0,85) et jete au prochain calcul : le projet retente le vrai
  telechargement.
- **Plus de valeurs aleatoires pour un indicateur inconnu.** Un
  indicateur dont la fonction n’existe pas dans le coeur (slug renomme,
  coeur trop ancien) recevait `runif(0, 100)`, sauvegarde comme une
  vraie valeur. C’est maintenant une erreur, que la boucle de calcul
  transforme en NA avec sa cause.
- **Plan de validation : plus de colonnes perdues.** L’accumulation dans
  `samples.gpkg` ne gardait que les colonnes communes avec les plans
  deja enregistres : un plan FAST persiste apres un plan FORDEAD
  effacait definitivement `alert_class` et `visit_order`. Union des
  colonnes (NA du bon type pour les manquantes) et ecriture sur une
  copie qui ne remplace le fichier qu’une fois ecrite.
- **Plantage de session sur les tiges non cubees.** `.format_m3()` sur
  un volume NA (tige Marculus sans hauteur) faisait tomber la session a
  chaque ouverture du projet.
- **Deploiement sans base de donnees** : un utilisateur connecte n’est
  plus mis en lecture seule comme si un autre tenait le verrou
  (`lock_acquire_or_null()` convertit la sentinelle « pas de base »).

## nemetonshiny 0.152.4 (2026-10-02)

#### Security — Phase 1 de l’audit 1.0 : failles fermees

Correctifs issus de la revue complete du depot (page « Audit
nemetonshiny 1.0 »).

- **Identifiant de projet valide cote serveur.** `get_project_path()`
  n’accepte plus qu’un segment de chemin unique (ni separateur, ni
  `.`/`..`, ni caractere de controle) et verifie que le dossier resolu
  reste sous la racine des projets, lien symbolique compris.
  L’identifiant arrive du navigateur et `delete_project()` supprime
  recursivement ce qu’il designe. La suppression d’un projet corrompu
  revérifie qu’il l’est, et refuse une session en lecture seule. La
  liste des projets prend le nom du dossier comme identifiant (un
  dossier copie gardait l’id de l’original).
- **L’authentification echoue ferme.** OAuth configure mais client
  indisponible (Keycloak injoignable, `shinyOAuth` absent) : la session
  reste non authentifiee, en lecture seule, au lieu de retomber en mode
  anonyme editeur.
- **« Sans role = editeur » reserve au mode anonyme.** Avec un
  fournisseur d’identite, un utilisateur sans role Nemeton n’a plus
  aucun droit (c’etait le cas par defaut avec Keycloak, qui ne transmet
  pas les roles dans `userinfo`). Les roles techniques de Keycloak
  (`offline_access`, `uma_authorization`, `default-roles-*`) sont
  ignores ; `gestionnaire`, role d’edition du realm livre, est reconnu.
  Une seule regle : `auth_has_role()` / `can_admin_app()`. **A faire sur
  un deploiement Keycloak existant** : publier les roles du realm dans
  `userinfo` (mapper « realm roles », claim `realm_access.roles`, option
  « Add to userinfo »), comme le fait desormais
  `keycloak/realm-nemeton.json`. Sans cela, tous les utilisateurs
  connectes passent en lecture seule.
- **Cles du serveur reservees a l’administrateur.** Enregistrer ou
  supprimer une cle Theia ou LLM (fichier dans le `~` du serveur,
  variables d’environnement de tout le processus) exige le role
  administrateur ; le mode anonyme (poste mono-utilisateur) le garde.
- **RAG** : la reinitialisation du corpus exige le role administrateur,
  comme les autres ecritures ; la table du rapport echappe tout sauf le
  badge d’action.
- **XSS stocke** : libelles et groupes d’UGF, nom de projet et essences
  Marculus sont echappes avant d’entrer dans les infobulles, popups,
  legendes et modales (editeur d’UGF, vues familles, plan d’actions).
- **PDF** : le nom de projet est echappe dans la page de titre du plan
  d’actions (un `_` ou un `&` faisait echouer le rendu) ; dans le
  rapport, les commentaires et metadonnees neutralisent l’antislash et
  le dollar, si bien qu’aucune commande TeX ne s’execute plus au rendu.
  `latex_escape()` imprime enfin un antislash correctement.
- **Mise a jour d’un projet** refusee a une session en lecture seule.
- **Docker** : `.dockerignore` exclut `.Renviron*`, `.env*`, `*.apikey`
  et `keycloak/` du contexte de construction (`COPY . /app`).
- **Realm Keycloak de developpement** : mapper des roles dans
  `userinfo`, `sslRequired` passe de `none` a `external`.

**Reste a faire par le proprietaire du depot** : `.Renviron.txt` est
suivi par git ; verifier qu’il ne contient que des valeurs factices et
faire tourner le topic ntfy s’il est reel.

## nemetonshiny 0.152.3 (2026-10-02)

#### Fixed — Bandeau d’invalidation : les Risques cites pour un projet venu de la v1

Depuis la v3 du sens des indicateurs (0.143.25), le bandeau affiche a
l’ouverture d’un projet invalide ne citait que Paysage, Dynamique
temporelle et Energie. Un projet calcule avant la v2 subit pourtant
aussi l’inversion des Risques (R1-R4, spec 048) : son utilisateur n’en
etait pas prevenu. `ensure_indicator_sense_current()` porte desormais la
version d’origine (`version_vue`), et un projet venu de la v1 recoit un
message qui cite les Risques (« plus le score est haut, moins l’UGF est
exposee »). Un projet venu de la v2 garde le message actuel.

## nemetonshiny 0.152.2 (2026-10-02)

#### Fixed — Houppiers : un echec n’est plus muet (brief du 2026-08-25, §2)

Le 2026-08-25, un projet recalcule n’avait ecrit aucun houppier, et rien
ne disait pourquoi : `precompute_houppiers()` rendait le meme `0` sur
cinq chemins, une erreur de segmentation finissait en avertissement
console, et l’export Marculus partait sans la couche, sans un mot. C’est
ce silence qui a laisse passer la panne « plus aucun houppier depuis fin
aout » (v0.144.1).

- **Une trace sur disque** : chaque calcul ecrit `metadata$houppiers`
  (`statut`, `nombre`, `date`, et `detail` en cas d’erreur). Les statuts
  distinguent ce qui demande des actions differentes : `ok`,
  `coeur_ancien`, `projet_absent`, `sans_chm`, `vide`, `chm_suspect`,
  `echec_segmentation`, `echec_ecriture`.
- **Une erreur n’est plus un resultat vide** : la segmentation qui leve
  rend un objet `houppiers_erreur` portant son message.
- **L’export le dit** : sans houppiers, le message de fin d’export le
  signale avec la raison consignee au calcul (ou « relancez le calcul »
  pour un projet calcule avant cette version) ; sans desserte, il
  renvoie a l’onglet Desserte. Le message passe alors en avertissement.

#### Changed — Date de martelage : le 1er janvier est annonce comme une annee cible (brief du 2026-08-24, option A)

Une action pas encore martelee part toujours vers Marculus avec le 1er
janvier de son annee cible, pour garder le tri de la liste sur le
telephone (decision du 2026-10-02, option A). Le message de fin d’export
dit desormais combien de contextes le portent : une annee de programme,
pas une date de chantier, a corriger dans Marculus au martelage (le
telephone permet deja de la modifier). Une date revenue du terrain
(import Marculus) continue de primer.

## nemetonshiny 0.152.1 (2026-10-02)

#### Fixed — P2 en mode CHM ne sature plus a 100/100 (ecart n. 17, `nemeton >= 0.207.0`)

En mode CHM, mode par defaut, P2 est un indice de station H0 **en
metres** (9 a 37 m), que la normalisation plafonnait a 15, le maximum en
m3/ha/an du mode historique : la plupart des peuplements sortaient a
100/100. `.add_normalized_indicators()` passe desormais la colonne de
statut de l’indicateur (`.p2_status = "indice_station_m"`, deja
transportee) a `nemeton::normalize_indicator(statut = )`, qui plafonne
alors a 40 m (H0 = 18,5 m donne 46/100). Le mode IFN (m3/ha/an) garde le
plafond de 15.

Le statut d’un calcul precedent est aussi retire avant d’ecrire le
nouveau : un P2 repasse du mode CHM au mode IFN, qui n’a pas de statut,
aurait sinon garde `indice_station_m` et ete normalise avec le plafond
en metres.

**Les scores P2 des projets en mode CHM baissent**, et la famille
Production avec eux : c’est la correction voulue. Un projet calcule avec
un coeur anterieur a 0.207.0 n’a pas de `.p2_status` : il faut
recalculer P2.

#### Added — Production du massif : prevision corrigee par FORMS-T (spec 054 lot 5-bis, `nemeton >= 0.206.0`)

Le panneau « Production du massif (IFN) » passe a
`ifn_production_domaines()` les covariables du massif
(`ifn_covariables_domaines()` : hauteur FORMS-T et altitude du MNT du
projet). Le coeur corrige alors la prevision de la SER de l’ecart entre
le massif et sa SER (`predicteur = "hybride"`, production en volume
seulement), avec une erreur reduite de 19 a 35 %.

- La hauteur est **toujours FORMS-T** (Theia, 10 m, en cm), quel que
  soit le CHM des indicateurs : le modele est cale dessus. L’annee la
  plus recente lisible est prise (de l’annee precedente jusqu’a 2019).
- Sans Theia, sans MNT, ou avec une covariable manquante, rien n’est
  passe et la prevision reste celle de la SER : le coeur annoncerait
  sinon une prevision hybride sans l’avoir corrigee.
- Le panneau nomme la prevision (SER, ou SER corrigee par FORMS-T de
  telle annee) et ajoute deux reserves : surface hors de la plage
  calibree (22 500 a 1 000 000 ha, variance extrapolee) et massif sans
  placette IFN (valeur predite, `nature = "prediction"`).

Plancher `Imports: nemeton (>= 0.207.0)`.

## nemetonshiny 0.152.0 (2026-10-02)

#### Added — Production IFN par sylvoecoregion : P2, E1 flux et production du massif (spec 054)

Cablage des modes **opt-in** du coeur (`nemeton >= 0.205.0`, plancher
`Imports` releve). Un nouveau bloc « Production IFN par sylvoecoregion »
dans Parametres › Sources & parametres choisit, par projet :

- **P2** : indice de station (CHM, defaut inchange) ou **production de
  la sylvoecoregion** (`indicateur_p2_station(source = "ifn_fh")`,
  m3/ha/an, Fay-Herriot) ;
- **E1** (seulement avec P2 IFN) : stock (defaut) ou **flux**
  (`production_field = "P2"`), avec une part recoltee choisie (curseur
  0-1) ou le taux observe par l’IFN dans la SER (`"ifn_ser"`). Aucune
  part par defaut n’est envoyee au coeur.

Au calcul, le code SER de chaque UGF est localise une fois
([`nemeton::localiser_ser()`](https://pobsteta.github.io/nemeton/reference/localiser_ser.html))
puis mis en cache (`data/ugf_ser.rds`, cle UGF + empreinte de geometrie
; un echec n’est pas mis en cache). P2 IFN et E1 flux **ne demandent
plus de CHM**. Les colonnes annexes du coeur (`P2_rse`, `P2_provenance`,
`P2_nature`, `E1_mode`) sont conservees en colonnes prefixees
(`.p2_rse`, …, `.e1_mode`, `.e1_taux`) et E1 recoit P2 et
`P2_provenance` dans ses unites. Un P2/E1 calcule sous un autre mode est
recalcule a la reprise.

Affichage : sous la carte P2, la valeur par SER avec sa RSE, son echelon
(SER / GRECO / national) et sa nature (modelisee ou moyenne brute), et
la mention que ce n’est **pas** la productivite de la station. E1 en «
recolte observee » est libelle « Bois-energie issu de la recolte
actuelle de la SER » avec un avertissement : jamais presente comme un
potentiel. La famille Production gagne un panneau « Production du massif
(IFN) » (`ifn_production_domaines()` sur l’union des UGF : valeur, RSE,
placettes, poids direct, part en bordure, avec reserves sous 0,2 /
au-dela de 50 % / sous 3 000 ha) et les ratios prelevement/production de
chaque SER (definitions IGN et vidange, RSE, mise en garde sur le biais
de +10 %). Calcules dans le worker de calcul (environ 5 s), persistes
dans `data/production_ifn.rds`.

Hors perimetre : covariables de domaine FORMS-T (`nemeton 0.206.0`, pas
encore publie) et `completer_volume_ifn()` (l’app ne comble pas P1).

## nemetonshiny 0.151.4 (2026-09-25)

#### Added — Plan d’actions : fiches des UGF selectionnees sous le graphique

Comme dans reGeneration, selectionner une ou plusieurs lignes du tableau
des actions affiche, sous le graphique du bilan, un bloc « Fiches des
UGF selectionnees » : une fiche par UGF (une par ligne) avec ses actions
triees par annee (annee, type, statut, priorite, volume, bilan), le
resume du martelage Marculus s’il existe, et un **commentaire libre**
par UGF. Les commentaires sont enregistres a part du plan
(`data/action_plan_ug_comments.json`, ecriture atomique, sauvegarde
differee d’une seconde) et ne sont pas modifiables en lecture seule. Le
bouton ambre « Inserer le conseil IA dans les UGF selectionnees »
recopie le dernier message de « Affiner le plan » (bloc JSON retire)
dans le commentaire de chaque UGF selectionnee. Verifie sous Chrome
headless : fiches affichees, tableaux sans debordement, commentaire
persiste puis relu.

## nemetonshiny 0.151.3 (2026-09-25)

#### Changed — Plan d’actions : le graphique du bilan passe sous le tableau

Dans la carte « Tableau des actions », la courbe du bilan cumule et les
totaux (cout, revenu, bilan, surface) etaient au-dessus du tableau. Ils
sont maintenant **sous** le tableau, juste apres la pagination. Le corps
de la carte n’est plus en mode « remplissage » : sinon, le tableau
s’etirait sur toute la hauteur et renvoyait le graphique tout en bas de
la carte. Verifie sous Chrome headless (pagination jusqu’a 521 px,
totaux a partir de 538 px) ; un test verifie l’ordre tableau puis
graphique.

#### Changed — reGeneration : le tableau des UGF s’intitule « Tableau des actions »

La carte du tableau de la colonne droite s’intitulait « UGF ». Elle
s’intitule maintenant « Tableau des actions » (nouvelle cle
`regen_table_title`). Le panneau vert des exports garde son titre, et
les fiches parcelles leur titre « UGF … ».

#### Removed — reGeneration : la case « Bilan hydrique seul (rapide) »

La case disparait de la barre laterale gauche : l’analyse lancee depuis
l’onglet est toujours complete (bilan hydrique et microclimat), comme
elle l’etait deja avec la case decochee, le reglage par defaut. L’option
reste dans le service
(`run_regeneration(cfg = list(hydric_only = TRUE))`) pour un appel
programmatique ; ses tests sont inchanges. La cle i18n
`regen_run_hydric_only` est supprimee.

#### Changed — reGeneration : le tableau des UGF comme celui du Plan d’actions

Dans reGeneration, sous-onglet « Carte + Tableau », le tableau des UGF
adopte la presentation de celui du Plan d’actions :

- **Colonne « UGF »** : la premiere colonne donne le libelle lisible («
  Foret domaniale d’Orleans – parcelle 1115 »), et non plus
  l’identifiant interne `ug_id`, qui sert de repli quand une UGF n’a pas
  de libelle. Les autres en-tetes sont traduits via les cles
  `regen_col_*`, et les valeurs arrondies a 2 decimales.
- **Recherche en regex** en haut du tableau, par exemple
  `parcelle 11|haute`.
- **Sous le tableau** : le nombre de lignes affichees (5, 10, 25, 50,
  toutes) et la pagination « Prec. 1 2 3 … Suiv. », en vert selon le
  theme, avec le compte d’UGF a droite.
- **Hauteur** : le tableau prend 60 % de la colonne et les fiches 40 %
  (contre 50/50 auparavant), pour que les lignes et la pagination
  tiennent.
- **Traduction** : tous les libelles du tableau passent par l’i18n.
- **Case « Masquer les UG mal couvertes » retiree** : elle masquait du
  tableau et des fiches les UG dont moins de 50 % de la surface a ete
  modelisee (`couverture_pct`, part de l’UG couverte par la grille
  microclimatique). Le tableau affiche desormais toutes les UG ; la
  colonne « Couverture (%) » dit sur quelle part de sa surface chacune a
  ete calculee.

L’ordre des lignes est inchange, donc le lien ligne -\> carte -\> fiche
parcelle aussi. Verifie sous Chrome headless sur une copie de «
Reconfort » : la recherche `parcelle 110|parcelle 111` ramene le tableau
de 24 a 13 UGF. Un test verifie le libelle, le repli sur l’identifiant
et l’ordre des lignes.

#### Added — un « i » explicatif sur Annee, Type et Priorite

Dans « Couche affichee », a droite de la carte des actions, chaque choix
porte un « i » (`info_popover_in_label()`) : un clic ouvre l’explication
sans changer de couche. Chacun dit comment la couleur d’une UGF est
choisie quand elle porte plusieurs actions :

- **Annee** : la prochaine echeance, c’est-a-dire l’annee la plus proche
  parmi ses actions (clair = proche, fonce = lointaine) ;
- **Type** : le premier type par ordre alphabetique ;
- **Priorite** : la plus haute (rouge, orange, vert).

Dans les trois cas, le gris signale une UGF sans valeur. Un test verifie
les trois « i ».

## nemetonshiny 0.151.2 (2026-09-25)

#### Changed — Plan d’actions : le choix de coloration passe a droite de la carte

Dans le sous-onglet « Carte + Tableau », le choix de coloration (Annee,
Type, Priorite) quitte l’en-tete de la carte, ou il se serrait contre le
titre. Il passe dans une barre laterale **a droite de la carte**, titree
**« Couche affichee »**, comme la carte de reGeneration :
`layout_sidebar`, barre toujours ouverte, boutons a la verticale. La
barre ne fait que 150 px et la marge autour de la carte est reduite,
pour que la carte garde sa largeur face au tableau. L’identifiant
`map_color_by` et le comportement sont inchanges.

Verifie sous Chrome headless : dans une fenetre de 1900 px, la carte
mesure 534 x 1048 px avec le panneau a sa droite, et le passage a « Type
» recolore la carte et sa legende. Un test verrouille la structure :
barre a droite, toujours ouverte, carte dans la zone principale et choix
dans le panneau.

## nemetonshiny 0.151.1 (2026-09-25)

#### Fixed — reimporter un martelage apporte enfin les volumes des tiges

Sur « Reconfort », les actions avaient bien leur volume total (244,7 m3
et 151,4 m3), mais les 141 tiges stockees n’en portaient aucun. Le
tableau et la carte de la fiche restaient donc sans volume. Les tiges
avaient d’abord ete importees depuis des CSV au format 2, sans volumes,
puis reimportees depuis des CSV au format 3. Les memes tiges revenaient,
avec le meme `uuid` et le meme `modifie`. A egalite, la fusion gardait
la version **deja stockee**, celle sans volume.

La version tout juste importee gagne desormais a egalite de `modifie`.
Il suffit de **reimporter** les fichiers : les tiges recuperent leurs
volumes, leur methode de cubage et leur mode de mesure. Un test couvre
ce cas, et la mutation est detectee.

## nemetonshiny 0.151.0 (2026-09-25)

#### Added — la fiche d’une action martelee : plan, diagramme par classe, tableau

Un double-clic sur une fiche du Kanban ouvre la fenetre d’edition de
l’action. Quand l’action a des tiges importees de Marculus, une section
**Martelage** s’ajoute sous le formulaire, dans une fenetre plus large
et defilante :

- **Plan de situation** : l’UGF de l’action et ses tiges georeferencees,
  colorees par essence avec les couleurs envoyees au telephone, cadre
  sur la parcelle. Fonds OSM ou satellite. L’infobulle d’une tige donne
  l’essence, la classe, la categorie et le volume.
- **Diagramme debout, empile par classe** : une barre par essence,
  empilee par classe de PB (en bas) a TGB, chaque classe dans la couleur
  de sa categorie, eclaircie pour la plus petite classe de la categorie.
  C’est le « detail par classe » de l’ecran Statut de Marculus, avec les
  memes couleurs et la meme nuance, mais redresse. Le total de l’essence
  s’affiche au-dessus de chaque barre, et la legende est groupee par
  categorie.
- **Tableau des tiges designees** : date, essence, classe, categorie,
  quantite, hauteur, qualite, volume, parcelle et fix GNSS.

Les tiges affichees sont celles qui restent **apres les annulations**,
selon la regle de Marculus : une annulation retire la derniere tige de
sa case (`marculus_tiges_designees()`). Les categories suivent les
seuils par defaut de Marculus (`SeuilsCategories.DEFAUT`) : PB \< 27,5
cm \<= BM \< 47,5 \<= GB \< 67,5 \<= TGB, en diametre. Une circonference
est ramenee au diametre, et le mode de mesure du contexte est desormais
recopie sur chaque tige a l’import. Les seuils reglables sur le
telephone ne sont pas exportes : ce sont donc ceux par defaut qui
s’appliquent.

Correctif general au passage : dans une fenetre, les widgets DT et
leaflet restaient vides. Ils reportent leur rendu tant que leur
conteneur n’a pas de taille, ce qui est le cas pendant l’animation
d’ouverture, et htmlwidgets ne les relance pas sur `shown.bs.modal`. Un
relais dans `custom.js` declenche `shown.htmlwidgets` a l’ouverture de
toute fenetre.

Verifie sous Chrome headless (vrai module, vrais scripts du Kanban,
copie de « Reconfort », 40 tiges) : le double-clic ouvre la fiche, la
carte charge ses tuiles et ses 41 formes, le diagramme dessine 42
segments groupes PB, BM, GB et TGB, et le tableau pagine « Tiges 1 a 15
sur 40 ».

## nemetonshiny 0.150.0 (2026-09-25)

#### Added — les volumes du martelage reviennent de Marculus

Marculus exporte desormais les volumes qu’il calcule sur le telephone
(commit `8cf54a9`, apres Marculus v0.50.1 ; brief
`briefs/vers-marculus/2026-09-25-volumes-exportes.md`). Marculus reste
ainsi la **seule source** des volumes de martelage : Nemeton ne
recalcule rien, et le chiffre affiche au bureau est celui que
l’operateur a vu sur le terrain.

- **Lecture** : volumes unitaires par tige (`volumeTigeM3`,
  `volumeHouppierM3`, `volumeTotalM3`, `surfaceTerriereM2`, `cubage`) et
  totaux nets par contexte, depuis le `.marsync` et depuis le CSV
  `FormatCsv;3`. Le format 2, sans volumes, reste accepte : il laisse
  les volumes de l’action inchanges.
- **Action** : les totaux du telephone font foi.
  - `quantite$volume_m3` recoit le bois fort tige et alimente la colonne
    Volume et le bilan.
  - `volume_total_m3`, `surface_terriere_m2` et `nb_tiges_non_cubees`
    s’ajoutent.
  - La fiche lit une copie separee, `volume_martele_m3`, pour ne jamais
    presenter une estimation de l’IA comme un volume martele.
- **Fiche Kanban** : « Martelage du 15/10/2027 · 4 tige(s) designee(s) ·
  dont 1 Biodiversite · 3,31 m3 bois fort ».
- **Synthese** : le volume total de l’action en badge, une colonne
  Volume (m3) par essence avec un total, et un avertissement quand des
  tiges n’ont pas pu etre cubees (EMERGE sans hauteur saisie).
- **Carte** : l’infobulle d’une tige donne son volume et la methode de
  cubage.

Le volume par essence et par classe suit **la regle d’annulation de
Marculus** (`VolumesMartelage.totaux()`) : une annulation retire la
**derniere** tige comptee de sa case, avec son volume, et non le volume
de sa propre saisie. Verifie sous Chrome headless sur une copie de «
Reconfort » : une annulation sur le hetre 40 retire 0,87 m3, et la
synthese totalise 3,31 m3, comme le telephone.

Tests : totaux du `.marsync` appliques a l’action, format 2 sans effet
sur le volume, regle d’annulation (la mutation est detectee), CSV
`FormatCsv;3`, fiche et synthese avec et sans volume.

## nemetonshiny 0.149.0 (2026-09-25)

#### Changed — retour Marculus : fiche Kanban, statut realise, synthese lisible

- **Le martelage fait passer l’action a « Realisee »** dans le Kanban :
  un contexte revenu avec au moins une tige designee (compte net \> 0)
  change de colonne, meme si le telephone l’a laisse en « Planifiee ».
  Un contexte sans tige garde le statut du telephone.
- **La fiche Kanban montre le martelage** sous le commentaire, par
  exemple « Martelage du 15/10/2027 · 10 tige(s) designee(s) · dont 1
  Biodiversite ». Le compte « Biodiversite » est celui des tiges de
  qualite `Biodiversite` (arbres-habitats, a cavites, bois mort sur
  pied), net des annulations. Il est garde dans l’action
  (`quantite$nb_tiges_biodiversite`) et expose par
  `actions_to_dataframe()`, comme `date_martelage`. La ligne n’apparait
  qu’apres un martelage : un nombre de tiges seul peut venir du plan IA.
- **La synthese ne deborde plus de la page** : elle prend la forme de la
  feuille de martelage, avec une ligne par essence, une colonne par
  classe et des totaux, au lieu d’une ligne par couple essence x classe
  (25 lignes pour une eclaircie). Elle defile a l’interieur de la
  fenetre (`modal-dialog-scrollable`), et le bouton « Fermer » reste
  visible. Le bilan de l’import s’affiche dans la fenetre : en toast, il
  recouvrait « Fermer ».

Verifie sous Chrome headless sur une copie de « Reconfort », dans une
fenetre de 900 px : la fenetre s’arrete a 839 px, aucun toast ne la
recouvre, et la fiche importee passe en « Realisee » avec sa ligne de
martelage.

#### Fixed — import Marculus : un fichier vide est dit vide

Deux televersements de CSV, le 2026-09-25, ont affiche « Fichier
illisible : ce n’est pas un export Marculus (.marsync ou sauvegarde
JSON) ». Les fichiers recus par l’app faisaient **0 octet** : le contenu
manquait des l’origine, par exemple a cause d’une copie depuis le
telephone interrompue ou d’une synchronisation pas terminee. Le format
n’etait donc pas en cause. Le message envoyait pourtant chercher de ce
cote, et ne citait meme pas le CSV.

- Un fichier vide recoit maintenant son propre message : « Fichier vide
  (0 octet), rien a importer : verifiez qu’il a bien ete copie depuis le
  telephone ».
- Le message « illisible » cite les trois formats acceptes : `.marsync`,
  sauvegarde JSON et CSV de contexte au format 2.
- Les messages donnent le **nom d’origine** du fichier, et non le nom
  temporaire que Shiny lui attribue (`0.csv`).

Un test couvre le cas du fichier vide.

## nemetonshiny 0.148.3 (2026-09-25)

#### Fixed — import CSV Marculus : la qualite du fix sous une seule forme

Marculus a livre le CSV `FormatCsv;2` dans sa **v0.48.0** (reponse
`briefs/traites/2026-09-25-reponse-marculus-csv-format-2.md`). Sa
colonne `QualiteFix` garde le **libelle** (« RTK fixe », « Estime »…),
alors que le `.marsync` porte le **nom** de l’enum (`RTK_FIXE`,
`ESTIME`…). Une meme tige pouvait donc revenir sous deux formes selon le
fichier importe. Les libelles du CSV sont maintenant ramenes au nom de
l’enum, selon la table de `FixGnss.kt`. Un test le verifie.

Le brief Marculus « l’export ecrit CIRCONFERENCE » (Marculus v0.49.0)
etait deja traite par la v0.148.2 : contextes en `DIAMETRE`, classes de
20 a 90 par pas de 5, verifies sur les 20 contextes de « Reconfort ». La
reponse est deposee dans
`briefs/vers-marculus/2026-09-25-reponse-export-mode-diametre.md`.

## nemetonshiny 0.148.2 (2026-09-25)

#### Changed — les contextes Marculus partent au diametre, 20 a 90 cm

L’export creait ses contextes de martelage en **circonference**, avec
des classes de 20 a 200 cm par pas de 5. Chaque chantier devait donc
etre corrige sur le telephone. Il reprend desormais les valeurs par
defaut d’un contexte cree dans Marculus (`CreationContexteScreen.kt`) :
**mesure au diametre, classes de 20 a 90 cm par pas de 5**. L’operateur
peut toujours les modifier sur le telephone. Un test fixe ces valeurs.

## nemetonshiny 0.148.1 (2026-09-25)

#### Changed — la feuille de martelage arrive en couleurs, celles de Marculus

Jusqu’ici, l’export vers Marculus envoyait toutes les essences en blanc
sur noir : sur le telephone, les colonnes de la feuille de martelage se
ressemblaient toutes. Chaque essence porte desormais sa couleur, tiree
du referentiel chromatique **BD Foret® V2**, celui dont Marculus derive
ses propres couleurs (`Referentiels.COULEURS_ESSENCES_DEFAUT`,
`docs/essences-bdforet-v2.html`).

- **Couleur par famille** : les chenes decidus en bleu, le hetre en
  indigo, le sapin en grenat, le douglas en brique, le pin sylvestre en
  orange, les autres feuillus en bleu-gris, etc. L’epicea prend le
  rouge-orange, comme dans Marculus, pour se distinguer du sapin, que la
  BD Foret regroupe avec lui.
- **Pas deux colonnes identiques** : deux essences d’une meme famille,
  comme le chene sessile et le chene pedoncule, ou le frene, l’erable et
  le charme (tous « autre feuillu »), recoivent des **nuances** de la
  couleur de famille, plus claires puis plus foncees. Elles restent donc
  reconnaissables, sans se confondre.
- **Texte lisible** : blanc ou noir, selon le meilleur contraste WCAG,
  avec au moins 4,5:1 sur les dix essences des profils de groupe.

Les couleurs sont encodees comme Marculus les stocke : entier ARGB
signe, comme le donne `Color.toArgb()`. Tests : couleurs du referentiel,
nuances distinctes, absence de doublon, format ARGB, contraste. Controle
sur l’export reel de « Reconfort ».

## nemetonshiny 0.148.0 (2026-09-25)

#### Added — « Importer de Marculus » accepte les CSV de contexte (FormatCsv;2)

Marculus ecrit desormais, dans son CSV de contexte, les cles qui lui
manquaient (commit `8848a67`, publie apres Marculus v0.47.0 ; brief
`briefs/vers-marculus/2026-09-25-csv-importable-nemeton.md`) :

- en-tete : `FormatCsv;2`, `ContexteId`, `Statut`, `DateMartelage`,
  `Modifie` ;
- journal : colonnes `Uuid`, `Parcelle` et `Modifie` en fin de ligne.

L’import les lit comme un `.marsync` :

- l’action est retrouvee par `ContexteId` ;
- les tiges sont unies par `Uuid`, donc un CSV et un `.marsync` du meme
  contexte ne se doublent pas ;
- le terrain fait foi pour le statut et la date ;
- les tiges nouvelles apparaissent sur la carte et dans la synthese.

La modale d’import accepte maintenant `.marsync`, `.json` et `.csv`. Un
CSV de l’ancien format, sans `FormatCsv`, donc sans identifiants, est
refuse. Un message dedie invite alors a le reexporter ou a partager le
`.marsync`, au lieu d’un « fichier illisible ».

Tests (fixtures conformes a `ExportCsv.kt`) : lecture complete, avec un
nom a `;` echappe, un horodatage avec ou sans fraction de seconde, un
point decimal et la parcelle ; application a l’action ; union CSV +
`.marsync` sans doublon ; format 1 signale a part ; date vide sans
effet.

## nemetonshiny 0.147.1 (2026-09-25)

#### Changed — bouton « Importer de Marculus »

Le bouton d’import du Plan d’actions s’appelle desormais « Importer de
Marculus » (en : « Import from Marculus »), au lieu de « Importer les
donnees Marculus ». Il fait ainsi pendant a « Telecharger vers Marculus
», juste au-dessus.

## nemetonshiny 0.147.0 (2026-09-25)

#### Added — importer le martelage Marculus dans le Plan d’actions

Un bouton « Importer les donnees Marculus » rejoint la barre laterale
droite du Plan d’actions, sous « Telecharger vers Marculus ». Il ferme
la boucle : les chantiers partent vers le telephone, et leur martelage
revient dans le plan.

- **Fichiers acceptes** : les `.marsync` partages depuis le telephone
  (un par contexte) et la sauvegarde complete, au meme format JSON.
  Plusieurs fichiers sont acceptes a la fois. Les tiges sont unies par
  `uuid`, comme sur le telephone : reimporter un partage ne double rien.
- **Appariement** : un contexte exporte par Nemeton porte l’`id` de son
  action. Un contexte cree a la main sur le telephone n’a pas d’action :
  il est compte et signale, pas applique.
- **Actions mises a jour, le terrain fait foi** : statut Kanban, date de
  martelage (`date_martelage`, reutilisee par l’export suivant), annee
  cible quand elle reste dans l’horizon du plan, et nombre de tiges
  martelees (`quantite$nb_tiges`). Ce nombre est net des annulations,
  selon la regle du telephone (PLUS - ANNULATION). Chaque changement
  passe par l’audit, qui garde l’ancienne valeur. Un reimport identique
  ne modifie rien.
- **Carte** : une couche « Tiges martelees » affiche les tiges
  geolocalisees, avec l’essence, la classe, la hauteur, la qualite et la
  date au clic. Les annulations, qui retirent un compte sans designer
  une tige, ne sont pas dessinees. Les tiges sont stockees dans le
  projet (`data/marculus_tiges.json`).
- **Synthese** : apres l’import, une modale donne pour chaque action le
  nombre de tiges par essence et par classe, comme la feuille de
  martelage du telephone.

Nouveau service `R/service_marculus_import.R`, 19 cles i18n. Tests : 23
pour le service (totaux nets, union par `uuid`, terrain qui fait foi,
audit, reimport neutre, date de l’annee en cours, fichier illisible,
date reprise a l’export) et 2 pour le module. Mutations detectees.
Parcours verifie sous Chrome headless sur une copie de « Reconfort » :
modale, televersement, import, synthese, couche de tiges sur la carte.

## nemetonshiny 0.146.2 (2026-09-24)

#### Fixed — l’ortho ne s’affichait pas dans Marculus

Le fond ortho arrivait bien dans les GeoPackages, mais Marculus ne
proposait jamais « Ortho » : le bouton de fond passait de Satellite a
OSM. Avec `TILING_SCHEME=GoogleMapsCompatible`, GDAL declare une matrice
de tuiles pour chaque zoom de 0 a 19, alors que les tuiles n’existent
qu’aux zooms 13 a 19. A la premiere ouverture, Marculus reprojette la
table (`TileReprojection.reproject()`, NGA geopackage 6.7.4) en
parcourant toutes les matrices. Sur une matrice vide,
`TileDao.getBoundingBox(zoom)` vaut `null`, puis `getTileGrid()` leve
une `NullPointerException`, que `ouvrirOrtho()` avale.

Reproduit sur PC avec la bibliotheque NGA de bureau (`geopackage-core`
6.6.7, la version de Marculus) sur un fond de « Reconfort » : meme
exception, meme pile d’appels. Sans les 13 matrices vides, la
reprojection reussit (106 tuiles, zooms 13 a 19).

- Les matrices vides sont retirees a la construction du fond
  (`.marculus_ortho_matrices_pleines()`, qui demande `RSQLite`). Sans
  `RSQLite`, le fond n’est pas expedie : une table illisible vaut moins
  que pas de fond du tout.
- Les fonds deja en cache (v0.146.0-0.146.1) sont repares a l’export par
  une seule requete SQL, sans rien retelecharger.
- Verifie sur les GeoPackages de « Reconfort » tels qu’ils partent vers
  le telephone : au moment de la release, 11 sur 20 avaient ete ouverts
  avec la bibliotheque NGA, tous avec succes. Les 9 derniers etaient
  encore en cours.

A savoir : la premiere ouverture d’un chantier reprojette encore ses
tuiles dans Marculus, meme si elles sont deja en Web Mercator. Sur PC,
cela prend 23 a 86 s selon le chantier ; ce sera plus long sur un
telephone. Un brief est adresse a Marculus pour sauter cette etape
inutile (`briefs/vers-marculus/2026-09-24-ortho-deja-web-mercator.md`).

## nemetonshiny 0.146.1 (2026-09-24)

#### Fixed — « Telecharger vers Marculus » ne telechargeait rien (v0.146.0)

Depuis la 0.146.0, le bouton visible prepare les fonds ortho puis clique
sur un `downloadButton` **masque**. Or Shiny suspend le rendu d’une
sortie invisible : ce lien restait `disabled`, sans `href`, et le clic
envoye par le serveur ne menait nulle part. Constate dans un harnais
sous Chrome headless (le vrai module, le vrai `custom.js`, le projet «
Reconfort ») : le lien Marculus avait un `href` vide, alors que ceux du
GeoPackage et du PDF, visibles, etaient rendus. La sortie est desormais
declaree `suspendWhenHidden = FALSE`. Verifie dans le meme harnais :
clic sur le bouton, puis clic automatique sur le lien, puis archive
telechargee (122 Mo).

#### Fixed — deux chantiers identiques s’ecrasaient dans le lot

Deux actions du meme type sur la meme UGF (« Reconfort » : deux
eclaircies sur trois UGF) donnaient le meme nom de contexte, donc le
meme fichier. Le second GeoPackage ecrasait le premier (20 contextes
pour 17 fichiers), et le telephone listait deux contextes
indiscernables. Les doublons prennent maintenant leur annee, par exemple
« … eclaircie (2027) », puis un rang, « (2030
[\#2](https://github.com/pobsteta/nemetonshiny/issues/2)) », quand
l’annee ne suffit pas. Resultat : 20 contextes, 20 GeoPackages, chacun
rattache a son fichier. Les noms uniques restent inchanges.

## nemetonshiny 0.146.0 (2026-09-24)

#### Added — fond ortho 20 cm dans chaque GeoPackage Marculus

Chaque chantier exporte vers Marculus emporte maintenant son **fond
orthophoto IGN 20 cm** (`HR.ORTHOIMAGERY.ORTHOPHOTOS`), sur les
parcelles de son UGF elargies de 50 m. Sur le telephone, la carte
propose alors **OSM -\> Satellite -\> Ortho** : Marculus n’offre « Ortho
» que si le GeoPackage contient une table de tuiles (`CarteScreen.kt`),
et il prend la premiere. Le fond est ecrit dans la grille Web Mercator
standard (`GoogleMapsCompatible`, zoom 19, soit ~20 cm a nos latitudes),
avec ses niveaux inferieurs jusqu’au zoom 13, pour qu’il reste visible
en dezoomant.

Un tel fond coute ~40 s par chantier : c’est trop pour un
`downloadHandler`, qui est synchrone. Le bouton « Telecharger vers
Marculus » prepare donc d’abord les fonds **manquants** dans une tache
de fond (`ExtendedTask`, toast de progression, bouton desactive), puis
declenche lui-meme le telechargement. Les fonds sont mis en cache par
UGF (`cache/layers/ortho_marculus/`), sous un nom qui porte l’empreinte
de l’emprise : une UGF redecoupee est reconstruite. Un fond qui echoue
(WMS injoignable) n’empeche pas l’export : ce chantier part sans ortho,
et un toast le signale.

Mesure sur « Reconfort » : **16 fonds prepares en 239 s** la premiere
fois (93 Mo de cache, tuiles WMS telechargees 4 par 4) ; l’export prend
ensuite **13 s** et produit 20 GeoPackages avec ortho, dans un zip de
111 Mo.

Nouveau service `R/service_marculus_ortho.R`, nouveau handler JS
`nemetonClickElement`, deux cles i18n. 25 tests pour le service (emprise
alignee sur la grille, cache, decoupage WMS, construction hors ligne,
echec sans fichier partiel, fond en cache non modifie) et 2 pour le
module. Les mutations sont detectees.

#### Fixed — la date de martelage exportee etait en l’an 1, 2, 3…

`annee_cible` est un **decalage** depuis l’annee en cours : le tableau
du Plan d’actions affiche `annee + annee_cible`. L’export Marculus en
faisait directement une annee civile, et les contextes arrivaient avec
une date de martelage au 1er janvier de l’an 1 a 13. Ils portent
maintenant l’annee reelle (2027 a 2046 sur « Reconfort »). Une valeur
qui est deja une annee civile (\>= 1000) est gardee telle quelle. Les
tests existants ne passaient que des annees civiles, ce qui masquait le
defaut : un test avec un vrai decalage est ajoute.

## nemetonshiny 0.145.0 (2026-09-24)

#### Fixed — « Telecharger vers Marculus » : 133 s -\> 9 s

Avec ses houppiers revenus, l’export de « Reconfort » (20 chantiers, 80
982 houppiers) prenait 133 s, pendant lesquelles la session Shiny
restait figee. Il prend maintenant **9,4 s**, pour un contenu identique
: les memes 63 887 houppiers repartis dans les memes GeoPackages, chacun
avec ses trois couches (`parcelle`, `desserte`, `houppier`). Trois
causes, mesurees :

1.  **Le decoupage des houppiers par chantier : 81 s, soit 96 % du
    profil R.** Pour chacun des 20 chantiers, `st_intersects()` testait
    les 80 982 houppiers en WGS84, donc via s2, qui reconstruisait une
    geometrie spherique pour chaque houppier a chaque appel. Les
    houppiers sont maintenant projetes en Lambert-93 **une fois**, puis
    testes contre toutes les emprises en **un seul** `st_intersects()`
    GEOS plan, l’index portant sur les 20 emprises : **2,3 s**. Nouveau
    helper `.marculus_houppiers_par_zone()` ;
    `marculus_write_action_gpkg()` recoit les houppiers deja filtres
    (`houppiers_filtres = TRUE`).
2.  **Les ecritures GeoPackage : 31,2 s d’horloge pour 2,7 s de CPU.**
    SQLite forcait une ecriture disque a chaque transaction. Ces
    GeoPackages sont temporaires (zippes puis effaces) :
    `OGR_SQLITE_SYNCHRONOUS = OFF`, passe par appel via `config_options`
    sans toucher a l’environnement de la session, ramene les ecritures a
    **1,4 s**.
3.  **`zip -9` : 6,5 s**, contre 1,7 s en `-6` (le niveau par defaut),
    pour une archive plus lourde de 0,7 % seulement (19,3 Mo).

Tests : repartition entre plusieurs chantiers (houppier a cheval garde
entier, chantier vide, CRS conserve), absence de refiltrage d’un
GeoPackage deja filtre, et options d’ecriture. Mutations detectees.

## nemetonshiny 0.144.2 (2026-09-23)

#### Changed — montee vers `nemeton` 0.199.2 : houppiers et RECONFORT

Plancher `Imports: nemeton (>= 0.199.2)`. Ce cycle consomme les reponses
du cœur aux deux briefs du jour
(`briefs/vers-nemetonshiny/2026-09-23-consolide-nemeton-0.199.2.md`).

**Houppiers : le contournement de la 0.144.1 est retire.** Le cœur a
trouve la cause : sous un plan `future` a 2 workers ou plus, celui de
l’app, lidR convertissait le CHM en
[`raster::raster()`](https://rdrr.io/pkg/raster/man/raster.html), et son
CRS PROJ4 ne valait plus EPSG:2154 pour `sf`. Le processus `callr`
reussissait parce qu’il demarrait en plan sequentiel. Le cœur 0.199.2
passe desormais une copie `stars` a lidR. L’app appelle donc de nouveau
`segment_houppiers(chm, aoi = emprise)`, dans le processus. Le processus
neuf et le filtrage d’emprise applicatif sont retires ; le cœur garde
entiers les houppiers qui touchent l’emprise (`emprise = "intersecte"`).
La reparation de l’emprise (`st_make_valid()` en 2154) est conservee.

Mesure sur « Reconfort », apres `load_project()` et sous
`plan(multisession, workers = 4)` : **80 982 houppiers en 54 s**, contre
185 s avec le contournement, qui segmentait toute la mosaique.

**RECONFORT : la couche de probabilite devient P(atteinte).** Le cœur
0.199.0 la decrit comme P(deperissant) + P(tres deperissant), sur
0-1000, « haut = mauvais », dans un fichier a une bande. Le libelle
devient « Probabilite d’atteinte » / « Probability of dieback », et
l’infobulle le decrit (elle parlait de « confiance de la classification
»). Les deux avis `[minmax] min and max values not available` ne
s’affichent plus a l’ouverture d’un projet.

A savoir : les runs RECONFORT existants ont ete produits avec des
probabilites ecretees a 255 (defaut iota2
[\#12](https://github.com/pobsteta/nemetonshiny/issues/12), corrige cote
cœur). Leur score continu est compresse, par exemple 24-58 au lieu de
1-100 sur « Reconfort », et leur P(atteinte) plafonne a 510. Le cœur le
signale une fois par session dans la console. Il faut relancer RECONFORT
sur ces projets : Fordead z5, Reconfort z9, Couchey z49 et Aumur z53.

## nemetonshiny 0.144.1 (2026-09-23)

#### Fixed — l’export Marculus repart avec sa couche de houppiers

Depuis fin aout, aucun projet ne produisait plus de houppiers au calcul
des indicateurs, et « Telecharger vers Marculus » partait sans couche
`houppier`. Chaque `compute_child.log` portait « Segmentation des
houppiers : st_crs(x) == st_crs(y) n’est pas TRUE ». Le cache de «
Fordead » datait du 26 aout ; « Reconfort » n’en avait jamais eu.

Deux causes se cumulaient.

1.  **L’emprise tombait a `NULL` sans rien signaler.** Un contour de
    parcelle qui se recoupe faisait echouer l’union en WGS84 (s2 : «
    Edge 0 crosses edge 3 »), et `.marculus_aoi()` avalait l’erreur. Le
    contour est maintenant repare (`st_make_valid()`) en Lambert-93
    avant l’union, et un echec produit un avertissement au lieu d’un
    `NULL` muet.
2.  **Le cœur echoue selon l’etat du processus.** Avec `nemeton`
    0.198.0, `segment_houppiers()` fait echouer lidR (`dalponte2016()`
    -\> `st_crop()`) des que le CHM est recadre. Il echoue meme sans
    emprise des que `load_project()` a tourne dans le meme processus, ce
    qui est toujours le cas au calcul. Dans un processus neuf et sans
    emprise, il reussit (mesure 5 fois). L’app appelle donc le cœur
    **dans un processus R neuf**
    ([`callr::r()`](https://callr.r-lib.org/reference/r.html), le CHM
    transmis par son chemin), sans emprise. Elle garde ensuite les
    houppiers qui **touchent** l’emprise, entiers, sans les decouper.
    Brief au cœur :
    `briefs/vers-nemeton/2026-09-23-houppiers-aoi-etat.md`.

Mesure sur « Reconfort » (25 dalles LiDAR HD a 0,5 m) : 280 218
houppiers segmentes en 185 s, 85 300 gardes dans l’emprise. Les 11
GeoPackages du lot portent desormais `parcelle` + `houppier`, par
exemple 7 321 houppiers pour la parcelle 1116.

**Pour en profiter**, il faut recalculer les indicateurs du projet : les
houppiers sont precalcules a ce moment-la, pas au telechargement.

Hors correctif, deux points s’expliquent par la conception : le fond
orthophoto n’est **jamais** exporte (Marculus prendrait une table de
tuiles pour son fond hors ligne, et les orthos du projet pesent des
gigaoctets), et la couche `parcelle` de chaque GeoPackage contient les
parcelles cadastrales **de l’UGF du chantier**, pas le parcellaire
entier du projet.

Tests : l’emprise d’un contour croise, l’appel sans emprise suivi de la
selection (houppier a cheval garde entier), et l’aiguillage entre
processus neuf (CHM sur disque) et processus courant (CHM en memoire).
Les mutations sont detectees.

#### Added — supprimer les actions selectionnees du Plan d’actions

Jusqu’ici, aucune action ne pouvait etre supprimee depuis l’app. Un
bouton « Supprimer la selection » apparait desormais dans la barre
laterale droite du Plan d’actions, sous « Ajouter une action ». Il
supprime les lignes selectionnees dans le tableau des actions. La
selection peut aussi venir d’un clic sur une UGF de la carte, qui
selectionne ses actions.

- Une modale de confirmation liste les actions visees : UGF, type,
  annee, avec au plus dix lignes suivies de « … et N autre(s) ». La
  suppression ne se fait qu’au clic sur le bouton rouge « Supprimer ».
- Les identifiants sont figes a l’ouverture de la modale. Un clic sur la
  carte pendant qu’elle est affichee ne change donc pas ce qui sera
  supprime.
- Chaque action supprimee laisse sa propre entree `delete` dans l’audit
  du plan, via le nouveau helper `delete_actions_from_plan()`. Celui-ci
  ignore les identifiants deja absents au lieu d’interrompre le lot.
- La garde de lecture seule (role ou verrou du projet) s’applique a
  l’ouverture de la modale ET au moment de la confirmation.
- Apres suppression, la selection est videe, dans le tableau comme en
  surbrillance sur la carte.

Couleurs conformes a la charte : `btn-outline-danger` dans la barre
laterale (action auxiliaire de prudence), `btn-danger` pour la
confirmation. Sept nouvelles cles i18n `action_plan_delete_*`. Cinq
tests : deux pour le service, trois pour le module (position et classe
du bouton, suppression effective, absence de selection et lecture
seule). Les deux mutations (garde retiree, suppression sans effet) sont
detectees.

## nemetonshiny 0.144.0 (2026-09-23)

#### Fixed — la note S4 `dbDataType` ne s’affiche plus a la sauvegarde en base

A la premiere sauvegarde d’un projet dans PostGIS, la console affichait
: « Note : methode avec la signature ‘DBIObject#sf’ choisie pour la
fonction ‘dbDataType’, signature cible ‘PqConnection#sf’ ». Ce n’est pas
une erreur : `sf` et `RPostgres` definissent tous deux cette methode, et
R signale une fois par session laquelle il retient. Le choix est le bon
(celui de `sf`, qui type la geometrie). Le
[`sf::st_write()`](https://r-spatial.github.io/sf/reference/st_write.html)
de `db_save_parcels()` est desormais entoure de
[`suppressMessages()`](https://rdrr.io/r/base/message.html), puisque
`quiet = TRUE` ne couvre pas un message du dispatch S4. Un test simule
la note ; sans le correctif, il echoue.

Les deux « Avis : \[minmax\] min and max values not available » qui
l’accompagnaient viennent du cœur, et un brief lui est adresse
(`briefs/vers-nemeton/2026-09-23-reconfort-include-range-inerte.md`).
Avec `include_range = TRUE`, `reconfort_cache_manifest()` appelle
[`terra::minmax()`](https://rspatial.github.io/terra/reference/minmax.html)
sans `compute = TRUE` sur des GeoTIFF iota2 qui ne stockent pas leurs
statistiques. Le calcul renvoie `NaN` et le manifeste garde les bornes
statiques. Sur `ltcp` zone 9, le score est donc affiche sur 1-100 au
lieu de sa plage reelle 24-58. Rien a changer cote app : elle passe deja
`include_range = TRUE`.

## nemetonshiny 0.143.31 (2026-09-23)

#### Changed — la « Carte FAST » garde son stack d’indice sur disque (cœur 0.198.0)

Suite de la 0.143.29 : l’app ne reconstruisait plus le stack en revenant
sur l’onglet, mais le payait encore a chaque nouvelle session et a
chaque changement d’indice, y compris pour revenir a un indice deja
affiche. Le cœur 0.198.0 met ce stack en cache (reponse au brief du
2026-09-23). La Carte FAST appelle maintenant
`build_index_stack(..., cache_result = TRUE)`. Le cache se trouve dans
`<projet>/cache/layers/index_stack`, emplacement par defaut du cœur, et
compte au plus 8 stacks d’environ 230 Mo chacun.

Mesure sur `armn` (327 scenes, NDVI, cache ecrit dans un repertoire
temporaire) : **39,5 s** au premier appel (calcul + ecriture, cache
disque froid), **0,22 s** au second, avec un resultat identique (noms,
dates, attribut `index`, valeurs).

`parallel` reste a `FALSE`, sur recommandation du cœur : sans plan
multisession permanent, furrr tourne en sequentiel et n’ajoute que le
cout de `wrap`/`unwrap`.

Les masques FAST sont desormais nommes par leur contenu, cote cœur :
deux calculs differents ne peuvent plus ecraser le meme fichier, et un
calcul identique reutilise le fichier existant. Le commentaire de
`.compute_fast_mask()` est mis a jour en consequence. L’app ne lisait
aucun nom de masque ; rien d’autre ne change.

Plancher `Imports: nemeton (>= 0.198.0)`. Deux tests : le contrat de
signature du cœur, et l’appel avec `cache_result = TRUE` sans `parallel`
(echoue si l’argument est retire).

#### Fixed — le job CI `coverage` echouait sur deux des gardes de la 0.143.30

`coverage` ne demarre que si `R-CMD-check` passe ; il etait donc saute
depuis le 14 septembre. Reveille par la 0.143.30, il echouait sur
`test-app_ui` et `test-service_python`. Leur garde testait l’existence
du dossier `../../R`. Sous covr, ce dossier existe, mais c’est celui du
paquet installe : il ne contient que `nemetonshiny.rdb`, aucun `.R`. Les
deux tests comptaient alors zero fichier et echouaient. Ils sont
maintenant sautes quand aucune source `.R` n’est trouvee. Verifie dans
trois situations : sources presentes (566 reussites), dossier absent et
dossier installe (0 echec, tests sautes).

## nemetonshiny 0.143.30 (2026-09-23)

#### Fixed — `R-CMD-check` reste rouge : cinq tests lisaient `R/` sans garde

La 0.143.29 a remis le job `tests` au vert, mais `R-CMD-check` echoue
toujours, et ce depuis le 14 septembre (`0fc7a5e1`), pas depuis le
plancher cœur 0.197.0 comme l’affirmait l’entree precedente. Les echecs
`normalize_indicator` s’y ajoutaient seulement.

La cause restante : cinq tests lisent les sources `R/*.R`
(`test-mod_ug`, `test-service_pipeline`, `test-service_tour`,
`test-app_ui`, `test-service_python`). Sous `R CMD check`, les tests
tournent contre le paquet installe, et ce repertoire n’existe pas. Ils
prennent maintenant la garde deja utilisee ailleurs dans le repo
(`skip_if_not(file.exists(...), "sources R absentes")`). Verifie dans
les deux cas : 566 reussites avec les sources, 0 echec et les cinq tests
sautes sans elles.

Deux caracteres non-ASCII hors commentaire (`R/mod_home.R`,
`R/mod_pipeline.R`) passent en `\uXXXX`, ce qui leve l’avertissement
correspondant du check. L’avertissement sur `lidR` et `opencanopy`,
appeles sans etre declares dans DESCRIPTION, reste ouvert.

## nemetonshiny 0.143.29 (2026-09-23)

#### Fixed — la Carte des actions n’etait pas cadree sur le projet

Apres un changement de projet, arriver sur « Plan d’actions » montrait
le monde entier, les UGF reduites a un point. Meme mecanisme que la
carte cadastrale (0.143.25). Le changement de projet se fait depuis un
autre onglet : la carte est alors masquee (`display: none`), donc ses
dimensions sont nulles. Le `fitBounds` qu’elle recevait y cadrait le
monde. La signature de bbox etait pourtant enregistree, si bien que rien
ne recadrait au retour.

Quand la carte est masquee, le cadrage est desormais **differe** au lieu
d’etre perdu. A l’arrivee sur l’onglet principal ET sur le sous-onglet «
Carte + Tableau », la carte recupere ses dimensions (`invalidateSize`),
puis le cadrage en attente s’applique. S’il n’y a aucun cadrage en
attente, la vue choisie par l’utilisateur est conservee.

Trois tests (dont deux `testServer`), verifies par mutation.

#### Fixed — la CI `R-CMD-check` etait rouge depuis le plancher cœur 0.197.0

Sept tests de `normalize_indicator` verifiaient encore les anciennes
bornes d’E1 (0,3) et d’E2 (0,75). Le cœur v0.197.0 les a alignees sur
1,32 (spec 048 §11), et le plancher `nemeton (>= 0.197.0)` date de
0.143.25 : les releases 0.143.25 a 0.143.28 sont donc parties avec un
`R-CMD-check` rouge (`release.yml` n’en depend pas). Tests mis a jour,
aucun code touche.

#### Fixed — revenir sur « Suivi sanitaire » ne relance plus les calculs

Chaque arrivee sur l’onglet relancait les deux calculs du Suivi, meme
quand rien n’avait change depuis la visite precedente : le toast «
calcul en cours », puis une interface figee. La cause est la meme dans
les deux modules. L’onglet actif fait partie des dependances de leur
observateur (c’est le garde qui evite de calculer depuis l’Accueil),
mais rien ne verifiait si les entrees avaient bouge.

Mesure sur le projet `armn` (327 scenes Sentinel-2, cache chaud) :

- **Carte FAST** : `build_index_stack()` reconstruisait le stack a
  chaque entree, **~9 s** bloquantes (8,75 / 9,20 / 9,37 s). Rien ne le
  met en cache.
- **Alertes FAST** : `compute_fast_alert_mask()` prenait **~0,12 s**,
  mais il reecrivait un masque, relancait le toast et repeignait la
  carte.

Chaque module garde maintenant la signature des entrees de son dernier
calcul reussi : projet, zone, dates, seuils, indice, mode, parametres de
tendance et rafraichissement pour les alertes ; cache, scenes et indice
pour la carte. Revenir sur l’onglet avec la meme signature ne declenche
plus rien. Un echec n’est pas memorise : le calcul est retente a
l’entree suivante. Tout changement d’entree recalcule comme avant, et le
calcul reste differe tant que l’onglet n’est pas ouvert.

Le commentaire de `.compute_fast_mask()` est corrige au passage : il
affirmait que le resultat etait reutilise sans recalcul. C’est faux pour
le masque 0-4, que le cœur reclasse et reecrit a chaque appel ; seul le
raster continu intermediaire est en cache.

Quatre tests (`testServer`) couvrent l’aller-retour d’onglet sans
recalcul, le recalcul sur changement d’indice, et la nouvelle tentative
apres un echec. Sans le correctif, ils echouent.

## nemetonshiny 0.143.28 (2026-09-19)

#### Fixed — le tremblement de l’etape « Plan d’action »

Derniere piece du tour guide, et la plus instructive : une boucle de
retroaction entre driver.js et bslib, mesuree dans l’app reelle.

La sidebar du Plan d’actions fait **793 px de haut dans une fenetre de
900**. driver.js pose son popover A COTE de l’element cadre ; face a un
element presque aussi haut que la fenetre, il n’a plus la place et le
sort de l’ecran (`top = -24`). La page se met alors a osciller entre
**avec** et **sans** barre de defilement — mesure :
`innerWidth - clientWidth` alterne 0 / 15 px, ~25 fois en 3,5 s. Chaque
bascule reveille le `ResizeObserver` de bslib, qui redispatche un
`resize`, que driver.js ecoute pour se recadrer. La boucle s’entretient
seule : **326 evenements en 6,4 s**, le cadre oscillant de 1 a 2 px et
le popover de 15 px. C’est exactement le tremblement signale, et il ne
touchait QUE cette etape (mesure comparative : 0 evenement sur toutes
les autres ancres).

L’etape est desormais ancree sur la carte « Tableau des actions »
(322x641) et non sur la sidebar qui la contient, avec
`position = "left"` : le popover se cale a gauche de la carte au lieu
d’etre pousse hors champ. Meme mesure apres correctif : **0 evenement**,
geometrie strictement stable, popover entierement visible. Sur le tour
complet, le compteur global tombe de ~130 a 60.

Regle a retenir, consignee dans `service_tour.R` : **une ancre de tour
ne doit pas remplir la fenetre**. `action_table_card()` gagne un
parametre `card_id` optionnel pour permettre d’ancrer la carte entiere —
en-tete compris, donc au-dessus du voile.

## nemetonshiny 0.143.27 (2026-09-19)

#### Fixed — le tour guide entrait dans des onglets que l’app lui interdit

Suite du correctif 0.143.26. Une fois le tour reste vivant, deux etapes
sur onze restaient muettes, et l’onglet vise s’affichait avant de sauter
en arriere — « ca tremble puis ca reste bloque ». Les deux symptomes ont
la meme racine, mesuree dans l’app reelle pilotee en Chrome sans tete.

**L’app interdit Synthese et les familles tant que le projet n’est pas
`completed`** : `app_server` renvoie alors la navigation sur l’Accueil.
Le tour auto-demarre precisement dans cet etat (visiteur sans projet) et
proposait malgre tout ces deux etapes. Il declenchait donc son propre
renvoi : l’onglet s’affiche, l’aller-retour serveur le ramene sur
l’Accueil, et le cadre saute. Le predicat de restriction vit desormais
dans `service_tour.R` (`.tab_requires_completed_project`) et sert **aux
deux** cotes — la garde de navigation ET le filtre des etapes — de sorte
que les deux listes ne peuvent plus diverger. Sans projet termine, le
tour couvre l’Accueil, le Plan d’action, le Terrain et le Suivi ; les
deux etapes reviennent des que le projet est calcule.

**Une ancre de tour doit etre STATIQUE.** Present dans le DOM ne suffit
pas : un `uiOutput` porte par un onglet jusque-la masque est SUSPENDU
par Shiny — il ne rend rien avant un aller-retour serveur. Il mesure
donc 0 de haut a l’instant ou driver.js cadre l’etape, `canHighlight()`
est faux, et driver saute l’etape **en silence** : le popover reste sur
l’etape precedente, ce que l’utilisateur lit comme un tour bloque.
Mesure a l’instant du cadrage : `synthesis-project_summary` = 447x0 et
`famille_carbone-maps_row` = 1408x0, la ou une carte ou une sidebar
statique donne sa vraie geometrie. Les deux ancres deviennent donc
`synthesis-summary_card` (la carte « Synthese du projet ») et
`famille_carbone-family_header` (l’en-tete de famille). Un test
verrouille la regle pour toutes les ancres : aucune ne doit etre un
conteneur `shiny-html-output`.

Verification, meme scenario qu’avant/apres dans l’app reelle : 9 etapes,
`isActivated` vrai de bout en bout, chaque cadre colle a son ancre
(stage = element + 10 px), plus aucun retour d’onglet, et fin de tour
propre (voile et cadre retires, popover masque).

## nemetonshiny 0.143.26 (2026-09-19)

#### Fixed — le tour guide mourait a la deuxieme etape

Deux defauts distincts, tous deux visibles des l’ouverture du tour.

**1. Plus rien n’etait cliquable apres « Suivant ».** driver.js
(embarque dans cicerone) ecoute les clics sur `window` : des qu’un
element est mis en avant, tout clic hors du popover et hors de cet
element ferme le tour (`allowClose` vaut TRUE). Or la bascule d’onglet
du tour passe par un clic synthetique sur le lien de nav, emis
**pendant** `on_highlight_started` — donc alors que l’etape precedente
est encore l’element courant. driver appelait `reset()`, puis la suite
de `highlight()` reaffichait quand meme popover et cadre : l’etape 2
s’affichait, mais `isActivated` etait repasse a FALSE et ni « Suivant »,
ni « Fermer », ni les fleches du clavier ne repondaient plus. La
premiere etape y echappait seulement parce qu’aucun element n’etait
encore mis en avant. Le clic est desormais etouffe au niveau de
`document`, **apres** le handler delegue de Bootstrap : l’onglet bascule
normalement, l’evenement n’atteint jamais driver.js. Mesure dans Chrome
: `isActivated` reste TRUE a l’etape 2, l’onglet bascule, et la
re-mesure `resize` (qui exige `isActivated`) redevient effective.

**2. Le titre « Rechercher une commune… » restait sous le voile.**
L’etape etait ancree sur `home-search_collapse`, le corps repliable
**seul** : l’en-tete de la carte ne faisait pas partie de l’element mis
en avant et restait donc assombri. L’ancre est desormais
`home-search_card`, la carte entiere.

## nemetonshiny 0.143.25 (2026-09-18)

#### Changed — trois echelles changent cote cœur : L1, T1, E1/E2 (spec 048)

Implemente le brief `2026-09-18-l1-sens-inverse.md`. Plancher
`Imports: nemeton (>= 0.197.0)`.

Le brief est clair sur le perimetre app : **aucune logique metier a
ecrire**. Une chose a faire, une a ne surtout pas faire, une a dire.

**A faire — invalider.** `INDICATOR_SENSE_VERSION` passe de 2 a 3. Un
`indicators.parquet` calcule avant reste parfaitement LISIBLE : memes
colonnes, memes types, aucune erreur au chargement.
`compute_all_indicators()` le relirait donc, constaterait le travail
fait, et sauterait le recalcul en propageant des `famille_paysage`,
`famille_temporelle` et `famille_energie` faux. L’invalidation unique se
declenche a la premiere ouverture apres la montee de version.

**A ne pas faire — reinverser.** Le cœur rend deja L1 dans le bon sens ;
une inversion cote app annulerait la correction **en silence**. Verifie
: l’app n’inverse rien, et un test le gele — il balaie tout `R/` a la
recherche d’un `100 - <indicateur>` sur L1, T1, E1, E2 ou la famille
Paysage. Le piege est reel : les slugs de la famille L sont **croises**
(spec 045), et inverser `indicateur_l1_sylvosphere` retournerait le
**morcellement** sur les jeux non migres.

**A dire — et c’est ce qui manquait vraiment.** L’utilisateur voyait son
projet repasser en brouillon sans explication : le seul signal etait un
`cli` dans la console, que personne ne lit depuis l’interface.
`load_project()` porte desormais `indicators_invalidated` sur le SEUL
chargement qui vient de jeter le parquet perime, et un bandeau nomme les
trois familles qui changent en avertissant qu’une comparaison avec les
scores precedents n’aurait pas de sens.

Ce que l’utilisateur va constater : **Paysage baisse** sur les parcelles
morcelees ou bordees de bati ; **Ancienneté cesse d’etre saturee** (tout
ce qui depassait 100 ans valait 100, desormais 150 ans -\> 75) ;
**Energie baisse** sur les peuplements ordinaires et s’aligne sur P1 —
E1, E2 et P1 doivent afficher la meme valeur sur une parcelle donnee.
`N3`, `famille_naturalite`, `L2` et `L3` sont inchanges ; si `N3` bouge,
c’est qu’une double inversion s’est glissee quelque part.

#### Fixed — les puces du message d’invalidation etaient concatenees

`cli_alert_warning()` concatene un vecteur au lieu d’en rendre les
puces. Seul `cli_warn()` rend les `i =` sur des lignes distinctes.

#### Fixed — la carte cadastrale ne se recadrait plus au retour d’onglet

Basculer sur « Carte UGF » puis revenir sur « Carte cadastrale »
laissait la carte decentree du projet.

`navset_card_tab` masque les panneaux en `display: none` : la carte
leaflet y a des dimensions **nulles**. Tout ce qui lui arrive pendant ce
temps — proxy, polygones, recadrage — s’applique a un conteneur de
taille zero, et au retour la vue reste fausse. La carte UGF traitait
deja son cas (`mod_ug.R:929`) ; la carte cadastrale, non :
**`input$main_tabs` n’etait observe nulle part**.

`mod_map_server()` prend desormais un `active_tab` (defaut `NULL`, les
appelants existants sont preserves) et, au retour sur l’onglet, redonne
ses dimensions a la carte **puis la recadre**. Les deux comptent :
`invalidateSize()` seul restaure la taille, pas la vue.

Le cadrage vise les **parcelles du projet** d’abord, la commune a
defaut, et ne fait rien s’il n’y a ni l’une ni l’autre — un `sf` vide
compte comme absent. Cette decision sort en helper pur
`.map_bbox_recadrage()` : l’observateur vit derriere un
[`later::later()`](https://later.r-lib.org/reference/later.html) et un
proxy leaflet, la decision se teste sans rien de tout cela.

Tests : 3 cas, verifies par mutation. Trois mocks de `mod_map_server`
dans `test-05mod_home.R` ont suivi la signature — un mock qui ment sur
le contrat qu’il imite ne protege rien.

#### Fixed — le tour guide cadrait a cote, surtout a la premiere ouverture

Deux causes, toutes deux des mesures prises trop tot.

**A chaque changement d’onglet.** `.tour_switch_tab_js()` cliquait le
lien de nav et laissait driver.js cadrer dans la foulee. Or cliquer
ACTIVE l’onglet, il ne le MESURE pas : un `.tab-pane` masque est en
`display: none`, ses elements ont des dimensions **nulles** jusqu’a ce
que le navigateur l’ait pose, et Bootstrap 5 ajoute une transition
`.fade` par-dessus. Le cadre visait donc une geometrie qui n’existait
pas encore — sur la plupart des etapes.

On attend desormais `shown.bs.tab`, emis par Bootstrap **apres** la
transition, puis on force une re-mesure via un evenement `resize` :
driver.js l’ecoute deja (`bind()` -\> `onResize()` -\> `refresh()`) et
ne re-mesure que si un tour est actif. Aucun interne de cicerone n’est
touche, donc rien a reprendre si le paquet evolue.

**A la premiere ouverture.** Le demarrage reposait sur un
`setTimeout(500)` aveugle apres `collapse('show')` — lui-meme **anime**.
La page se reorganisait sous le tour pendant qu’il se cadrait, et c’est
la premiere ouverture qui souffrait le plus, quand rien n’est en cache
et que tout arrive ensemble. Le declenchement est desormais pilote par
`shown.bs.collapse` sur les deux sections.

Les deux correctifs portent un **repli temporise**, et ce n’est pas de
la prudence decorative : une section (ou un onglet) **deja ouverte
n’emet aucun evenement**, et l’attente ne se resoudrait jamais — le tour
ne demarrerait plus du tout. Une garde d’idempotence evite que repli et
evenement declenchent la re-mesure deux fois.

Tests : 3 cas, verifies par mutation. La premiere version de l’assertion
etait **vacante** — elle cherchait la chaine « shown.bs.tab », qui
figure aussi dans le `removeEventListener`, et passait donc en retirant
l’ecoute. Elle vise maintenant `addEventListener('shown.bs.tab'`.

## nemetonshiny 0.143.24 (2026-09-18)

#### Added — le verdict « CHM suspect » du cœur est enfin lu

`nemeton` (\>= 0.191.1) estampille `attr(x, "chm_suspect")` sur la
sortie de `segment_houppiers()` : « ce modele de hauteur est
vraisemblablement une prediction ratee se faisant passer pour une coupe
rase ». Il le disait **dans le vide** — `grep chm_suspect R/` ne rendait
rien.

- Le verdict est **capture avant le sous-ensemble `sf`**, qui detruisait
  les attributs, puis persiste dans les metadonnees du projet.
- **Le cas VIDE le porte aussi** : zero houppier + CHM suspect est
  precisement la combinaison qui doit remonter, et c’etait celle qui
  disparaissait dans un `NULL` muet.
- **Un verdict negatif est ecrit comme un positif** : sans cela, un
  projet anciennement suspect garderait son bandeau apres correction du
  CHM.
- Un bandeau d’avertissement s’affiche dans la Synthese, nommant
  l’indicateur fausse (P1, volume bois) et la hauteur maximale du
  modele.
- L’ecriture est best-effort : un calcul d’indicateurs ne meurt pas
  parce que son verdict n’a pas pu s’ecrire.

**Portee reelle, et elle est plus etroite que prevu** : le garde-fou ne
mord que sur un projet **sans couverture LiDAR**. Avec du LiDAR,
`resolve_project_chm(validate = .chm_exploitable)` a deja ecarte l’ortho
plate en amont — c’est pour cette raison que le projet « Fordead » est
en `chm_source: lidar_hd` et n’affiche aucun faux zero. Sans repli
possible, en revanche, l’app montrait un volume nul comme s’il
s’agissait d’une mesure, et rien ne distinguait « il n’y a pas d’arbres
» de « le modele n’en a pas vu ».

#### Added — `R/service_python.R` : un registre, un runner, une regle

Quatre stacks Python cohabitent dans l’app (opencanopy, FORDEAD,
RECONFORT, rvt-py) et `reticulate` lie un interpreteur **une fois par
processus**, sans jamais le relier. Aucun reglage global ne peut les
servir tous, parce que leurs exigences se **contredisent** : opencanopy
veut `RETICULATE_PYTHON` epinglee sur son env conda, FORDEAD la veut
**absente** — le coeur le documente
(`nemeton/R/fordead_python.R:336-343`), une variable definie « ecrase
silencieusement `use_python()` / `use_virtualenv()` meme avec
`required = TRUE` ».

La seule reponse qui les concilie est architecturale, et l’app la
pratiquait deja sans la nommer : **un moteur = un processus,
interpreteur epingle a la creation**. Elle est desormais ecrite,
outillee et testee.

- **`engine_python(moteur)`** — registre `.PYTHON_ENGINES` moteur -\>
  interpreteur, en remplacement de `.resolve_opencanopy_python()` qui ne
  savait resoudre qu’Open-Canopy. Ordre : option explicite, variable
  d’env, env conda, balayage des racines d’installation. Rend `NA` sur
  un moteur inconnu **sans lever** : un moteur absent est un mode
  degrade, pas un crash.
- **`run_with_python(moteur, func, args, on_line)`** — la forme
  generique du sous-processus `callr` que le chemin CHM pratiquait
  depuis la spec 005. `R_ENVIRON_USER = ""` n’y est pas decoratif : sans
  lui, une `RETICULATE_PYTHON` restee dans le `.Renviron` de
  l’utilisateur ecraserait l’epinglage qu’on vient de poser, et l’enfant
  lierait le mauvais interpreteur **en annoncant le bon**.
- **Un test gele l’etat connu** : toute NOUVELLE liaison `reticulate` en
  processus fait echouer `test-service_python.R`, en nommant le fichier
  fautif. Seul `service_rvt.R` est sur la liste, avec la raison ecrite
  (il tourne dans un worker `future` ou aucun autre moteur Python ne
  tourne).

`.run_opencanopy_chm()` passe par le runner generique. Son repli **en
processus** ne s’emprunte plus que si l’isolation n’a pas pu avoir lieu
du tout (env introuvable, `callr` absent) — pas si le pipeline lui-meme
a echoue, auquel cas le rejouer en session echouerait pareil en abimant
la session au passage.

Les trois tests de resolution migrent vers `engine_python()` : le
contrat a change de nom et de place, il n’a pas disparu.

#### Note — d’ou vient ce chantier

D’un echec en direct : un script lance depuis cette session s’est heurte
a `reticulate is already bound to a different Python` (un env **uv
ephemere**, que `reticulate` s’attribue quand rien n’est configure).
C’est tres probablement aussi l’explication du «
`ModuleNotFoundError: No module named 'torch'` non reproductible » que
le brief `opencanopy` du 2026-08-27 signalait au §6 sans pouvoir
l’expliquer : ce n’est pas un etat de session mysterieux, c’est
`reticulate` qui gagne la course a la liaison.

## nemetonshiny 0.143.23 (2026-09-17)

#### Changed — RECONFORT s’arrete vraiment : la garde de version tombe

`nemeton` **v0.196.0 est publiee** (tag du 2026-09-14 15:14 ; `pak`
resout bien `@*release` vers elle). Les deux gestes annonces en 0.143.21
sont faits :

- la garde [`formals()`](https://rdrr.io/r/base/formals.html) qui
  n’envoyait `cancel_path` que si le coeur installe l’acceptait
  **disparait**, avec son commentaire. L’argument est passe directement,
  comme pour FAST et FORDEAD ;
- le plancher passe a `Imports: nemeton (>= 0.196.0)`.

Ce que ca change a l’usage : jusqu’ici l’argument etait **omis en
silence** sur un poste en 0.195.0 — le bouton « Arreter » de RECONFORT
ecrivait bien son flag, mais personne ne le lisait. L’arret cooperatif
devient effectif.

Verifie de bout en bout : coeur installe en 0.196.0, `cancel_path`
present dans ses `formals`, plancher satisfait, `ExtendedTask`
construite.

## nemetonshiny 0.143.22 (2026-09-17)

#### Fixed — un moteur Sante annule ne passe plus pour une reussite

Le coeur rend `status = "cancelled"` **sans lever** (`monitoring.R:489`,
`fordead_pipeline.R:812`, `reconfort_pipeline.R:862`). Pour une
`ExtendedTask` c’est donc un `"success"`, et la chaine enregistrait **«
ok »** pour une etape que l’utilisateur venait d’arreter : le rapport
final annoncait une reussite la ou rien n’avait ete produit.

Defaut **preexistant sur FAST et FORDEAD** ; etendu a RECONFORT par le
cablage de `cancel_path` en v0.143.21. Corrige pour les trois d’un coup,
l’observateur etant commun. La decision sort en helper pur
`.sante_pipeline_statut()` — elle se teste sans session ni
`ExtendedTask`, la ou l’observateur en manipule trois.

#### Added — les rejets du curseur de chaine ne sont plus muets

Le protocole en tete de `service_pipeline.R` nomme son propre mode de
defaillance : un module qui ne repond pas « bloque la chaine sur cette
etape, sans rien afficher a l’utilisateur ». Les trois rejets de
`pipeline_record()` etaient exactement dans ce cas — silencieux.

Ils avertissent desormais, en nommant l’etape fautive ET le curseur
attendu :

- **reponse hors run** — etape absente de la selection ;
- **reponse hors de son tour** — le resultat est enregistre mais le
  curseur RESTE en place ; c’est le cas le plus traitre, la chaine
  parait avancer alors qu’elle est bloquee ;
- **seconde reponse** — une decision deja prise ne se rejoue pas.

Le chemin nominal reste **silencieux** : un avertissement de plus y
noierait les trois autres. Un test le verrouille.

Constate sur Aumur le 2026-09-16 : chaine figee sur une etape alors que
la synthese, les 12 commentaires de famille et le plan de 15 actions
avaient tous abouti. L’etat de chaine vivant en memoire, il ne restait
rien a lire apres coup. Ces avertissements sont la trace qui manquait —
la persistance de l’etat reste a faire.

#### Added — l’etat de la chaine est ecrit sur disque

`data/pipeline_state.json`, a cote de `progress_state.json`, reecrit a
**chaque transition**. Il nomme l’etape courante, l’index, et le statut
de chacune des etapes avec ses horodatages :

``` json
{ "index": 2, "total": 3, "current_step": "desserte", "done": false,
  "steps": [ { "id": "indicateurs", "status": "ok",      ... },
             { "id": "desserte",    "status": "running", ... },
             { "id": "ia_plan",     "status": "pending", ... } ] }
```

C’est exactement ce qui manquait le 2026-09-16 : la chaine d’Aumur figee
sur une etape, tout le travail abouti, et **rien a lire** pour savoir
laquelle. L’etat ne vivait qu’en memoire.

Trois choix qui comptent :

- **Un setter unique.** Les quatre transitions passaient par une
  assignation directe de `rv$state` ; elles passent maintenant par
  `.poser_etat()`, qui assigne ET persiste. Il aurait suffi d’un oubli
  pour que le journal mente. Un test verrouille l’absence d’assignation
  directe.
- **Best-effort, par construction.** Un run ne doit pas mourir parce que
  son journal n’a pas pu s’ecrire (disque plein, projet en lecture
  seule, dossier efface). L’echec est signale une fois, la chaine
  continue. Symetriquement, un journal corrompu rend `NULL` avec un
  avertissement : il ne devient pas un second incident.
- **Ce n’est PAS un format de reprise.** La chaine ne se reprend pas, et
  relire ce fichier ne relance rien. Il sert au diagnostic, et le dit.

Les fonctions vivent dans `service_pipeline.R` (regle
[\#2](https://github.com/pobsteta/nemetonshiny/issues/2)) ; la
serialisation est separee de l’ecriture (`pipeline_state_payload()`),
donc testable sans toucher au disque.

## nemetonshiny 0.143.21 (2026-09-14)

#### Added — RECONFORT s’arrete pour de vrai

`nemeton` 0.196.0 donne un `cancel_path` a `run_reconfort_dieback()`. Le
bouton « Arreter » de RECONFORT ecrit desormais `reconfort_cancel.flag`,
que le coeur scrute **aux frontieres de phase** : IOTA2 decoupe cote
Python, il n’y a pas de point d’arret plus fin. La phase en cours va
donc a son terme — une classification peut demander plusieurs dizaines
de minutes — puis le run sort avec `status = "cancelled"`, workdir
conserve et relisible par une relance.

Les trois moteurs Sante (FAST, FORDEAD, RECONFORT) s’arretent maintenant
de la meme facon. L’asymetrie signalee en v0.143.19 est levee.

- **Le bouton ne disait rien** ; il dit maintenant « **arret demande**
  », pas « arrete ». Ce sont deux moments distincts, et les confondre
  reproduirait en plus discret le bouton menteur que ce correctif
  supprime. Le toast final arrive avec l’evenement `reconfort:cancelled`
  ou le resultat, et partage son id pour remplacer le premier au lieu de
  s’empiler.
- **Le flag residuel est purge avant chaque lancement.** Sans cela, le
  garde-fou anti-« phantom cancel » du coeur verrait le flag present a
  l’entree, DESARMERAIT l’annulation, et le run suivant deviendrait
  ininterruptible.

#### Fixed — un run annule serait passe pour un succes

Le handler de resultat RECONFORT ne testait pas `result$status`. C’etait
sans consequence tant que le coeur ne rendait que `"completed"` (un
echec abortait) ; des le branchement de `cancel_path`, un run annule
serait entre dans la branche de succes, avec `n_alerts = NA` — donc un
`sprintf` sur `NA` — et un `$rasters` NULL passe au sous-module carte.
Une branche `cancelled` precede desormais.

#### Fixed — le chronometre du toast de succes affichait 0 depuis toujours

Le handler lisait `result$duration_sec` ; le coeur rend `elapsed_sec`
dans ses quatre formes de retour, et ce depuis bien avant 0.196.0.
`duration_sec` est le nom de FORDEAD, pas celui de RECONFORT. Bug
present, sans rapport avec l’annulation, corrige en passant.

#### Note — garde temporaire, et plancher NON bumpe

`nemeton` 0.196.0 **n’est pas encore releasee** : elle vit sur la
branche `feat/reconfort-cancel-path`, sans tag. Or `Remotes: @*release`
ne tire que les tags — un poste frais installerait 0.195.0, ou passer
`cancel_path` leverait « unused argument » et casserait tout le run.

`cancel_path` n’est donc transmis que si le coeur installe l’accepte
(`"cancel_path" %in% names(formals(...))`), meme idiome que le
`progress_callback` d’opencanopy. Le plancher reste
`nemeton (>= 0.195.0)`.

**A faire des que la release cœur est publiee** : retirer la garde et
son commentaire dans `service_monitoring.R`, bumper le plancher a
`(>= 0.196.0)`.

## nemetonshiny 0.143.20 (2026-09-14)

#### Removed — `mod_home_ui` etait defini deux fois, dont une morte

`app_ui.R` portait une copie de `mod_home_ui` intitulee « Placeholder »,
**masquee** par celle de `mod_home.R` (collation alphabetique : le
dernier charge gagne). Elle n’atteignait donc jamais l’ecran — tout en
restant lisible comme si elle etait la vraie, avec ses propres boutons «
OSM » / « Satellite » et un `uiOutput("map_placeholder")` que rien ne
rendait. Ces boutons avaient d’ailleurs survecu au passage au
LayersControl (v0.143.19) : personne ne les avait vus, puisqu’ils ne
s’affichaient pas.

Les 114 lignes partent. Un test verrouille l’unicite des trois
`mod_*_ui` definies dans ce fichier.

**Le piege inverse vit dans le meme fichier**, et il a failli couter
cher : `mod_synthesis_ui` et `mod_family_ui` portent le meme titre «
Placeholder » mais sont, elles, les implementations **VIVANTES** — elles
n’existent nulle part ailleurs. Les supprimer « par coherence » aurait
casse deux onglets. Le titre roxygen ne dit rien de l’etat reel d’une
fonction ; seule la collation le dit, et c’est ce que le nouveau test
mesure.

## nemetonshiny 0.143.19 (2026-09-14)

#### Fixed — un arret est un arret : le bandeau fantome de l’ingestion S2

« Arreter les calculs » (Tableau des actions) laissait a l’ecran le
bandeau `Tuile Sentinel-2 ... (37/396)` de `mod_monitoring`, chronometre
compris, qui continuait de compter bien apres l’arret. Il etait
**inclosable** : `duration = NULL` et `closeButton = FALSE`. Seul un
rechargement de page en venait a bout.

La cause n’etait pas une notification oubliee mais une notification
**recreee chaque seconde** : l’observer du chrono
(`invalidateLater(1000)`) republie `ingest_progress` tant que
`fast_run_start()` est non-NULL. Un `removeNotification()` seul aurait
ete annule une seconde plus tard — c’est `fast_run_start(NULL)` qui
coupe la source.

Fond du probleme : deux chemins d’annulation qui s’ignoraient.
`mod_home` observait `app_state$cancel_computation` seul ;
`mod_monitoring` n’en avait aucune connaissance
(`grep cancel_computation R/mod_monitoring.R` : zero occurrence).

#### Changed — `cancel_computation` devient LE signal d’arret de l’app

Les corps des trois handlers d’annulation de `mod_monitoring` sont
extraits en helpers (`.reset_fast_run()`, `.reset_fordead_run()`,
`.reset_reconfort_run()`), appeles a la fois par leur bouton d’onglet et
par un observer sur `app_state$cancel_computation`. Symetriquement, les
trois boutons posent desormais ce signal : arreter l’ingestion arrete
aussi la chaine.

- **Les helpers ne reposent JAMAIS le signal** — seuls les boutons le
  font. Sans cette regle, l’observer bouclerait sur lui-meme.
- **`fast_prewarm_progress` rejoint la liste des toasts effaces** : elle
  n’etait retiree que par l’event `fast_prewarm:complete`, donc un arret
  pendant le prechauffage la laissait a l’ecran par le meme mecanisme.
- **`mod_home` ne dit plus « Calcul annule » quand rien ne tournait** :
  le toast est desormais garde par `computing_project_id()`, sinon
  arreter une simple ingestion S2 aurait annonce l’annulation d’un
  calcul inexistant.

Asymetrie preexistante signalee au passage : RECONFORT n’ecrit aucun
`reconfort_cancel.flag` la ou FAST et FORDEAD en posent un. Son
annulation libere l’UI sans pouvoir interrompre le worker. Non corrige
ici — le coeur ne poll aucun flag de ce nom.

Tests : 2 nouveaux cas, verifies par mutation (neutraliser l’observer
partage fait tomber 9 assertions).

#### Changed — le choix du fond de carte rejoint le bouton « couches »

Onglet **Selection**, sous-onglets **Carte cadastrale** (`mod_map`) et
**Carte UGF** (`mod_ug`) : les deux boutons « OSM » / « Satellite » de
l’entete sont remplaces par le `LayersControl` natif de Leaflet, dans la
carte — le meme geste que partout ailleurs (FAST, FORDEAD, RECONFORT,
desserte, action plan, echantillonnage…).

Ce que ca supprime, au passage : l’ancien montage demandait **trois**
mecanismes pour ce que le controle natif fait seul — un `clearGroup()` +
`addProviderTiles()` via `leafletProxy`, un message JS maison
`toggleBasemapButtons` pour l’etat actif, et un `rv$basemap` cote
serveur. Ce dernier n’etait **jamais lu**, seulement ecrit, dans les
deux modules.

Deux details qui comptent :

- **`baseGroups` re-applique sa PREMIERE entree a chaque remontage du
  widget.** OSM reste donc en tete pour que le defaut ne change pas. Les
  deux rendus sont statiques (aucune lecture reactive), donc le choix de
  l’utilisateur survit.
- **Cote UGF, `baseGroups` est declare DEUX fois.** Le rafraichissement
  des couleurs de groupe fait `clearControls()` puis re-cree le controle
  : l’omettre la ferait disparaitre le choix du fond des la premiere
  mise a jour de legende.

#### Removed — code mort devenu orphelin

- `initBasemapToggle()` et le handler `toggleBasemapButtons`
  (`inst/app/www/js/custom.js`), plus les regles `.basemap-btn` /
  `.basemap-btn-active` (`custom.css`) : plus aucun code R ne produit
  ces elements ni n’envoie ce message.
- `rv$basemap` dans `mod_map` et `mod_ug`.

Tests : le contrat d’UI s’inverse (les boutons ne doivent PLUS y etre)
et deux tests serveur qui se terminaient par `expect_true(TRUE)` — donc
ne testaient rien — sont remplaces par une vraie inspection du widget
rendu (deux `addProviderTiles`, un `addLayersControl`, `baseGroups` et
leur ORDRE, les deux fournisseurs). Verifie par mutation : inverser
l’ordre des fonds fait tomber 2 assertions.

#### Changed — les etapes Sante de la chaine portent le nom des moteurs

Boite de dialogue « Lancer tous les calculs » :

| Avant                       | Apres               |
|-----------------------------|---------------------|
| Sante — surveillance rapide | **Sante — FAST**    |
| Sante — diagnostic FORDEAD  | **Sante — FORDEAD** |

Les deux autres etapes Sante nommaient deja leur moteur (RECONFORT,
creation des zones) : la liste devient homogene, et l’intitule
correspond a ce que l’utilisateur lit partout ailleurs dans l’onglet
Suivi sanitaire.

Cote anglais, `Health — rapid surveillance` et
`Health — FORDEAD diagnosis` suivent le meme alignement. Seules ces deux
entrees de `TRANSLATIONS` changent ; les cles
(`pipeline_step_sante_fast`, `pipeline_step_sante_fordead`) et leur
unique consommateur (`service_pipeline.R:76-77`) sont inchanges.

Les autres occurrences de « diagnostic FORDEAD » dans l’app sont de la
prose distincte (infobulles, messages d’erreur, nom de couche) et
gardent leur formulation.

## nemetonshiny 0.143.18 (2026-09-14)

#### Fixed — l’analyse IA ne depend plus d’un modele hors palier

`mistral-large-latest` etait le modele Mistral par defaut **depuis le
premier commit du paquet**, et l’analyse IA renvoyait
`HTTP 403 Forbidden. This model is not available in your subscription tier`.
Mesure contre l’API le 2026-09-14 : le modele existe toujours
(`GET /v1/models/mistral-large-latest` -\> 200), il est simplement ferme
aux paliers d’entree. Le defaut passe a `mistral-medium-latest`, son
successeur dans la gamme.

Le modele Anthropic par defaut, `claude-sonnet-4-5-20250929`, est
remplace par `claude-opus-5` : l’ancien identifiant est de generation
precedente, et l’API n’attend plus de suffixe de date sur les
identifiants courants.

#### Added — repli automatique de modele sur refus de palier ou de quota

Sur la meme cle, toute la gamme « premier » repond 403 ou 429 avec
`x-ratelimit-limit-req-minute: 0`, tandis que la famille ministral garde
du quota (750 / 188 / 30 req/min pour 3b / 8b / 14b). L’analyse IA
bascule desormais seule sur `ministral-14b-latest`, puis 8b, puis 3b, et
revient au modele configure des que le palier le redonne — sans
intervention.

Trois garde-fous :

- **Seuls 403 et 429 declenchent le repli.** Une cle invalide, une panne
  reseau ou un incident fournisseur remontent inchanges : reessayer avec
  un autre modele remplacerait le diagnostic par l’echec d’un second
  appel voue au meme sort.
- **Quand aucun repli n’aboutit, c’est l’erreur D’ORIGINE qui remonte**
  — le refus du modele configure, pas celui d’un remplacant que
  l’utilisateur n’a jamais choisi.
- **Un repli reussi se voit** (`ia_modele_repli`) : ces modeles « edge »
  sont nettement moins fins pour une analyse par profil expert, et une
  analyse degradee ne doit pas passer pour une analyse nominale.

La logique vit dans `R/service_llm.R` (regle
[\#2](https://github.com/pobsteta/nemetonshiny/issues/2) : pas de
logique applicative dans un `mod_*.R`) et s’accroche a
`create_llm_chat()`, donc les **six** sites d’appel en beneficient sans
etre touches — `$chat()` est la seule methode qu’ils utilisent sur
l’objet.

## nemetonshiny 0.143.17 (2026-09-04)

#### Changed — « Tableau des actions » contient enfin les actions

Le bloc s’appelait « Tableau des actions » depuis la v0.143.14 et n’en
contenait qu’une seule : « Tout calculer ». Les autres — « Voir les
resultats », « Reessayer », « Lancer le calcul » — flottaient
**au-dessus**, sans conteneur, alors qu’elles relevent de la meme
famille de geste.

Elles sont desormais **dans** le bloc, au-dessus du lancement de chaine
: elles dependent de l’etat du projet (brouillon / en erreur / calcule)
et sont donc les plus proches de ce que l’utilisateur vient de faire,
tandis que « Tout calculer » est toujours la et ferme la liste.
Consequence directe : elles suivent le repli du bloc, ce qui n’etait pas
le cas avant.

`mod_pipeline_ui()` prend un argument `actions_ui = NULL` — le bloc
porte le chrome (entete, repli, chevron), l’appelant garde SON
namespace. Le defaut `NULL` rend exactement l’ancien bloc, verrouille
par un test.

#### Changed — « Tout calculer » cede l’emphase pleine

Consequence du regroupement : deux boutons verts se touchaient dans le
bloc, « Voir les resultats » (`btn-success`) et « Tout calculer »
(`btn-primary`) — meme vert `#1B6B1B`, les deux classes ayant ete
fusionnees. La regle normative des couleurs dit une seule action
principale par vue.

C’est « Tout calculer » qui passe en `btn-outline-primary`, et deux
raisons concordent. D’abord l’usage : a l’etat `completed`, consulter
les resultats est le geste ATTENDU, relancer toute la chaine est
l’exception. Ensuite la mecanique, qu’on n’avait pas regardee — **ce
bouton ne lance rien**, il ouvre la modale de selection des etapes. Le
vrai CTA du lancement, c’est « Lancer la chaine » DANS la modale, et il
reste vert plein. Le niveau tertiaire etait donc le bon depuis le debut.

L’intention reste positive : la bordure porte le sens, ce n’est ni du
neutre (`outline-secondary`) ni de la prudence (`outline-danger`). Et
toujours pas d’ambre — elle signale une provenance, pas un niveau
d’action.

#### Fixed — Deux tests du chronometre tombaient sous charge

`.fmt_elapsed()` fait `as.integer(difftime(...))`, qui **tronque**. Deux
tests posaient `start <- Sys.time() - N` puis attendaient la valeur
exacte : juste seulement si moins d’**une seconde** s’ecoulait avant
l’appel. Machine chargee, la suite tombait sans qu’aucun code de
production soit en cause.

`.fmt_elapsed(start, now = Sys.time())` : l’horloge devient injectable,
le defaut laisse la production strictement inchangee (verifie par un
test dedie). Les roles sont separes — `test-utils-notif.R` verifie le
**formatage exact** sur une horloge figee, bornes de troncature
comprises (65,999 s -\> `01:05`, 66 s -\> `01:06`), assertions qu’on ne
pouvait pas ecrire avec une horloge qui bouge ; `test-mod_monitoring.R`
verifie seulement que le chrono est **cable** sur `start`. Mutation :
debrancher le chrono fait toujours tomber 5 assertions.

## nemetonshiny 0.143.16 (2026-09-03)

#### Added — Le log de l’enfant plafonne, pour savoir POURQUOI un run s’arrete

Complement direct de la v0.143.15. L’archivage du NDJSON sauvait la
trace structuree — *jusqu’ou* un run etait alle. Il manquait *pourquoi*
il s’etait arrete :
[`nemeton::run_memory_capped()`](https://pobsteta.github.io/nemeton/reference/run_memory_capped.html)
lancait l’enfant avec `stdout = ""`, c’est-a-dire « heriter du parent »,
et le parent est un worker `future` que `parallelly` demarre avec
`OUT=/dev/null`. Le traceback partait a la source.

Le cœur `0.195.0` accepte desormais `log_path`. Les **quatre** chemins
plafonnes de l’app le posent dans le repertoire projet :

| Chemin                    | Fichier                       |
|---------------------------|-------------------------------|
| Suivi sanitaire FORDEAD   | `data/fordead_child.log`      |
| Suivi sanitaire RECONFORT | `data/reconfort_child.log`    |
| Calcul des 31 indicateurs | `data/compute_child.log`      |
| Moteur de reGeneration    | `data/regeneration_child.log` |

Le nom est stable pour qu’on sache ou regarder sans chercher, et la
rotation a lieu au **demarrage** (`.prev-<horodatage>`, cinq conservees)
: le cœur gardant le fichier meme en cas de succes, sans rotation le run
suivant ecraserait la trace du precedent — le defaut meme qu’on venait
de corriger sur le NDJSON.

Garde de capacite sur
[`formals()`](https://rdrr.io/r/base/formals.html), comme pour
`package`/`options` ailleurs : sur un cœur anterieur l’argument est
retire de l’appel, qui redevient exactement celui d’avant.

Plancher `Imports: nemeton (>= 0.195.0)`, **et l’ordre a compte**. Bumpe
une premiere fois alors que `0.195.0` ne vivait que sur le `main` du
cœur, il a rendu l’app non-installable — `Remotes: @*release` ne resout
que les **tags**, et la derniere release etait `v0.194.0` :

``` R
* deps::.: Can't install dependency pobsteta/nemeton@*release (>= 0.195.0)
```

Remis a `0.193.0` (la garde de capacite rendant le bump facultatif),
puis retabli une fois `v0.195.0` publiee et
`pak::pkg_deps("…@*release")` verifie.

**Ce que ca donne en pratique.** Le run RECONFORT de Couchey qui
echouait depuis le 31 aout est alle au bout le 2026-09-03 a 21:19 —
10/10 phases, 14 min 48 s, les trois rasters masques 2025 produits.
Trois verrous devaient tomber ensemble : l’adoption des zones
(v0.143.12) qui a rendu les 203 scenes reprises du cache, la levee du
blocage CNES, et le redecoupage en 7 chunks du cœur 0.195.0 (pic 11 Go
au lieu de 11,5 fatals). Les correctifs de tracabilite (v0.143.15 et
celui-ci) n’ont pas fait passer le run — ils ont rendu les trois causes
visibles.

#### Changed

- `.prune_failed_traces()` devient `.prune_run_traces()` et prend un
  `motif` : deux familles de traces se bornent maintenant de la meme
  facon, les `.failed-<ts>` (NDJSON archive a l’echec) et les
  `.prev-<ts>` (log tourne).

## nemetonshiny 0.143.15 (2026-09-03)

#### Fixed — La trace d’un run en échec était effacée au moment où elle devenait utile

Projet **Couchey**, 2026-09-03 : RECONFORT échoue après **20 h 19** de
calcul (`exit 1`). Il ne restait rien pour comprendre — ni le NDJSON de
progression, ni le message d’erreur de l’enfant. Le diagnostic a dû être
reconstitué depuis les fichiers laissés par IOTA².

`.cleanup_progress_file()` était appelé à l’identique sur les trois
sorties — succès, annulation **et erreur** — et faisait
[`unlink()`](https://rdrr.io/r/base/unlink.html) sur le `.json` comme
sur le `.ndjson`. Or le NDJSON est la seule trace structurée d’un run :
une ligne par item, une par phase, du début à la fin. Sur le chemin
d’erreur, on détruisait la preuve à la seconde près où elle servait.

Les chemins d’**échec** (FAST, FORDEAD, RECONFORT) **archivent**
désormais au lieu d’effacer : `<fichier>.failed-<AAAAMMJJ-HHMMSS>`, dans
le répertoire projet, avec un message `cli` qui dit où. Cinq archives
conservées par fichier de base — borner évitait de remplacer un problème
de diagnostic par un problème de ménage. Succès et annulation effacent
comme avant : il n’y a rien à comprendre, et l’annulation est un geste
délibéré.

Le `.tmp` (artefact d’écriture atomique) est jeté dans tous les cas, et
un renommage refusé retombe sur la suppression — laisser l’original en
place ferait relire cette trace par le run suivant comme si elle était
la sienne.

**Ce que ça ne répare pas.** La sortie de l’enfant plafonné part dans le
`/dev/null` du worker `future`
([`nemeton::run_memory_capped()`](https://pobsteta.github.io/nemeton/reference/run_memory_capped.html)
hérite du parent), donc le *message* d’erreur reste perdu. Le NDJSON dit
jusqu’où on est allé, jamais pourquoi ça s’est arrêté. Correctif demandé
au cœur : `specs/BRIEF-nemeton-trace-enfant-plafonne.md`.

## nemetonshiny 0.143.14 (2026-09-02)

#### Changed — « Tout calculer » : le bloc, le bouton, et ce qui se passe au clic

Trois retouches de la section de lancement enchaîné, dans la sidebar de
l’onglet Sélection.

**L’entête du bloc ne répète plus le bouton.** Le bandeau et le bouton
juste en dessous portaient le même texte, « Tout calculer », à six
pixels d’écart. Le bloc s’appelle désormais **« Tableau des actions »**
(`pipeline_section_title`, FR/EN) : le bloc nomme ce qu’il regroupe, le
bouton nomme l’action.

**Le bouton se grise pendant la chaîne.** Il redevient cliquable à la
clôture, qu’elle vienne de la fin naturelle ou de l’arrêt manuel. Une
garde serveur double le grisage : un clic resté en vol au moment du
démarrage ne peut plus écraser le run en cours — ses réponses auraient
été rejetées sur le `run_id`, laissant une chaîne orpheline tourner sans
rien piloter.

**Un toast « Tous les calculs en cours… » s’affiche en bas à droite**
pendant toute la durée de la chaîne, et se retire à la clôture. C’est le
retour immédiat qu’exige la règle des actions longues ; le coin
bas-droite est celui de toutes les notifications de l’app depuis la
v0.32.0.

Le grisage et le toast sont pilotés par l’**état du run**, pas par le
clic sur « Tout calculer » : ce clic-là n’ouvre que la modale de
sélection des étapes, et griser dès l’ouverture aurait laissé un bouton
mort à celui qui annule la modale.

## nemetonshiny 0.143.13 (2026-09-02)

#### Fixed — Le moteur tournait sur 2018 / 2022 sans le dire, quand E-OBS était sauté

Constaté sur le projet **Lajoux**, où la détection E-OBS est
indisponible : l’étape s’affiche en *Sautée* avec la bonne consigne («
saisir les années manuellement »), puis le gel R7 et le moteur
s’affichent en **vert** — sans que rien n’indique sur quelles années ils
ont tourné.

`annees_pipeline()` n’est rempli que si l’étape E-OBS **réussit**.
Sautée, il reste `NULL`, et le `%||%` des deux lanceurs retombe sur les
champs du formulaire, dont les valeurs d’usine sont `2018` et `2022` :

``` r
year_moyenne  = annees$moyenne  %||% na_null(input$year_moyenne),
year_canicule = annees$canicule %||% na_null(input$year_canicule),
```

Un run pouvait donc décrire une année moyenne et une canicule sans
rapport avec le climat du projet, et être rapporté réussi. C’est
exactement le mode de défaillance annoncé à la livraison de la chaîne
(v0.143.0) — le câblage traitait le cas « E-OBS réussit » et n’avait
rien prévu pour « E-OBS est sauté ».

Les deux étapes consommatrices enregistrent désormais les années
qu’elles vont utiliser et **d’où elles viennent**. Quand elles
proviennent du repli, le rapport le dit : « Années non détectées : lancé
sur 2018 (moyenne) et 2022 (canicule), valeurs des champs. »

**On ne bloque pas** : quelqu’un a pu saisir ses années exprès, et un
résultat sur des années choisies vaut mieux qu’un refus. Ce qui manquait
n’était pas un garde-fou, c’était la visibilité.

`detectees` n’est vrai que si les **deux** années viennent d’E-OBS — une
seule suffirait à laisser passer un repli silencieux sur l’autre. Un
test le verrouille, vérifié par mutation.

## nemetonshiny 0.143.12 (2026-09-02)

#### Fixed — Le correctif des zones se sabotait à son premier usage

La v0.143.11 devait empêcher la recréation des zones de suivi. Au
premier lancement qui l’a suivie, sur Couchey, elle les a recréées quand
même : ids 49-52, et les **106 marqueurs de reprise** qu’on venait de
consolider à la main sont repartis en orphelins.

La cause est dans la garde elle-même. `.zones_a_jour()` exigeait le
fichier de clé — mais ce fichier n’est écrit qu’**après** un
enregistrement réussi. Au premier run, il n’existe pas encore : la garde
répondait « périmées » sur des zones parfaitement valides. Une fois par
projet, le correctif détruisait exactement ce qu’il protégeait.

Des zones qui existent, portent une strate `_tot` et n’ont pas de clé
sont désormais **adoptées** : on écrit la clé des sources courantes et
on ne recrée rien. L’adoption amorce la clé, donc le run suivant passe
par le chemin normal.

**Le risque assumé**, écrit dans le code : si les UGF ont changé depuis
que ces zones ont été construites, on adopte une géométrie périmée. Il
est borné — l’ancien comportement recréait les zones à *chaque* run,
donc des zones présentes viennent forcément du run précédent ;
l’adoption n’arrive qu’une fois par projet ; et le bouton de l’onglet
réenregistre toujours. Ne pas adopter coûtait des gigaoctets et des
heures de re-téléchargement, à chaque projet.

Deux tests, dont un qui vérifie que l’adoption ne transforme pas «
aucune zone » en « à jour » — sinon les moteurs santé partiraient sur un
`zone_id` qui ne désigne rien.

## nemetonshiny 0.143.11 (2026-09-01)

#### Fixed — Les zones de suivi étaient recréées à chaque run, et emportaient tous les caches

`build_project_monitoring_zones()` a `replace = TRUE` par défaut, et ce
`replace` **supprime** les lignes du projet avant de réinsérer : les
identifiants changent à chaque appel. L’étape « Santé — création des
zones de suivi » l’appelait à chaque lancement de la chaîne.

Tout ce qui est indexé sur l’identifiant devenait donc orphelin —
`cache/layers/{fordead,reconfort}/output_zone_<id>/`. Mesuré sur
Couchey, un seul projet, trois runs :

| répertoire       | marqueurs de reprise | taille |
|------------------|----------------------|--------|
| `output_zone_37` | 106                  | 3,5 Go |
| `output_zone_41` | 81                   | 2,8 Go |
| `output_zone_45` | 2                    | 1,4 Go |

**6,3 Go sous des zones qui n’existent plus** — vérifié en base, seule
la 45 subsiste.

Et le disque n’est pas le pire. Les marqueurs d’idempotence de
l’ingestion RECONFORT (`ingested/*.done`, qui font sauter une scène déjà
ingérée) vivent sous ce répertoire. Un nouvel identifiant = un
répertoire vide = **tout re-téléchargé**. La reprise après arrêt était
déjà écrite côté cœur ; c’est le renouvellement des identifiants qui
l’annulait, run après run.

La chaîne saute désormais l’étape quand les zones sont à jour. **Deux
conditions, et les deux comptent** : la clé dit que les sources n’ont
pas bougé (UGF, tènements, BD Forêt) ; la présence en base dit que les
zones existent encore et portent bien une strate `_tot`. Sauter sur la
seule clé servirait un `zone_id` qui ne désigne plus rien.

Le compromis est celui du contrôle d’intégrité : la clé porte sur les
**sources**, pas sur la simple présence des zones — sauter alors que les
UGF ont changé laisserait une géométrie de zone périmée. Et le bouton de
l’onglet réenregistre toujours.

#### Fixed — Le contrôle d’intégrité était rejoué en entier, réseau inchangé

51 min sur Couchey (17 056 tronçons), à **chaque** lancement de la
chaîne. Le résultat était pourtant déjà sur le disque :
`run_desserte_integrite()` écrit `integrite.rds`, et ce fichier est relu
— mais uniquement pour réafficher le panneau à la réouverture du projet.
Le lancement, lui, ne le consultait jamais.

Ce n’était pas une décision, c’était un chaînon manquant :

``` r

.load_cached_desserte(project_path, params)   # clé : les paramètres
.load_cached_integrite(cache_dir)             # aucune clé
```

Le lecteur de la desserte compare les paramètres et refuse un cache
calculé autrement. Celui de l’intégrité ne prend aucune clé : il sait
répondre « le fichier existe », pas « il est encore valable ».
Impossible de s’en servir pour décider de sauter.

`.desserte_integrite_cle()` la fournit — `mtime` + taille du GeoPackage
du réseau et de l’AOI, écrits en **sidecar** (`integrite_cle.rds`) pour
que les caches existants restent lisibles. La chaîne saute l’étape quand
la clé correspond, et le rapport dit pourquoi.

**Le sens de l’erreur est délibéré** : un `mtime` qui bouge sans que le
contenu change fait *recalculer* — on perd du temps. Jamais l’inverse :
servir un verdict d’intégrité périmé après une régénération du réseau
serait bien pire que d’attendre 51 min.

**Le bouton de l’onglet relance toujours.** Un geste explicite de
l’utilisateur veut dire « recalcule », pas « ressers-moi ce que tu as ».
Un test verrouille cette séparation (vérifié par mutation : déplacer la
garde dans le lanceur le fait tomber).

## nemetonshiny 0.143.10 (2026-09-01)

#### Fixed — RECONFORT emportait la session entière ; il tourne maintenant sous plafond

Run Couchey du 2026-09-01. RECONFORT s’arrête net à l’item **82 sur
203** de son ingestion, étape `crop`, **sans écrire le moindre événement
d’erreur**. Un worker qui lève écrit son erreur ; celui-là n’a rien
écrit — il a été tué.

Une minute après le dernier événement :

    07:11:35  Killed …/app-rstudio-1113027.scope due to memory pressure for
              user@1000.service being 56.87% > 50.00% for > 20s with reclaim activity
    07:11:35  systemd-oomd killed 9 process(es) in this unit

Neuf processus : RStudio, la session R, les workers. `systemd-oomd` ne
tue pas le processus fautif, il tue **le scope entier** — et il tue sur
la **pression**, pas sur un plafond absolu : le scope était à 14,5 Go
sur une machine de 31 Go.

**Pourquoi rien ne l’a arrêté.** Le cœur ne plafonnait que le
sous-processus Python (`.reconfort_run_py()` →
`.reconfort_cap_memory()`), au motif que c’est lui le gourmand. Mais la
boucle d’ingestion des 203 scènes Sentinel-2 est du **R pur**
(`reconfort_ingest.R`, événements `reconfort:ingest_item`), et le run
est mort **avant** d’atteindre Python. Le raisonnement laissait cette
phase à découvert.

RECONFORT passe donc en **enfant plafonné**, comme FORDEAD depuis la
v0.106.6 : `nemeton::run_memory_capped("run_reconfort_dieback", …)`. Un
dépassement tue l’enfant **seul**, avec une erreur attrapable, au lieu
d’emporter la session.

> Le plafond `NEMETON_MEMORY_MAX` du poste ne pouvait de toute façon
> rien faire ici : il gouverne `run_memory_capped()`, que RECONFORT
> n’utilisait pas. Et réglé à 16 Go sur une machine tuée à 14,5 Go, il
> n’aurait jamais mordu en premier.

#### Changed — Le parent ne rejoue que le push ntfy

Sous isolation, **l’enfant écrit lui-même** les fichiers `.json` /
`.ndjson`. Rejouer le callback composite dupliquerait chaque ligne
NDJSON — le piège déjà payé sur FORDEAD. La moitié « push » est donc
isolée dans `.build_reconfort_ntfy_callback()`, strict miroir de son
équivalent FORDEAD, avec la dédup par phase côté **parent** : elle
survit à la mort et au redémarrage de l’enfant.

Le callback composite n’est plus construit dans ce worker :
contrairement à FORDEAD, il n’émet aucun heartbeat propre et n’en avait
donc pas l’usage.

## nemetonshiny 0.143.9 (2026-09-01)

#### Fixed — « objet ‘con’ introuvable » : les deux `on.exit` du worker étaient dans le mauvais ordre

Cause trouvée, reproduite, corrigée. Le défaut qui faisait échouer les
moteurs Santé **après** qu’ils aient fait et persisté leur travail — 13
h 40 et 4 h 10 au premier run, `ingest_run.json` à `done`, 183 scènes,
51 alertes en base.

Chaque worker enregistre `.release_worker_memory()` en tête de corps,
puis la fermeture de sa connexion :

``` r

on.exit(.release_worker_memory(), add = TRUE)   # 1er enregistré
con <- get_monitoring_db_connection(db_url = db_url)
on.exit(close_monitoring_db_connection(con), add = TRUE)   # 2e
```

Les handlers `on.exit` s’exécutent dans l’**ordre d’enregistrement**. Or
la libération fait `rm(list = ls(envir = env), envir = env)` sur la
frame du worker — `con` compris. Quand le second handler s’évalue, la
liaison n’existe plus.

Les trois fermetures passent donc devant, par `after = FALSE`.
**Déplacer la libération en fin de corps** aurait été plus lisible, mais
l’aurait retirée des chemins d’échec précoce (le
[`stop()`](https://rdrr.io/r/base/stop.html) « Monitoring DB not
configured » juste au-dessus) — là où rendre la mémoire compte le plus.

#### Fixed — Le même défaut sur la connexion de log, silencieux depuis le début

`close(.ws_log_conn)` est enregistré au même endroit, après la
libération. Son handler est enveloppé dans un `tryCatch` : il échouait
donc **sans rien dire**, et la connexion de log du worker n’était jamais
fermée. Même correctif.

#### Pourquoi la recherche statique ne pouvait pas le trouver

`con` n’est pas une variable globale : c’est une locale parfaitement
liée au moment où le code l’écrit. Le défaut est **temporel**, pas
lexical — la liaison est détruite entre l’enregistrement du handler et
son évaluation.
[`codetools::findGlobals`](https://rdrr.io/pkg/codetools/man/findGlobals.html)
sur l’intégralité des deux espaces de noms ne pouvait rien voir, et
aucun `testServer` ne rejoue un worker `future`.

D’où les deux tests : un qui isole le mécanisme, un qui lit le fichier
et exige `after = FALSE` sur les trois fermetures (vérifié par
mutation).

> **Le piège qui a faussé la première reproduction**, noté parce qu’il
> se reproduira : un handler qui n’**utilise** pas la locale ne la force
> jamais — évaluation paresseuse — et ne casse pas. Ma première
> tentative concluait « pas de bug » pour cette seule raison. Le test
> porte un [`force()`](https://rdrr.io/r/base/force.html) explicite ;
> sans lui, il passerait sur le code fautif.

## nemetonshiny 0.143.8 (2026-09-01)

#### Fixed — Le rapport nommait l’erreur, pas l’endroit

Run Couchey du 2026-08-31 : le correctif v0.143.6 a bien fait remonter
la cause des deux échecs Santé — **« objet ‘con’ introuvable »** — mais
pas l’endroit. Une recherche statique dans les deux paquets
([`codetools::findGlobals`](https://rdrr.io/pkg/codetools/man/findGlobals.html)
sur les deux espaces de noms, défauts auto-référents, code construit
dynamiquement) n’a rien donné : le message seul ne dit pas dans quel
appel.

Or [`conditionCall()`](https://rdrr.io/r/base/conditions.html) le nomme,
et il **traverse la frontière `future`** — vérifié : un
[`stop()`](https://rdrr.io/r/base/stop.html) levé dans un worker rend
bien son appel au parent. Le rapport de la chaîne l’affiche désormais («
… — dans `g(42)` »).

Sans lui, localiser un échec de moteur long coûte un run de plusieurs
heures de plus. C’est le même raisonnement qu’en v0.143.6, poussé d’un
cran : le message disait *quoi*, il dit maintenant *où*.

#### Ce que la vérification de bout en bout a montré

Le chemin a été rejoué sur un vrai `future`, pas sur un stub : un worker
qui **réussit et persiste**, puis lève depuis son `on.exit`. Le parent
reçoit
`objet 'con' introuvable — dans fermer_connexion(con_inexistant)`.

Une erreur levée dans l’`on.exit` d’un future fait donc échouer la tâche
**alors que le corps a rendu son résultat**. C’est exactement la forme
observée sur Couchey — `ingest_run.json` à `done`, 183 scènes, et la
tâche en erreur. La queue du worker devient la piste principale ; la
cause reste à confirmer au prochain run.

## nemetonshiny 0.143.7 (2026-08-31)

#### Changed — Le repli CHM en dur rendu au cœur, qui le fait mieux

`nemeton` v0.192.2 avait appris à résoudre `cache/layers/opencanopy/` ;
v0.193.0 lui ajoute l’argument qui manquait, `validate`. Les deux
morceaux du contournement que l’app portait depuis la v0.141.x rentrent
donc chez eux.

`.project_chm()` ne sonde plus aucun chemin. Il passe son garde de
contenu au résolveur, qui **saute** un candidat refusé et continue à la
source suivante :

``` r

nemeton::resolve_project_chm(path, validate = .chm_exploitable)
```

Le repli inter-sources n’est pas seulement préservé, il est **meilleur**
: il balaie les six candidats CHM du cœur dans leur ordre (LiDAR HD
d’abord, ADR-007) au lieu des trois noms de fichiers écrits à la main —
dont un, `chm.tif`, n’existe pas dans ce répertoire : le témoin
s’appelle `chm_1_5m.tif`. La liste était fausse d’un tiers.

Ce qui **reste ici**, et doit y rester : `.chm_exploitable()`. C’est un
garde de **contenu**, pas de chemin, et son seuil de 5 m est celui de
`segment_houppiers()`, pas une constante du cœur. Le cœur rend le
premier chemin qui matche sans regarder ce qu’il y a dedans ; un modèle
de hauteur plat (le cas « Fordead ») le satisfait, et le plan
d’échantillonnage tirerait sans strate de hauteur.

#### Fixed — Le prédicat pouvait lever, ce qui coûtait désormais les sources suivantes

Tant qu’il était appelé par nous, une erreur dans `.chm_exploitable()`
ne coûtait qu’un candidat. Passé en `validate`, elle **remonte au cœur
et arrête la résolution** sur ce candidat au lieu de passer au suivant —
exactement ce que l’argument sert à éviter.

Le `tryCatch` ne couvrait que `spatSample()`. Or cette fonction peut
aussi **rendre** un `data.frame` sans colonne, sur lequel le `v[[1]]`
qui suivait levait « subscript out of bounds ». Le prédicat est
désormais total.

Son `TRUE` du doute change aussi de sens, et le commentaire le disait
encore à l’ancienne : il ne veut plus dire « on laisse le cœur trancher
» — le cœur ne tranche plus après nous, il **accepte**. Le choix reste
le bon (un faux positif coûte deux minutes de segmentation, un faux
négatif coûte la source), mais il n’est plus délégué.

#### Changed — Plancher `nemeton (>= 0.193.0)`

Bumpé maintenant, et pas à v0.192.2 : tant que la boucle en dur était
là, le plancher aurait documenté une dépendance que le code ne prenait
pas encore.

## nemetonshiny 0.143.6 (2026-08-31)

#### Fixed — Le rapport disait « Erreur » sans jamais dire laquelle

Troisième run sur Couchey : la Santé part enfin (les zones sont vues),
mais deux moteurs échouent — surveillance rapide après **13 h 40**,
FORDEAD après **4 h 10** — et le rapport n’affiche qu’un « Erreur » nu.

Or `task$result()` **re-lève** l’erreur du worker : c’est le seul
endroit où son message existe encore. Le jeter revenait à imposer un
relancement de plusieurs heures pour apprendre ce qu’on savait déjà à la
seconde près.

`pipeline_task_error()` l’extrait désormais, sur les **sept** réponses
concernées (trois moteurs Santé, quatre de reGénération). Il couvre
aussi les moteurs qui rendent un échec **par valeur** — contrat
`list(status = "error", reason =, detail =)` de plusieurs moteurs de
l’app — que regarder les seules conditions aurait ratés. Les tracebacks
Python de FORDEAD (reticulate) sont tronqués à 300 caractères et mis sur
une ligne, pour ne pas noyer le rapport.

#### Ce que l’inspection du projet a montré

Les deux moteurs « en erreur » avaient travaillé et produit :

|                                   |                                  |
|-----------------------------------|----------------------------------|
| `ingest_run.json`                 | statut **done**, **183 scènes**  |
| Table `alert`, zone `couchey_tot` | **51 alertes `fordead_dieback`** |

L’échec est donc survenu **après** le travail utile. Sa cause reste
inconnue — c’est précisément ce que le correctif ci-dessus permettra de
savoir au prochain run.

## nemetonshiny 0.143.5 (2026-08-30)

Deux messages trompeurs, tous deux désignant la conséquence en cachant
la cause.

#### Fixed — « Échec du typage » sur le meilleur résultat possible

Sur Couchey, le typage de la desserte s’affichait **en rouge** : « Le
réseau ne contient aucune route à vectoriser ». Inspection du cache : le
moteur avait parfaitement réussi.

|                              |                 |
|------------------------------|-----------------|
| Routes **nouvelles** à créer | **0**           |
| Réseau existant              | 17 056 tronçons |
| Parcelles desservies         | **76 sur 76**   |
| Coût du réseau glouton       | **0**           |

Le réseau existant dessert déjà toutes les UGF : aucune route nouvelle
n’est nécessaire.
[`foretaccess::vectoriser_reseau()`](https://pobsteta.github.io/foretaccess/reference/vectoriser_reseau.html)
travaille sur `reseau$lignes` — les routes *nouvelles* — et abandonne
quand il n’y en a aucune. Un excellent résultat rapporté comme une
panne.

Ce cas est désormais distingué **avant** l’appel, par un statut propre :
toast d’information (« Aucune route nouvelle à typer : le réseau
existant dessert déjà toutes les parcelles ») et étape comptée *Sautée*,
non *Échec*, dans le rapport de la chaîne.

#### Fixed — « structure de végétation manquante » quand c’est la grille LiDAR qui manque

microclimf annonçait une structure de végétation absente alors que le
projet portait bien un `lai_prosail.tif`. La vraie cause : `lidar_mnt/`,
`lidar_mnh/` et `lidar_nuage/` étaient **vides**, donc
`resolve_regen_lidar_grid()` rendait `NULL` et le bloc était sauté avant
tout essai. Le repli LAI Sentinel-2 ne vit qu’**à l’intérieur** du bloc
grille — il n’était jamais atteint, et n’aurait de toute façon pas suffi
: microclimf a besoin du MNT/MNH pour son maillage.

Trois causes, trois messages désormais : « grille LiDAR HD manquante
(MNT/MNH non téléchargés) », « clé CDS/ERA5 absente », ou les deux. «
structure de végétation manquante » reste réservé à son cas réel —
grille présente, mais ni nuage LiDAR ni LAI.

#### Fixed — Deux fixtures de test décrivaient un réseau impossible

`.typage_write_reseau_obj()` et la fixture de
`test-desserte_visualisation.R` construisaient un `foretaccess_reseau`
**sans champ `lignes`**. Elles décrivaient donc, sans le vouloir, le cas
limite ci-dessus. Un vrai objet réseau porte toujours ce champ ; les
fixtures le fournissent maintenant.

## nemetonshiny 0.143.4 (2026-08-30)

#### Changed — La section « Tout calculer » se replie comme les autres

Même mécanisme que les blocs voisins de la sidebar *Sélection* (projets
récents, recherche) : carte à en-tête `bg-secondary` cliquable, chevron,
`data-bs-toggle="collapse"`. Dépliée par défaut, pour que le bouton
reste visible sans clic préalable.

Le gain n’est pas cosmétique : le panneau de progression liste
**dix-sept étapes** et repoussait tout le reste de la sidebar hors de
l’écran dès la chaîne lancée.

Quatre tests, dont un qui vérifie que le bouton et le panneau sont bien
**à l’intérieur** du bloc repliable — les laisser en dehors les rendrait
insensibles au repli, et un test portant sur la seule présence des
attributs passerait quand même.

## nemetonshiny 0.143.3 (2026-08-30)

#### Fixed — Santé sautée alors que les quatre zones venaient d’être créées

Second run complet sur Couchey : l’étape « création des zones de suivi »
réussit en 9 s — et les trois moteurs se sautent quand même sur « Aucune
zone de suivi enregistrée ». Vérification en base : les quatre zones
(`couchey_tot`, `_feu`, `_res`, `_mix`) étaient bien là. La création
n’était pas en cause.

La garde interrogeait `input$zone_id`, un `selectInput` alimenté par
`updateSelectInput()` — qui ne remonte au serveur **qu’après un
aller-retour client**. Juste après la création des zones, il était
encore vide.

**Troisième occurrence du même piège dans cette chaîne** — après les
années E-OBS (v0.143.0) et `use_corrected` (v0.143.0), tous deux
pourtant identifiés et commentés. Les gardes lisent désormais les zones
**en base** via `fordead_zone_id()` et transmettent la zone résolue aux
trois moteurs, qui la préfèrent à leur menu.

#### Fixed — Le rapport masquait la vraie cause de l’échec IA

L’étape affichait « Le lancement a été refusé par l’onglet (prérequis
manquant) », un message faux : les prérequis étaient réunis
(`indicators_sf` à 76 lignes, `MISTRAL_API_KEY` définie).

La raison réelle n’arrivait jamais. `raison <<- ...` était écrit dans le
**bloc** d’un `tryCatch` — or ce bloc s’évalue dans le frame
**appelant**, si bien que le `<<-` sautait par-dessus l’observer pour
chercher la variable dans le namespace du paquet. Elle restait `NULL`,
d’où le repli sur le message générique. Les deux cas ont été isolés pour
lever le doute : dans un *handler* `error = function(e)` le `<<-`
fonctionne (son enclos est le frame de la fonction) ; dans le *bloc*, il
fuit.

Ce que cela masquait : **l’appel Mistral lui-même échouait**. Son
message partait dans un toast de 8 secondes — invisible au milieu d’un
run de plusieurs heures. Il remonte désormais au rapport, détail
compris.

## nemetonshiny 0.143.2 (2026-08-29)

Trois défauts trouvés grâce au premier run complet sur Couchey, et la
création des zones de suivi ajoutée à la chaîne.

#### Fixed — « Perspective IA : Réussie » en 1 seconde, sans rien avoir généré

Le rapport du run affichait l’étape en vert, durée **1 s**, pour ce qui
demande treize appels LLM. L’appel avait échoué : le `tryCatch`
affichait un toast et rendait `NULL`, mais la fonction **continuait
jusqu’à `invisible(TRUE)`**. La chaîne rapportait donc « Réussie » pour
une perspective inexistante.

Un faux positif silencieux est pire qu’un échec : il fait croire que le
travail est fait. Une synthèse vide fait désormais échouer l’étape, avec
le message d’erreur du LLM.

C’est aussi ce qui expliquait le **Plan d’actions sauté** juste après :
il se construit sur les commentaires que la synthèse n’avait pas écrits.

#### Fixed — Les 12 commentaires de famille n’étaient pas générés

Le switch « toutes les familles » de l’onglet *Synthèse* est décoché par
défaut (`<input type="checkbox">` sans `checked`), et la chaîne le
suivait — alors que le libellé de son étape annonce « synthèse + 12
familles ». Elle l’impose désormais (`remplir_familles = TRUE`), le
bouton manuel gardant son comportement.

#### Fixed — Les sauts ne disaient pas ce qu’il fallait corriger

« Le lancement a été refusé par l’onglet (prérequis manquant) »
n’apprend rien. Les trois moteurs Santé annoncent maintenant **« Aucune
zone de suivi enregistrée pour ce projet »** — la clé i18n existait
depuis la v0.143.0 sans être utilisée nulle part. La génération IA
remonte sa raison réelle (clé API manquante, avec le nom de la variable
attendue ; ou absence d’indicateurs) au lieu d’un booléen.

#### Added — Création des zones de suivi dans la chaîne

Nouvelle étape 12, juste avant les trois moteurs Santé, qui exigent tous
un `zone_id`. Elle emprunte le même chemin que le bouton
d’enregistrement de l’onglet ; `build_project_monitoring_zones()` étant
en upsert, la relancer recrée les zones du projet plutôt que d’en
accumuler. Elle se saute proprement quand la base PostGIS n’est pas
configurée.

La chaîne compte donc **17 étapes**.

#### Ce que le run a confirmé

La mécanique tient : reGénération a enchaîné ses cinq étapes — années
E-OBS 3 min 18, précipitations 1 min 43, température 3 min 22, gel R7 1
h 38 min 53, moteur 7 min 56 — et la chaîne est allée du début à la fin
sans se bloquer.

## nemetonshiny 0.143.1 (2026-08-29)

#### Fixed — La chaîne restait bloquée sur « Indicateurs / En cours »

Premier essai réel sur Couchey : le calcul des indicateurs s’est terminé
normalement, mais la chaîne n’a jamais avancé — l’étape 1 est restée «
En cours » et les quinze suivantes « En attente ».

La réponse au pipeline était posée depuis `poll_fn`, la boucle de
progression qui tourne dans un callback
[`later::later()`](https://later.r-lib.org/reference/later.html) — donc
**hors contexte réactif**. La lecture du `reactiveVal` y lève
`Operation not allowed without an active reactive context` ; l’erreur
remonte, la réponse n’est jamais posée, et la chaîne attend indéfiniment
une étape pourtant terminée. C’est le mode de défaillance annoncé à la
livraison de la v0.143.0, réalisé par le premier branchement écrit —
dans un fichier qui documente déjà ce piège deux fois, le poller isolant
toutes ses autres lectures.

Reproduit hors Shiny en trois lignes avant correction, plutôt que
corrigé de tête.

**Second défaut, trouvé en cherchant si le premier était isolé.** Dans
les six autres modules, les lectures sont en contexte réactif — donc
légales — mais elles abonnaient l’observer de statut à la mémoire de
requête. Poser la requête le redéclenchait, et s’il portait encore le
`success` d’un run précédent, il répondait **avant que le moteur ne
redémarre** : l’étape aurait été rapportée réussie sans avoir tourné.
Toutes les lectures sont désormais isolées.

Un test lit les sources des sept modules et refuse toute lecture non
isolée d’une mémoire de requête (vérifié par mutation). Test de source
assumé : le défaut est un contexte d’exécution, qu’aucun `testServer` ne
reproduit.

## nemetonshiny 0.143.0 (2026-08-28)

Jalon : un seul bouton lance les seize calculs de l’application, puis
les generations IA.

#### Added — « Tout calculer » : un bouton, seize etapes, un rapport

Dans la sidebar de l’onglet *Selection*, sous le bouton de calcul des
indicateurs. Une modale demande le perimetre (les seize etapes,
cochables) et le **profil de l’analyste** parmi les quinze profils
experts, qui s’applique a toutes les generations IA de la chaine. Un
panneau suit l’avancement etape par etape, avec un bouton d’arret ; a la
fin, un rapport donne pour chaque etape son issue et sa duree.

Une etape en echec **n’interrompt pas** la chaine : le rapport distingue
`reussie` / `echec` / `sautee` / `annulee`. « Trois sautees faute de
configuration » ne doit pas se lire « trois en echec ».

L’ordre n’est pas cosmetique — il encode ce qui alimente quoi :

| \# | Etape | Pourquoi la |
|----|----|----|
| 1 | Indicateurs | toutes les vues les lisent |
| 2 | Accessibilite — correction LiDAR | l’analyse consomme le reseau corrige des qu’il existe |
| 3 | Accessibilite |  |
| 4-6 | Desserte, typage, integrite | typage et controle lisent le cache du moteur |
| 7 | reGeneration — annees moyenne / canicule | **determine** les annees que le gel et le moteur consomment |
| 8-9 | reGeneration — precipitations, temperature (E-OBS) | bornees par les annees ci-dessus |
| 10 | reGeneration — gel R7 | enrichit le resultat courant |
| 11 | reGeneration — moteur |  |
| 12 | Sante — surveillance rapide | son ingest remplit le cache Sentinel-2 |
| 13-14 | Sante — FORDEAD, RECONFORT | tous deux lisent ce cache |
| 15 | Perspective IA | synthese + les 12 commentaires de famille en une passe |
| 16 | Plan d’actions IA | se construit sur les commentaires que (15) vient d’ecrire |

**Choix d’architecture.** L’orchestrateur ne lance aucun moteur lui-meme
: il poste `app_state$pipeline_request` et le module proprietaire repond
sur `app_state$pipeline_answer`. Chaque moteur est un `ExtendedTask`
dont les arguments viennent des inputs de son onglet (moteurs coches,
buffer, reseau corrige, periode S2) ; un orchestrateur qui les
appellerait directement devrait tout redupliquer et divergerait des
qu’un onglet gagne une option. Le corps de chaque observer de bouton est
donc extrait en fonction locale, appelee par le bouton **et** par la
chaine — aucun bloc duplique.

**Le piege de l’aller-retour client, rencontre trois fois.** Plusieurs
etapes publient leur resultat par `updateNumericInput()` / `renderUI()`,
qui ne remontent au serveur qu’apres un aller-retour navigateur :
l’etape suivante y lirait encore la valeur precedente. Trois valeurs
sont donc passees en argument explicite plutot que relues dans les
champs :

- les annees moyenne / canicule, prises sur `eobs_task$result()` — sans
  quoi le moteur reGeneration aurait tourne sur les defauts codes en dur
  (2018 / 2022), **sans que rien ne le signale** ;
- `use_corrected`, calcule depuis `corrected_available()` (qui lit le
  disque) — sans quoi l’analyse d’accessibilite serait partie sur le
  reseau brut apres deux a trois heures de correction devenue inutile ;
- le profil expert des generations IA.

`NULL` conserve partout le comportement exact des boutons manuels.

**Le mode de defaillance a connaitre.** Tout chemin de code qui a
reconnu une requete DOIT repondre. Un module qui se tait bloque la
chaine sur son etape, sans rien afficher. Les gardes internes (pas de
zone monitoring, pas de cle API, lecture seule) faisaient exactement
cela : la fonction de lancement sortait tot, aucune tache ne demarrait,
personne ne repondait. Les seize branchements testent desormais la
valeur de retour du lancement et repondent `sautee` quand il n’a pas eu
lieu. Les deux generations IA rendaient meme `TRUE` en dur — une
perspective jamais generee aurait ete rapportee « reussie ».

**Tests.** 74 sur `service_pipeline.R`, sans Shiny : ordre du registre,
reponse tardive qui ne doit ni ecraser l’etape suivante ni decaler le
curseur, reponse d’un run annule puis relance, `sautee` distinguee de
`echec`, annulation. Plus un test qui verifie que **chaque etape
declaree a un ecouteur** dans le module annonce — le filet contre
l’etape orpheline qui bloquerait la chaine. Verifies par mutation.

#### Restent hors chaine

Optimisation, OSM et detection (panneaux d’analyse annexes de la
desserte), RVT et pre-build CVAT (preparation d’annotation).

## nemetonshiny 0.142.3 (2026-08-28)

#### Fixed — La carte UGF restait vide au premier passage sur son sous-onglet

Passer de « Carte cadastrale » à « Carte UGF » n’affichait ni les
tènements ni les UGF ; il fallait aller sur « Tableau UGF » puis revenir
pour que la carte se peuple.

`output$ug_map` était **la seule des six cartes leaflet de l’app à
rester suspendue** quand son onglet est caché (`suspendWhenHidden` vaut
`TRUE` par défaut). « Carte UGF » étant un sous-onglet non-défaut, la
carte n’existe pas encore côté client au moment où l’observer de dessin
émet ses `leafletProxy()` — et leaflet **jette silencieusement** les
messages adressés à une carte absente du DOM
(`Couldn't find map with id ug-ug_map` dans la console du navigateur).
Après un aller-retour par « Tableau UGF », la carte existe et le
redessin déclenché par la navigation s’applique : d’où le contournement
que l’utilisateur avait trouvé.

Le repo documentait déjà ce piège pour les cinq autres cartes — cf.
`mod_monitoring_fordead_map.R` : « peut rester suspendu / s’initialiser
à taille 0 → clics et leafletProxy inopérants ». `mod_ug` posait
l’option sur son tableau et ses deux compteurs, mais avait oublié sa
carte. Le coût est nul : ce `renderLeaflet` ne produit qu’une carte vide
(fond de plan, contrôle de couches, barre de dessin) ; les polygones
restent gouvernés par la garde de visibilité de la v0.142.2 et ne sont
toujours pas dessinés onglet fermé.

Le test **intercepte l’appel réel** à `outputOptions()` plutôt que de
grepper le fichier source : `outputOptions(output, "ug_map")` ne répond
rien sous `testServer()`, et un test textuel passerait sur un appel
commenté (vérifié par mutation).

> Part de responsabilité de la v0.142.2, honnêtement : la garde de
> visibilité livrée alors n’a pas créé cette course, mais elle l’a
> vraisemblablement rendue systématique. Auparavant l’observer de dessin
> tournait à chaque invalidation de `projet_ug`, ce qui multipliait les
> occasions qu’un envoi tombe après la création de la carte ; la garde
> les réduit au seul bump de navigation. Non vérifié par la mesure — les
> tentatives E2E n’ont pas abouti (chromote ne parvenait plus à se
> connecter à l’app de test).

#### Changed — Brief cœur : `resolve_project_chm()` ignore `cache/layers/opencanopy/`

`specs/BRIEF-nemeton-resolve-chm-opencanopy.md`. Le résolveur du cœur
sonde `cache/layers/chm/` sous le label « Open-Canopy CHM », alors que
`download_chm_opencanopy()` écrit dans `cache/layers/opencanopy/` : le
CHM du projet est invisible et les appelants travaillent sans modèle de
hauteur, en silence. Deux modules de l’app ont déjà dû contourner le
même défaut (`service_marculus.R`, puis `mod_sampling.R` en v0.142.2).

Le brief signale deux pièges que l’implémentation naïve manquerait : un
candidat sans `file` mosaïquerait en VRT les deux orthophotos et les
quatre indices spectraux qui cohabitent dans ce répertoire ; et les
nouvelles entrées doivent atterrir **après** `"LiDAR HD MNH"`, la liste
actuelle plaçant `cache/layers/chm` en tête alors que le LiDAR local est
la meilleure source (ADR-007).

Il porte aussi l’entrée `PLAN.md` de la v0.142.2, que cette session ne
peut pas écrire côté cœur (règle 12).

## nemetonshiny 0.142.2 (2026-08-28)

#### Fixed — Le chargement d’un projet récent reconstruisait sept fois la même géométrie UGF

Cliquer sur un projet récent (mesuré sur Couchey : 75 UGF, 223
tenements) laissait la boucle Shiny bloquée une dizaine de secondes
entre le clic et l’affichage des parcelles cadastrales, la notification
« Projet chargé » comprise (mesure consolidée plus bas).

Le chargement lui-même n’y était pour rien : `load_project()` rend la
main en ~280 ms et la portion synchrone de l’observer en ~440 ms. Le
profilage Rprof du thread principal a montré la vraie cause — **sept
reactives indépendantes appellent `ug_build_sf()` dans le même flush** :
`ug_sf_4326` (mod_action_plan), `units_sf` (mod_desserte,
mod_accessibility, mod_sampling, mod_regeneration, via
`.resolve_project_aoi_2154`), `ugf_sf_r` (mod_monitoring_pixel_map) et
le rendu carte de mod_ug. Leurs sorties portent
`suspendWhenHidden = FALSE`, donc elles se rendent même onglet fermé.
Chaque appel refait un `st_make_valid()` + `st_union()` PAR UGF : ~3 s
pièce, sept fois de suite, sur le thread unique.

`ug_build_sf()` est pure — son résultat ne dépend que de `projet$ugs` et
`projet$tenements`. Elle est désormais mémoïsée, avec pour clé le **hash
du couple (ugs, tenements)** et non l’id du projet : toute mutation du
domaine (réaffectation d’un tenement, renommage ou scission d’UGF,
migration de schéma) change le hash et invalide l’entrée, sans qu’aucun
appelant ait à purger quoi que ce soit. Le hash coûte 0,4 ms contre 2950
ms de reconstruction. Cache borné à trois entrées.

Dans l’app : un recalcul, sept lectures de cache. Mesure de bout en bout
consolidée pour les trois correctifs de ce cycle : voir plus bas.

Trois tests verrouillent le comportement (`test-domain_ug.R`), dont un
qui **compte les reconstructions réelles** via un mock de
`.ug_build_sf_impl()` : comparer deux résultats d’une fonction
déterministe ne prouverait rien sur le cache (vérifié par mutation —
cache neutralisé, le test échoue).

#### Fixed — La géométrie UGF était reconstruite tenement par tenement

Deuxième volet du même chemin critique. `ug_geometry()` faisait un
`st_make_valid()` **par UGF**, soit 75 appels sur ~3 tenements chacun là
où un seul appel sur les 223 fait le même travail. Les opérations `sf`
paient un coût fixe par *appel* — aller-retour R ↔︎ GEOS/s2, relecture
des paramètres du CRS — qui domine largement le coût par géométrie sur
de petits lots : **695 ms en 75 appels contre 97 ms en un seul**. Même
piège que `st_area()` en boucle.

La dissolution passe par un nouveau `.ug_geometries()` qui valide tout
le projet en une passe ; `ug_geometry()` en devient le cas à un élément
et garde sa signature. `ug_build_sf()` : **2988 ms → ~950 ms**, et
toujours une seule fois grâce au cache du volet précédent.

Équivalence vérifiée contre l’implémentation d’origine sur le projet
Couchey : 75/75 UGF géométriquement identiques (`st_equals`), différence
symétrique nulle par paire, attributs et CRS identiques, écart de
surface 3 × 10⁻⁷ m².

#### Fixed — Le fallback planaire s2 bavardait dans la console R

Les blocs « Spherical geometry (s2) switched off » / « although
coordinates are longitude/latitude, st_union assumes that they are
planar » / « switched on » qui défilaient au démarrage venaient de ce
même chemin : sur les 75 UGF de Couchey, **une seule** a des sommets
auto-tangents que s2 refuse de dissoudre, et `ug_geometry()` bascule
alors sur GEOS planaire. La bascule est délibérée et sans effet sur le
résultat — `sf_use_s2()` émet simplement un
[`message()`](https://rdrr.io/r/base/message.html) à chaque changement
d’état global.

Ce bruit n’apprenait rien à l’utilisateur et se répétait à chaque appel
de `ug_build_sf()` (donc sept fois par chargement de projet, avant le
cache). Il est désormais muselé à la source (règle stricte 9 : pas de
[`message()`](https://rdrr.io/r/base/message.html) en prod). L’état de
`sf_use_s2()` reste restauré à la sortie. Mesure après correctif : zéro
message émis par un `ug_build_sf()` complet.

#### Fixed — La carte UGF se dessinait pendant que son onglet était fermé

Le rendu des tenements de `mod_ug` passe par `leafletProxy()` dans un
`observe()` — que rien ne suspend quand l’onglet est caché. Or leaflet
**jette silencieusement** les polygones envoyés à une carte absente du
DOM, ce que le module documentait déjà : son observer de re-zoom les
redessine à l’ouverture de l’onglet via `rv$redraw_counter`.

Ce travail était donc intégralement perdu — mais payé sur le thread
unique, dans le flush même qui doit afficher les parcelles cadastrales :
**2 × 370 ms** au chargement d’un projet récent. Le dessin est
maintenant conditionné à la visibilité du sous-onglet (et non à un
drapeau « déjà ouvert » : si l’onglet est affiché quand les données
arrivent, on dessine tout de suite). Deux tests verrouillent les deux
moitiés de la garde, vérifiés par mutation dans les deux sens.

#### Mesure de bout en bout des trois correctifs ci-dessus

Chrome piloté, du clic sur le projet récent à l’apparition des parcelles
cadastrales, sur Couchey (75 UGF, 223 tènements). Trois exécutions par
configuration, machine par ailleurs au repos, code de référence
réinjecté par
[`assignInNamespace()`](https://rdrr.io/r/utils/getFromNamespace.html)
pour que les deux configurations partagent tout le reste :

| Configuration | Mesures (s)           | Médiane    |
|---------------|-----------------------|------------|
| Avant         | 13,67 / 12,68 / 13,16 | **13,2 s** |
| Après         | 5,11 / 5,61 / 5,10    | **5,1 s**  |

Soit **2,5×**, avec une dispersion de ±0,5 s.

> Un chiffre de « 29,5 s » a circulé en cours de session : il provenait
> d’une exécution **sous
> [`Rprof()`](https://rdrr.io/r/utils/Rprof.html)** (échantillonnage à
> 20 ms) et sur une machine chargée, deux biais qui gonflent la mesure.
> Les runs isolés de ce type variaient de 6,6 à 9,7 s côté « après » —
> c’est ce qui a motivé le passage à un banc répété plutôt qu’à un run
> unique. Les mesures unitaires citées plus haut (`ug_build_sf`,
> `st_make_valid`, nombre d’appels) sont, elles, prises hors profileur
> et reproduites.

#### Fixed — « Générer les placettes » échouait sur tout projet dont le MNT est en degrés

`create_sampling_plan(): Stratification-valid candidate pool (0) is below n_base (88). 2108 of 2108 candidates fell on NA pixels of the CHM / MNT rasters.`
— le message accusait la couverture des rasters ; la cause était une
**unité**.

`prep_sampling_raster()` compare la résolution du raster à
`target_res_m = 5`, en mètres. Rien ne garantissait que le raster soit
métrique : `resolve_project_dem()` rend le `cache/layers/dem.tif` de
Couchey en EPSG:4326, dont la résolution vaut 0,00025 **degré**. La
règle `cur_res < target_res_m` était donc toujours vraie et le facteur
d’agrégation valait `round(5 / 0,00025)` = **20 003** : le MNT sortait
de la fonction en **une seule cellule** (118 × 318 → 1 × 1). Tous les
candidats tombaient ensuite sur du NA. Le buffer de 200 souffrait du
même flou d’unité.

La fonction aligne désormais le raster sur le CRS de la zone
(Lambert-93, métrique) avant tout raisonnement en mètres — ce dont le
cœur a de toute façon besoin, puisqu’il calcule le TPI avec
`terra::focalMat(mnt, d = 100)`, où 100 s’exprime dans les unités du
CRS. Elle sort de `mod_sampling_server()` en `.prep_sampling_raster()` :
elle ne porte aucun état Shiny et son contrat d’unités est précisément
ce qui devait être testé.

La comparaison de CRS utilise `==` (sémantique) et non
[`identical()`](https://rdrr.io/r/base/identical.html), qui compare
aussi le libellé `$input` — un raster déjà en Lambert-93 mais décrit «
RGF93 v1 / Lambert-93 » plutôt que « EPSG:2154 » aurait été reprojeté à
chaque appel, pour rien et en resamplant.

Vérifié sur Couchey : le MNT sort en EPSG:2154, 169 × 302 à 20 m, 48 292
cellules utiles, et le plan se génère (GRTS). Quatre tests, vérifiés par
mutation.

#### Fixed — Le CHM Open-Canopy du projet était ignoré par le plan d’échantillonnage

Même écran, défaut distinct.
[`nemeton::resolve_project_chm()`](https://pobsteta.github.io/nemeton/reference/resolve_project_layers.html)
sonde `cache/layers/chm/`, alors que `download_chm_opencanopy()` dépose
ses livrables dans `cache/layers/opencanopy/`. Sur Couchey, un CHM
parfaitement exploitable — EPSG:2154, 0,2 m, hauteurs jusqu’à 32 m —
était donc invisible et le plan tirait **sans strate de hauteur**, en
silence.

`service_marculus.R` avait déjà rencontré et traité ce cas pour la
segmentation des houppiers. Son helper est repris ici plutôt que
dupliqué, et renommé `.project_chm()` / `.chm_exploitable()` — ce n’est
pas un helper Marculus : il sert les deux appelants qui ont besoin du
meilleur modèle de hauteur disponible, LiDAR HD prioritaire, Open-Canopy
en repli, chaque candidat devant porter de la hauteur.

Le plan de Couchey passe de « erreur bloquante » à 112 placettes
stratifiées hauteur × topographie.

> Cause racine côté cœur, **non corrigée ici** (règle 12 : ce dépôt
> n’écrit pas dans `nemeton`) : le résolveur devrait connaître
> `cache/layers/opencanopy/`. Le contournement applicatif ci-dessus
> tient sans lui.

## nemetonshiny 0.142.1 (2026-08-27)

#### Changed — le plancher cœur passe à 0.192.0, et l’icône « fiche » devient garantie

`nemeton 0.192.0` est publiée (tag `v0.192.0`, `main` du cœur à
`7c9714c`) : les colonnes `doc_url` / `doc_lang` de `indicator_labels()`
existent désormais dans une release stable.
`Imports: nemeton (>= 0.189.0)` → `(>= 0.192.0)`.

Ce n’est pas un bump « pour suivre » : la v0.142.0 consommait déjà cette
API, mais contre un cœur antérieur elle ne trouvait rien et l’icône
restait invisible — la fonctionnalité était livrée sans être
atteignable. Le plancher transforme ce silence en garantie.

**Les tests n’ont plus de skip de version.** Les trois
`skip_if_not("doc_url" %in% names(ind))` de `test-mod_family-doc-icon.R`
deviennent des `expect_true()`. Un cœur sans ces colonnes n’étant plus
installable, un test qui se saute silencieusement n’aurait plus rien à
excuser : il masquerait une installation cassée au lieu de la signaler.

#### Le cœur n’a pas livré une fiche, il en a livré 41

Le brief annonçait « aujourd’hui un seul indicateur a une fiche : C1 ».
`nemeton 0.192.0` en documente en fait **les 41**, des douze familles,
chacune avec sa vignette pkgdown présente (vérifié : 41 déclarations, 41
`.Rmd`). L’icône apparaît donc sur **chaque** indicateur, pas seulement
sur C1 — et **sans une ligne de code modifiée** dans l’app. C’était tout
l’intérêt de ne rien câbler sur C1 : la livraison massive du cœur est
absorbée telle quelle.

**Un test avait pourtant figé la liste, et il a rougi.** L’exemple du
brief prenait C2 comme cas négatif
(`expect_null(get_indicator_doc("C2"))`), ce que le même brief
interdisait deux paragraphes plus loin — « le test ne doit pas figer la
liste des indicateurs documentés \[…\] sinon il tombera au rouge à la
première fiche ajoutée, pour une bonne nouvelle ». C’est exactement ce
qui s’est produit. Le cas négatif porte désormais sur des codes que le
cœur ne connaît pas (`"unknown_indicator"`, `"ZZ"`), les seuls stables :
tout vrai code d’indicateur est susceptible de gagner une fiche.

#### Ce qui ne change PAS — les gardes défensives restent

J’avais annoncé leur retrait comme corollaire du bump. C’était une
erreur de lecture, corrigée ici plutôt que propagée :

- **Le test de longueur sur `doc_url` dans `doc_icon()` reste.** Sa
  raison n’a jamais été seulement le cœur ancien. Il protège la *forme*
  de `row` : une tranche vide (`ind[ind$code == "ZZ", ]`, un code
  inconnu) rend `character(0)`, et `is.na(character(0))` vaut
  `logical(0)`, qu’un `if` refuse. Ce cas ne dépend d’aucune version du
  cœur. `doc_icon()` étant documentée comme acceptant une ligne de
  `indicator_labels()` telle quelle, le retirer aurait été une
  régression déguisée en nettoyage.
- **`pick()` reste** dans `.build_indicator_families()` : c’est le
  helper générique déjà employé par `bilingual()`, pas une précaution
  ajoutée pour les fiches. L’en écarter pour les seules colonnes `doc_*`
  aurait introduit une incohérence.

Seuls les commentaires qui justifiaient ces deux gardes par « cœur \<
0.192.0 » sont réécrits : la raison invoquée était devenue fausse, la
garde ne l’est pas.

## nemetonshiny 0.142.0 (2026-08-27)

#### Added — Une icône « fiche » à côté du « i », pour les indicateurs documentés

Spec 052 côté cœur (`brief-nemetonshiny.md`). Dans l’onglet **Familles
d’indicateurs**, chaque indicateur porte déjà un « i » qui ouvre son
infobulle. Les indicateurs qui disposent d’une **fiche longue** — une
vignette pkgdown du cœur — gagnent une seconde icône juste à côté, qui
l’ouvre dans un nouvel onglet. Un seul indicateur en a une aujourd’hui,
**C1 — Biomasse carbone**.

**Rien n’est câblé sur C1.** Ni l’URL, ni la liste des indicateurs
documentés, ni la langue des fiches ne sont écrites ici : les quatre
viennent des colonnes `doc_url` / `doc_lang` / `doc_url_fr` /
`doc_url_en` que
[`nemeton::indicator_labels()`](https://pobsteta.github.io/nemeton/reference/indicator_labels.html)
expose depuis la v0.192.0, lues par `.build_indicator_families()` comme
le sont déjà libellés et infobulles. Le jour où le cœur publie une
deuxième fiche, l’icône apparaît sans qu’on touche à l’app — et c’est
aussi pourquoi les tests vérifient le *mécanisme* sur C1 (documenté) et
C2 (non documenté) plutôt qu’un décompte de fiches, qui rougirait à la
première bonne nouvelle.

**La fiche peut être servie dans l’autre langue, et l’interface le
dit.** Quand elle n’existe pas dans la langue courante, le cœur rend
l’autre plutôt que rien — une fiche dans la mauvaise langue vaut mieux
que pas de fiche. C’est le cas de C1 aujourd’hui : en anglais,
l’infobulle du lien se lit *« Open the detailed fact sheet (new tab) (in
French) »*. La mention disparaîtra d’elle-même le jour où la traduction
sera écrite côté cœur.

Trois clés i18n (`indicateur_fiche_ouvrir`, `langue_fr`, `langue_en`),
un `<a target="_blank" rel="noopener noreferrer">` — la fiche est
longue, l’ouvrir en place perdrait l’état du calcul en cours.

**Le plancher `Imports: nemeton` reste à 0.189.0.** La release cœur
0.192.0 n’est pas encore publiée ; épingler dès maintenant rendrait
l’app non-installable. Sur un cœur antérieur, `doc_url` n’existe pas,
aucune entrée n’est construite et l’icône ne s’affiche simplement pas —
l’absence de fiche est la condition d’affichage, pas une erreur. Deux
gardes tiennent ce cas : le test de longueur sur `doc_url` dans
`doc_icon()` (sans lui, `is.na(NULL)` rend `logical(0)`, qu’un `if`
refuse) et le repli en `NA` de `pick()` côté config.

**Un piège à connaître en recette** : `doc_url` est déjà correcte avant
que la PR cœur ne soit mergée, mais la page pkgdown n’est déployée qu’au
push sur `main` du dépôt cœur. Tant que ce merge n’a pas eu lieu, le
lien mène à un 404 transitoire.

## nemetonshiny 0.141.1 (2026-08-27)

#### Fixed — Un douzième test d’arbre source rendait encore R-CMD-check rouge

`test-indicator-families-defork.R` lisait `../../R/app_config.R` en
direct. `R/` ne survit pas à l’installation : sous `R CMD check`, les
tests tournent depuis `<pkg>/tests/` et
[`readLines()`](https://rdrr.io/r/base/readLines.html) échoue sur «
cannot open the connection ». Le passage en `helper-sources.R` livré en
v0.140.1.9001 avait traité onze fichiers et manqué celui-là — il
suffisait à lui seul à faire échouer le job `R-CMD-check` de `main` sur
la release v0.141.0, pendant que la suite locale et le job `tests`
(arbre source) annonçaient 12 566 PASS.

Même remède que les onze autres : `chemin_source()` +
`skip_sans_sources()`. Le test s’exécute en local, saute sous le paquet
installé.

## nemetonshiny 0.141.0 (2026-08-27)

Jalon : le cycle dev 0.140.1.9001 → .9004 est consolidé ici. Le MINOR
vient du retour au cœur du rattachement du reliquat (brief cœur
v0.189.0) ; le reste est correctif.

#### Changed — Le rattachement du reliquat retourne au cœur

Implémente `briefs/vers-nemetonshiny/2026-08-26-cœur-v0.189.0.md`.
`Imports: nemeton (>= 0.189.0)`.

La règle livrée en v0.140.0 — chaque bout de parcelle cadastrale sans
numéro rejoint la parcelle forestière avec laquelle il partage la plus
longue frontière, une parcelle sans voisin devient sa propre UGF — vit
désormais dans `croiser_parcelles_onf(rattacher_reste = TRUE)`. L’app la
portait faute de mieux, en écart assumé à sa propre règle « aucune
logique métier » ; elle est rendue. `.onf_rattacher_reste()` et
`.onf_singleparts()` disparaissent.

Le cœur signale au passage un piège que mon implémentation frôlait : sur
un mélange POLYGON/MULTIPOLYGON, `sf::st_cast("POLYGON")` ne garde que
le **premier** polygone de chaque multipartie, sans erreur ni
avertissement — 13,74 ha sur 50,34 évaporés dans sa première écriture.
Le passage par MULTIPOLYGON d’abord est obligatoire.

**La part forestière change de source.** Elle était lue sur la table de
croisement (`surface_ha` et `hors_ugf`) ; avec le rattachement, plus
aucune ligne ne porte `hors_ugf = TRUE` et la table ne peut plus dire
quelle part d’une parcelle était numérotée. Elle est maintenant mesurée
**en amont**, en intersectant directement cadastre et parcellaire — ce
qui est aussi plus juste : la table de croisement a subi le calage et
l’absorption des échardes, qui déplacent de la surface pour des raisons
étrangères à la couverture forestière.

Le message « X ha de votre sélection hors forêt publique » décrivait une
situation qui n’existe plus. Il dit maintenant ce que le rattachement
**a fait** : « X ha non numérotés par le parcellaire ONF ont rejoint les
parcelles forestières voisines ».

#### Fixed — Les houppiers retrouvent leur emprise et leur résolution

Le contournement de v0.140.0 — `aoi = NULL` et `max_cells = 5e6` forcé —
était le seul chemin mesuré comme fonctionnel, faute de connaître la
cause. Le cœur matérialise désormais le raster lui-même
(`nemeton 0.189.0`) : l’appel redevient normal, avec emprise, et sans
budget de cellules imposé. On récupère les 0,50 m au lieu de 2 m, et la
segmentation cesse de porter sur 1 169 ha de dalles pour 637 ha de
parcelles.

#### Added — S3 population : la grille INSEE est câblée

`load_insee_population_source()` entre dans le résolveur de couches, au
même titre que `bdforet` ou `roads`. Sans elle, S3 restait `NA` partout
— voulu depuis `nemeton 0.187.0`, qui ne fabrique plus aucune valeur :
l’ancien chemin « proxy » rendait `surface_du_tampon × 100 hab/km²`, un
nombre qui variait plausiblement avec la taille de l’unité et passait
donc pour une mesure.

Le câblage tient en deux points, et le second est celui qui décide : la
couche est déclarée et téléchargée comme les autres, **et** la grille
est passée à `indicateur_s3_population()` par injection nommée. Le
dispatcher du cœur filtre les arguments sur les formals de la fonction
cible, or celle-ci déclare `population_grid` mais ni `layers` ni `...` :
sans cette injection la grille ne l’atteint jamais et S3 reste `NA`, en
silence.

Le cache national du cœur (`~/.cache/nemeton/insee/`, ~52 Mo, une fois
par machine) porte la grille entière ; le cache projet reçoit l’extrait
découpé, pour qu’un recalcul ne relise pas 52 Mo afin d’y retailler les
mêmes cellules.

S3 change aussi de grandeur côté cœur — une **densité** (hab/km² dans 5
km) au lieu d’un effectif, sur échelle logarithmique. L’ancienne
normalisation saturait à 10 000 habitants quand Couchey en compte 46 110
: 100/100 pour une bourgogne rurale, et pour presque toute forêt
française.

#### Fixed — L’export Marculus partait sans desserte quand seule l’Accessibilité avait tourné

`.marculus_desserte()` ne lisait que le cache de l’onglet Desserte
(`cache/desserte/*.gpkg`). Un projet dont le réseau vient de l’onglet
Accessibilité — même acquisition
[`foretaccess::acquire_desserte()`](https://pobsteta.github.io/foretaccess/reference/acquire_desserte.html),
rangée dans `cache/accessibility/accessibilite.gpkg` — n’a jamais ce
répertoire : la fonction rendait `NULL`, `marculus_write_action_gpkg()`
n’écrivait alors aucune table `desserte`, et l’opérateur ouvrait sur son
téléphone une couche vide alors que le réseau était sur le disque.
Constaté sur le projet Fordead, dont la couche `desserte` de
l’Accessibilité porte 1 748 tronçons.

L’Accessibilité sert désormais de **repli** — lue seulement quand les
quatre couches de l’onglet Desserte ne donnent rien. Repli et non union
: quand les deux onglets ont tourné, ils redisent la même BD TOPO, celle
de l’onglet Desserte en plus corrigée ; les cumuler doublerait le réseau
sur le téléphone. La lecture d’une couche est sortie en
`.marculus_read_desserte()`, partagée par les deux sources, ce qui donne
au repli la reprojection en 4326 et la colonne `nom` absente traitées
comme ailleurs.

#### Fixed — La notification du moteur reGénération oubliait la phase au pire moment

`.regen_read_phase()` jetait tout `engine_status.json` vieux de plus de
2 min, et la notification bas-droite retombait alors sur « Moteur
reGénération en cours… ». Or le cœur n’émet qu’**un** événement par
année ERA5 (`.rsen_moyenne_categorie()`), puis télécharge douze mois
auprès de Copernicus sans un mot — mesuré à 1 h 36 pour l’année 2020 du
projet Fordead, ~8 min par mois. La phase réelle était donc effacée
précisément pendant le plus long moment du run, celui où l’on se demande
si quelque chose tourne encore.

La lecture ne juge plus : elle porte l’âge de la dernière écriture
(`stale_s`), et le libellé dit le silence au lieu de le cacher — «
Microclimat — étés canicule 2022 (1/1) — dernier signe de vie il y a 27
min ». Le seuil de 2 min est conservé, mais il déclenche un aveu, plus
un oubli. La protection contre une phase fantôme d’un run précédent ne
tenait de toute façon pas à cette péremption : `engine_status.json` est
effacé au lancement et en fin de tâche, et le poll est gardé par
`rv$engine_running`.

#### Added — Compteur de mois ERA5 (en attente du cœur)

`regen_expo:era5_mois` est mappé et affiché — « Microclimat — étés
canicule 2022 — mois 3/12 ». Chaque morceau du libellé est optionnel :
tant que le cœur n’émet pas cet événement, la branche est morte et rien
ne change. Le brief cœur correspondant est
`specs/BRIEF-nemeton-era5-progression-mensuelle.md`, qui demande aussi
la reprise d’un cache ERA5 partiel — aujourd’hui un run tué au mois 7
rend l’année entière irrécupérable, `mcera5::request_era5()` refusant un
`.zip` déjà présent.

#### Fixed — R-CMD-check était rouge depuis trois jours, pour une raison mécanique

Douze runs consécutifs en échec sur `main` du 23 au 26 août, pendant que
la suite locale annonçait 12 510 PASS. Onze tests lisent l’**arbre
source** — `R/mod_ug.R`, `CLAUDE.md`, `inst/app/www/css/custom.css` —
via `test_path("..", "..", ...)`, sans garde. En local
[`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
les trouve ; sous `R CMD check` les tests tournent depuis le paquet
installé, où `../../R/` ne mène nulle part, et
[`readLines()`](https://rdrr.io/r/base/readLines.html) échoue sur
*cannot open the connection*.

Un helper nomme le motif une fois plutôt que de le recopier treize fois,
et il distingue deux situations qui ne se valent pas :

- **`inst/` survit à l’installation**, sous un autre chemin :
  `chemin_inst()` interroge
  [`system.file()`](https://rdrr.io/r/base/system.file.html) d’abord,
  donc le test **s’exécute** en CI au lieu d’y être sauté.
- **`R/` et la racine du dépôt ne survivent pas** :
  `skip_sans_sources()` saute, faute de mieux. Un test sauté vaut mieux
  qu’un test rouge, mais il ne vérifie plus rien là-bas — c’est le prix
  d’un test d’arbre source, payé sciemment.

Le test du helper lui-même a d’abord été écrit avec
`expect_error(..., class = "skip")` : le skip se **propage** et sautait
le test, sans évaluer une seule assertion. Réécrit en attrapant la
condition.

## nemetonshiny 0.140.1 (2026-08-26)

#### Fixed — Un test ne parsait plus, et ma vérification ne le voyait pas

`test-parcelles-csv.R` portait `grepl("^\s*#", ...)` au lieu de
`grepl("^\\s*#", ...)` : en R, `"\s"` n’est pas une séquence
d’échappement valide, et le fichier entier cessait d’être analysable.
R-CMD-check l’a vu,
`Error: '\s' is an unrecognized escape in character string`.

**Ce qui m’a échappé, et qui compte plus que la coquille** : je filtrais
la sortie de la suite sur `[failure]` et `[error]`. Un fichier qui ne
*parse* pas n’apparaît sous aucune des deux étiquettes — il est
simplement absent du compte. Ma vérification annonçait donc « 0 échec »
sur une suite dont un fichier n’avait pas été exécuté du tout.

Vérifié cette fois-ci sur les **106 fichiers de test**, un
[`parse()`](https://rdrr.io/r/base/parse.html) chacun.

## nemetonshiny 0.140.0 (2026-08-26)

#### Changed — Une UGF est faite de parcelles cadastrales, et de rien d’autre

Règle posée par Pascal : le parcellaire ONF n’est pas un filtre, c’est
une **source d’étiquettes**. On le croise pour récupérer le numéro de
parcelle forestière, puis on le jette. Ce qui fait foi, c’est le
cadastre — les UGF sont des regroupements, des découpes ou des parcelles
cadastrales entières, et **rien d’une parcelle cadastrale n’est jamais
écarté**.

L’UGF « Hors forêt publique » disparaît. Ses 49,68 ha à Couchey
n’étaient pas hors forêt : c’étaient des layons, des routes, les
interstices entre parcelles forestières adjacentes et le jeu de
numérisation le long des limites — de la forêt que le parcellaire ONF
n’avait simplement pas numérotée.

**Chaque bout rejoint la parcelle forestière avec laquelle il partage la
plus longue frontière.** Longueur, jamais surface ni distance : un layon
qui longe la parcelle 3 sur 400 m et effleure la 4 par un coin
appartient à la 3. Un contact ponctuel n’est pas un voisinage.

L’alternative « tout à l’UGF dominante » a été écartée sur mesure, pas
par principe. Sur `212000000A0036` — **une** parcelle cadastrale qui
porte **28** parcelles forestières — la dominante absorberait 10,89 ha
de bandes situées à l’autre bout de la parcelle, grossissant de 77 % sur
des terrains qu’elle ne touche pas. La règle du voisinage répartit ces
mêmes bandes entre 6 UGF.

Le reliquat est d’abord **éclaté en parties simples** : le cœur le rend
fusionné en une ligne par parcelle, et à cette granularité « le voisin »
n’a pas de sens.

Sur Couchey (21 parcelles, parcellaire ONF réel) :

|                                   | Avant                      | Après         |
|-----------------------------------|----------------------------|---------------|
| UGF                               | 75                         | **74**        |
| dont « Hors forêt publique »      | 1 (72 tènements, 49,68 ha) | **0**         |
| Tènements                         | 223                        | **165**       |
| Surface totale                    | 535,13 ha                  | **535,13 ha** |
| Écart de surface **par parcelle** | —                          | **0 m²**      |

Une parcelle du CSV qu’aucune parcelle forestière ne touche garde **sa
propre UGF**, nommée par sa référence cadastrale — jamais versée dans un
fourre-tout, qui ferait une unité de gestion qui n’en est pas une.

#### Changed — L’import CSV ne purge plus rien

Un CSV liste la forêt : ses parcelles **sont** la forêt, toutes. En
supprimer contredirait le fichier que l’utilisateur vient de fournir. Le
réglage « Supprimer les parcelles » reste offert au bouton ONF, où la
sélection est faite à la main sur la carte et peut déborder.

Ce qui réglait le défaut d’origine — une UGF « Hors forêt publique »
survivant à l’import — n’est plus la purge mais le rattachement. Rien
n’étant mis de côté, il ne reste rien à purger.

La purge lit désormais la part forestière **relevée pendant le
croisement** (`.onf_part_foret()`) et non plus l’UGF résiduelle, qui
n’existe plus.

#### Added — Le bloc « Calculs terminés » se replie comme les autres

Demande de Pascal. C’était le seul bloc du sidebar de Sélection qu’on ne
pouvait pas replier — et c’est celui qui porte le tableau des
indicateurs, donc le plus haut, celui qui repousse tout ce qui se trouve
dessous. Même en-tête cliquable, même chevron, ouvert par défaut :
replier reste un geste, pas un état initial.

#### Fixed — Les houppiers ne se calculaient sur aucun projet

Deux défauts indépendants, tous deux constatés sur le projet « Fordead »
dont le calcul d’indicateurs venait d’aboutir sans produire la moindre
couche houppier.

**Le mauvais modèle de hauteur était choisi.** La résolution ne
regardait que `cache/layers/opencanopy/` et prenait le premier fichier
existant. Or les quatre rasters Open-Canopy de ce projet sont **plats**
— toutes leurs valeurs entre 0 et 0,20 m — pendant que le MNH LiDAR HD
du même cache affiche une médiane de 20,7 m. La segmentation tournait
142 s pour rendre 0 houppier, en silence, à la fin de chaque calcul. La
résolution passe par
**[`nemeton::resolve_project_chm()`](https://pobsteta.github.io/nemeton/reference/resolve_project_layers.html)**,
le résolveur canonique — celui du plan d’échantillonnage — qui préfère
LiDAR HD à Open-Canopy. Plus un garde : un modèle de hauteur sans
hauteur n’en est pas un.

**lidR refuse un raster qui vit sur disque.** Segmenter une dalle isolée
le dit mot pour mot : *« Cannot segment the trees from a raster stored
on disk »*, et une reproduction minimale le confirme — le même CHM
synthétique segmente en mémoire et échoue dès qu’on le relit depuis un
GeoTIFF. C’est aussi pourquoi forcer l’agrégation marche :
[`terra::aggregate()`](https://rspatial.github.io/terra/reference/aggregate.html)
rend son résultat en mémoire.

Le `st_crs(x) == st_crs(y) is not TRUE` que deux rapports ont pris pour
la cause en est un symptôme : lidR convertit un raster sur disque en
`RasterLayer`, et
[`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
d’un `RasterLayer` rend un proj4string là où un `SpatRaster` rend un WKT
propre. Les deux ne comparent plus égal, et le `st_crop()` interne de
lidR s’arrête là.

Contournement : passer le raster du résolveur **sans emprise**, avec
`max_cells = 5e6` au lieu du défaut 2e7. Mesuré sur Fordead (80 M
cellules, 637 ha), c’est le seul des quatre chemins essayés qui aboutit
— **224 614 houppiers en 870 s**, `h_max` médian 25,5 m, mis en cache
pour l’export Marculus. Le prix est double et assumé : la résolution
(0,50 m travaillé à 2 m, ce qui suffit pour pré-remplir la hauteur d’une
tige, où l’on veut l’apex au-dessus de la tige et non la forme du
houppier) et l’emprise (on segmente la dalle entière, chaque contexte
étant de toute façon découpé sur ses parcelles à l’export).

**Un cas reste inexpliqué et le brief le dit** : un raster croppé puis
agrégé à la main revient `inMemory = TRUE`, avec des CRS identiques
entre apex et modèle, et échoue quand même. Ni la mémoire ni le CRS n’en
rendent compte. Deux briefs déposés côté cœur ; le contournement partira
quand le cœur matérialisera le raster, et l’app retrouvera l’emprise et
les 0,50 m.

#### Fixed — Les messages de purge annonçaient un seuil qui n’était plus le sien

Le constat qui a ouvert tout ce lot : après un import CSV à Couchey, une
UGF « Hors forêt publique » subsistait — 72 tènements, 49,68 ha — sans
explication. La purge n’était pas en panne. Le seuil vaut **0 %**,
c’est-à-dire « ne retirer que ce que la forêt ne touche pas du tout »,
et les **21 parcelles du projet touchent toutes** de la forêt publique,
la plus faible à 5,05 %. Il n’y avait rien à prendre.

La bonne réponse n’était donc pas de purger davantage mais de
**rattacher** — c’est l’objet de ce lot. Reste de ce diagnostic : les
messages annonçaient « sous 10 % » **en dur**, la valeur d’un défaut qui
a changé depuis. Ils affichent le seuil réel, et les deux chemins qui
croisent le parcellaire rendent compte de la même façon.

## nemetonshiny 0.139.0 (2026-08-25)

#### Changed — Chaque indicateur est enregistré deux fois : brut et normalisé

Un indicateur répond à deux questions — « combien ? » dans son unité
propre, et « où cela situe-t-il cette UGF ? » sur 0–100. N’en garder
qu’une coûtait des deux côtés : chaque consommateur renormalisait à sa
façon, et l’écran montrait un NDVI de **0,227** à côté de 75 %
d’ancienneté comme si les deux échelles n’en faisaient qu’une.

La normalisation est celle du **cœur, par indicateur**
(`normalize_indicator()`), à bornes **absolues** : deux projets restent
comparables. Un min-max ferait de chaque projet son propre étalon, et le
même peuplement scorerait différemment selon ses voisins.

C’est aussi la fonction qu’emploie `create_family_index()` — et celle-là
**préfère les colonnes `_norm` quand elles existent**. Persister le
jumeau fait donc coïncider la valeur stockée et la valeur affichée, au
lieu de laisser deux vérités dériver. **Conséquence visible** : l’onglet
Familles d’indicateurs passe des valeurs brutes aux valeurs normalisées.

Seuls les indicateurs que le cœur **déclare** reçoivent un jumeau.
`normalize_indicator()` rend un indicateur inconnu **inchangé** ; écrire
cela en `_norm` serait un mensonge par omission — la colonne annoncerait
0–100 en portant des mètres ou des habitants, et la vue Famille la
préférerait au brut.

**Côté base** : `inst/sql/migration_006_indicateurs_norm.sql` (31
colonnes, idempotent). **À appliquer à la main** : les fichiers
`migration_00N.sql` ne sont pas joués par l’application, seul
`schema.sql` l’est. L’écriture devient donc **tolérante** à un schéma en
retard — sans ce filtre, `dbWriteTable(append = TRUE)` échouerait et
l’on perdrait *aussi* les valeurs brutes, pour une colonne d’appoint
manquante.

#### Changed — Un indicateur non calculé ne prend plus de colonne

Une colonne entièrement vide occupait une carte, une colonne du tableau
et une case du radar pour ne rien dire — et laissait croire à une mesure
**nulle** plutôt qu’à une mesure **absente**. Elle sort de la vue.

Les colonnes de **statut** des indicateurs écartés sont conservées :
sans elles, la raison de leur absence disparaîtrait avec eux, et le
bandeau explicatif n’aurait plus rien à lire.

#### Fixed — L’import CSV croisait mais ne purgeait pas

Implémente
`briefs/vers-nemetonshiny/2026-08-25-csv-purge-hors-foret.md`.
`onf_purger_hors_foret()` n’était appelée qu’à **une seule ligne de
toute l’application** — celle du bouton ONF. L’import CSV laissait donc
subsister l’UGF « Hors forêt publique » : 74 tènements, 50,15 ha sur les
535,59 ha de Couchey.

**Le correctif naïf aurait été faux**, et le brief le disait : la purge
retire des **parcelles**, pas seulement des tènements. `save_ug_data()`
seul les laisserait revenir au prochain chargement — le défaut payé en
v0.130.7. Le chemin CSV passe donc par `.onf_commit(with_parcels = …)`,
le même mécanisme testé que le bouton.

Le réglage vient du **projet**, pas d’une coche propre à ce chemin : il
vaut quel que soit ce qui crée les UGF. Mais l’utilisateur vient de
fournir ces parcelles dans son fichier — l’import **dit** donc ce qu’il
retire.

#### Fixed — Quatre défauts signalés sur capture

- Le bloc ONF des paramètres **n’avait pas de cadre** : `mt-3` au lieu
  du `mt-3 p-2 border rounded` de ses voisins.
- Des `<strong>` s’affichaient **tels quels** dans les infobulles.
  `info_popover()` n’interprète pas le HTML — les infobulles du dépôt
  sont du texte, et j’étais le seul à y avoir mis des balises.
- **L’import CSV ne rafraîchissait pas les sous-onglets de Sélection.**
  Il émet bien `restore_project`, mais les parcelles de `mod_home` sont
  une réactive **locale** que lui seul peut poser : la carte et la
  recherche de commune suivaient le signal, les sous-onglets qui lisent
  `parcels()` continuaient d’afficher le projet **précédent**. Relais
  ajouté, avec un test qui vérifie aussi qu’un signal sans parcelles ne
  vide pas l’écran.
- L’infobulle distingue enfin **deux découpes opposées** que son libellé
  confondait : écarter le parcellaire ONF hors cadastre n’est pas
  retirer les bouts de parcelle cadastrale hors forêt — ça, c’est la
  purge.

#### Vérifié sur données réelles

Sur Couchey, 218 tènements et 530 ha : **0 m² de tènement hors de sa
parcelle cadastrale**. L’UGF est bien une partie ou un regroupement de
parcelles cadastrales, jamais autre chose — le parcellaire ONF n’apporte
que le numéro de parcelle forestière et son groupe.

## nemetonshiny 0.138.1 (2026-08-23)

#### Changed — Les houppiers se calculent avec les indicateurs, plus au téléchargement

La segmentation coûte **173 s**, et borner l’emprise n’y change presque
rien (162 s sans) — la dalle est lue et ré-échantillonnée dans les deux
cas. Dans un `downloadHandler`, c’étaient 173 s de session gelée à
chaque export.

Elle part donc à la **fin du calcul des indicateurs**
(`precompute_houppiers()`) : on y est déjà dans l’enfant plafonné, après
un travail qui se compte en heures, et le CHM vient d’être produit. Le
résultat est mis en cache dans `cache/layers/houppiers/houppiers.gpkg`,
et l’export se contente de le **lire** — le lot redevient affaire de
secondes.

**Best-effort de bout en bout.** Un projet sans CHM, un cœur sans
`segment_houppiers()`, une segmentation qui échoue : aucun de ces cas ne
fait échouer un calcul d’indicateurs qui, lui, a abouti. Un projet
calculé avant ce mécanisme n’a simplement pas la couche, et le
GeoPackage reste valide — le téléphone ne pré-remplit alors pas les
hauteurs.

#### La couche n’apparaîtra pas encore, et ce n’est pas le câblage

Deux obstacles, tous deux côté cœur, tous deux signalés :

**`v0.184.0` n’est ni taguée ni publiée.** `gh release list` s’arrête à
`v0.183.1` : tant que le tag n’existe pas, `Remotes: @*release` ne peut
rien en tirer. Le plancher n’est donc pas relevé et le câblage dégrade
en silence.

**Et l’arbre de développement du cœur a régressé aujourd’hui.**
`segment_houppiers()` rendait 22 435 houppiers en 173 s ce matin sur la
version locale `0.184.0` ; sur `0.184.0.9000`, le même appel sur la même
donnée échoue en `st_crs(x) == st_crs(y) is not TRUE`, levé depuis
`lidR`. Reproduit quatre fois. Ce n’est **pas** un problème d’emprise —
sans emprise, l’échec est le même — ni de CRS d’AOI : aligner l’AOI sur
le CRS exact du raster ne change rien. Brief déposé avec la reproduction
minimale (`briefs/vers-nemeton/2026-08-23-houppiers-regression-crs.md`).

Un repli sur la dalle entière est tenté quand l’appel avec emprise
échoue. Inutile aujourd’hui puisque les deux échouent — correct dès que
la régression sera levée.

## nemetonshiny 0.138.0 (2026-08-23)

#### Added — La couche `houppier` entre dans le lot Marculus

[`nemeton::segment_houppiers()`](https://pobsteta.github.io/nemeton/reference/segment_houppiers.html)
(cœur v0.184.0) est câblé : le téléphone pré-remplit désormais la
**hauteur** d’une tige — point-dans-polygone sur la position GNSS,
lecture de `h_max`, valeur modifiable.

Calculée **une fois par projet**, chaque contexte gardant les houppiers
que ses parcelles recouvrent. **Intersection et non découpe** : un
houppier à cheval sur la limite garde son contour entier — le rogner
déplacerait son centroïde et rétrécirait le polygone dans lequel une
tige doit tomber, l’estimation raterait justement les arbres de bord.

L’emprise est passée au cœur, le CHM en cache étant une dalle LiDAR HD
entière : sur Couchey, 1 674 ha de dalle pour 536 ha de parcelles, 46
158 houppiers sans emprise contre 22 435 avec. Le CRS est **retamponné**
avant écriture — le MNH porte le *nom* « EPSG:2154 » sans bloc
d’autorité, et la couche serait partie avec un CRS que le téléphone ne
sait pas rattacher.

**Réserve, à traiter avant de considérer le chemin utilisable** : 173 s
de calcul, et l’emprise n’y change presque rien (162 s sans). C’est trop
pour un `downloadHandler`, qui bloque la session. Le plancher n’est
**pas** relevé, `v0.184.0` n’étant pas encore taguée : le câblage
dégrade en silence sur un cœur plus ancien, et le GeoPackage reste
valide sans la couche.

#### Changed — Les calibrages du croisement ONF passent dans les paramètres

Domanialité retenue, purge des parcelles peu forestières et son seuil
quittent la barre de Carte UGF pour **Paramètres › Sources &
paramètres**, persistés par projet. Ce sont des calibrages, réglés une
fois par massif, alors que le bouton de croisement est un geste qu’on
répète. La sidebar garde le **rappel** des valeurs en vigueur et le
chemin pour les changer.

**Le seuil devient paramétrable, à 0 % par défaut, et la purge est
cochée.** Cela imposait de passer la comparaison de `<` à `<=` : avec
`<`, un seuil de 0 % ne supprimait *rien*, pas même une parcelle sans un
mètre carré de forêt — un réglage inerte à sa propre valeur par défaut.
À 0 %, ne partent donc que les parcelles que la forêt publique ne touche
pas du tout, ce qui rend la coche par défaut défendable.

S’y ajoute **l’écartement des débordements ONF hors cadastre** (coché
par défaut). Vraie intersection, pas un filtre : une parcelle forestière
à cheval est **coupée**, pas rejetée — la rejeter cacherait la forêt
réellement présente sur la parcelle.

#### Fixed — Un pipeline Open-Canopy interrompu ne fait plus tout recommencer

Le garde-fou du cache testait `chm_1_5m.tif`, un **témoin** que l’app
écrit *après* que le pipeline a rendu ; le pipeline, lui, écrit
`chm_predicted_1_5m.tif` au fil de l’eau. Toute interruption — OOM,
annulation, coupure — laissait donc un cache complet que le prochain
essai ignorait, et tout repartait du téléchargement des orthophotos.

Constaté sur Couchey : tué à sa dernière étape après **3 h 20 de CPU**,
11 Go de produits valides sur le disque, relance intégrale. Le livrable
du pipeline est désormais adopté quand il est là.

#### Fixed — Le bouton IA du Plan d’actions était resté vert

Signalé par l’utilisateur : « Générer les actions (IA) » portait
`btn-primary` et une baguette magique, là où la règle veut `btn-ia` et
les trois étoiles.

Le défaut est plus large que l’apparence. La v0.130.10 annonçait que
l’accent couvrait « toute l’app » en nommant quatre surfaces — Synthèse,
Plan d’actions, reGénération, Famille. **Trois avaient un test, celle-là
n’en avait pas** : rien ne vérifiait ce que l’entrée de NEWS affirmait.
Deux boutons sont corrigés, pas un : celui du panneau et celui qui
**lance** la génération dans la modale, le laisser vert aurait fait
passer d’un ambre à un vert pour un seul geste. Un test de source
énumère désormais les surfaces génératrices et interdit les deux
signalétiques que l’ambre a remplacées.

Et une clé i18n manquante, trouvée **en lançant l’app** : le bouton
d’enregistrement du nouveau bloc portait `i18n$t("save")`, une clé qui
n’existe pas — il affichait sa clé brute.

#### Changed — Les contextes sont nommés par leur parcelle forestière

« Couchey — ug_20260822203555_001 — coupe_rase » devient **« Couchey -
parcelle 1 - coupe_rase »**. L’identifiant interne ne dit rien à un
marteleur : sur un téléphone la liste des contextes est plate, et il
connaît sa parcelle forestière, pas le rang qu’elle occupe dans une
table. Le libellé est celui que le croisement ONF a déjà écrit.

Le nom de la forêt est retiré **quand il répète celui du projet** — «
Couchey - Forêt communale de Couchey — parcelle 1 » disait Couchey deux
fois pour rien. Sans libellé (projet ancien, groupe jamais nommé),
l’identifiant reste : il est pauvre, un milieu vide serait pire.

#### Changed — « Télécharger vers Marculus »

Le bouton d’export prend ce libellé en français, sur demande. L’anglais
garde *for*, plus juste : rien ne part vers Marculus, le bouton dépose
un ZIP dans les téléchargements.

## nemetonshiny 0.137.0 (2026-08-23)

#### Changed — Le bouton dit ce qu’il fait

**« Télécharger pour Marculus »**, et non plus « Envoyer vers Marculus
». Il n’y a pas d’envoi : le bouton fabrique un ZIP et le remet au
navigateur. Aucun canal de push n’existe, ni ici ni dans Marculus, qui
lit des fichiers depuis le stockage de l’appareil. Le nom promettait un
appairage que l’utilisateur aurait cherché en vain.

Le chemin le plus court reste d’ouvrir Nemeton **dans le navigateur du
téléphone** : le téléchargement atterrit alors directement dans les
*Téléchargements* de l’appareil. Sinon Quick Share, un cloud, ou le
câble.

#### Added — `gpkgNom` : de quoi apparier un chantier et sa carte

Chaque contexte du `.marsync` porte désormais le **nom de fichier** de
son GeoPackage dans le lot. Le champ est inerte aujourd’hui — c’est une
clé inconnue de toutes les versions publiées de Marculus, et
`JSONObject` ignore ce qu’il ne lit pas — mais c’est ce qui permettra à
l’application de faire elle-même l’appariement.

**Le problème qu’il vise.** Réceptionner un lot demande aujourd’hui
d’ouvrir le `.marsync`, puis de rattacher **treize GeoPackages à la
main**, depuis un sélecteur de fichiers, sur treize noms qui se
ressemblent (`..._ug_1_-_eclaircie.gpkg`, `..._ug_10_-_eclaircie.gpkg`).
Une erreur d’appariement **ne se voit pas** : le contexte s’ouvre, la
carte affiche une parcelle — la mauvaise — et les tiges se rattachent
spatialement à un périmètre qui n’est pas le leur. Le journal devient
faux sans jamais avoir été en erreur.

Deux propriétés garanties à l’émission, et testées : c’est un **nom
nu**, jamais un chemin
([`basename()`](https://rdrr.io/r/base/basename.html) est appliqué, un
`../` ne peut pas sortir), et il est **ASCII** — ni accent ni espace —
pour traverser un ZIP et un système de fichiers Android sans surprise.
Un test vérifie en outre que chaque contexte du lot désigne un fichier
**présent**, et que deux actions sur la même UGF ne partagent pas un nom
: le second écraserait le premier, et un contexte pointerait sur le
chantier de l’autre.

#### Added — Brief pour Marculus : réceptionner le lot

`specs/BRIEF-marculus-import-zip.md` demande une entrée « Importer un
lot (.zip) » : décompresser, fusionner les contextes, rattacher chaque
GeoPackage par son `gpkgNom`. Rien à synchroniser entre les deux côtés —
le champ étant inerte, Marculus peut l’implémenter quand il veut.

Le brief insiste sur trois choses qui doivent rester vraies : passer par
`fusionnerJson()` et **jamais** `importerJson()`, qui efface tout avant
d’insérer ; **refuser** une entrée d’archive contenant `..` plutôt que
l’assainir ; et traiter un lot amputé d’un fichier en créant quand même
le contexte — douze chantiers valent mieux que zéro, à condition de le
dire.

Il est écrit d’après le **code Android lu**, pas supposé, et trois
constats en découlent. Le `.marsync` **s’importe déjà** : le bouton
*Fusionner* ouvre le sélecteur sur `*/*` et appelle `fusionnerJson()` —
un opérateur qui décompresse le lot sur son téléphone crée ses contextes
sans qu’une ligne change, seuls les rattachements restent manuels. La
**plomberie ZIP existe** aussi (`lireJsonDepuisZip`), donc le travail
demandé est plus petit qu’annoncé. Mais ce lecteur-là alimente
`importerJson()`, la porte destructive : le brief demande de ne pas le
réutiliser tel quel, les deux imports devant cohabiter à quelques lignes
l’un de l’autre dans le même écran.

## nemetonshiny 0.136.0 (2026-08-23)

#### Added — Envoyer les chantiers de martelage vers Marculus

Un bouton **« Envoyer vers Marculus »** dans le bloc *Exports* du Plan
d’actions. Il produit un ZIP : **un GeoPackage par action qui désigne
des tiges**, plus **un fichier `.marsync`** portant tous les contextes
de martelage. Vérifié sur ForêtAccess : 13 actions éligibles → 13
contextes, 13 GeoPackages, desserte incluse, feuille pré-remplie de 10
essences.

**Quelles actions deviennent un contexte.** Le critère est le geste de
l’opérateur, pas l’intention sylvicole : il y a contexte quand quelqu’un
parcourra le peuplement en désignant les tiges une par une. Éclaircie et
coupe rase marquent ce qui part, dépressage ce qui reste, observation
couvre les tournées d’inventaire, qui comptent les tiges de la même
façon. Plantation, desserte, protection en sont absents — rien n’y est
désigné tige à tige, et un contexte vide sur le téléphone est pire que
pas de contexte.

**Le `.marsync` passe par la FUSION, jamais par la restauration.** Côté
téléphone, `fusionnerJson()` fait une union par UUID, non destructive et
atomique : les contextes se créent sans toucher aux tiges déjà saisies.
L’autre porte d’entrée, `importerJson()`, **efface** contextes, tiges et
configs avant d’insérer. Le fichier produit ici ne porte donc pas de
section `referentiels` — c’est la seule chose qui distingue les deux
formats, et la ressemblance serait coûteuse. Un test l’interdit.

**Les noms de couches sont un contrat, pas une convention.** Dans un
GeoPackage Marculus, c’est le **nom de la table** qui dit le rôle :
`desserte` pour les voies, `houppier` pour les hauteurs, et **tout autre
nom est lu comme des parcelles**, rattachement spatial des tiges
compris. Une couche mal nommée ne provoque pas d’erreur : elle remplit
le journal de parcelles fantômes. D’où des noms figés en constantes, et
un test qui vérifie que le fichier ne porte **que** `parcelle` et
`desserte`.

**La desserte est repliée en une seule couche.** L’onglet en produit
quatre — `desserte_existante` (BD TOPO corrigée), `reseau_cree` (les
pistes dessinées par le moteur), `osm_track` et `desserte_detectee`.
Marculus n’en lit qu’une. Ce qui survit au repli est la **provenance**,
dans la colonne `type` : un opérateur qui voit une piste à l’écran doit
savoir si elle existe au sol ou si elle est une proposition sur le
papier.

**Pas d’ortho dans le GeoPackage** — vectoriel seulement. Marculus
prendrait la première table de tuiles comme fond hors-ligne, et les
orthophotos du projet pèsent des gigaoctets.

#### Added — La feuille de martelage part pré-remplie, selon le profil de groupe

Les profils de `groupes_amenagement.yaml` portent désormais une liste
`essences`. ONF, CRPF et OFB ne martèlent pas les mêmes : le peuplier
ouvre une feuille CRPF et n’a rien à faire en tête d’une feuille ONF ;
l’aulne glutineux et le saule appartiennent aux zones humides suivies
par l’OFB. Le profil de groupe est ce que le projet porte de plus proche
d’un contexte sylvicole, et il est déjà choisi par ailleurs.

Les libellés sont écrits **accentués et en toutes lettres** — « Hêtre »,
« Sapin pectiné » — parce que le téléphone normalise (minuscules,
accents ôtés) avant de chercher son coefficient de cubage : la forme
lisible et la forme appariée sont la même chaîne. C’est lui qui dérive
ensuite le code ONF à trois caractères, pas nous. Un test interdit qu’un
code à trois lettres se glisse dans ces listes, et qu’un séparateur du
format (`RS`, `US`) apparaisse dans un libellé — il casserait l’encodage
de la matrice entière.

Une liste explicite passée à l’export prime toujours ; `character(0)`
reste possible et donne une feuille vide, que l’opérateur remplit.

**Deux champs restent vides, délibérément.** `cheminGpkg` est un chemin
dans le stockage privé du téléphone, que cette machine ne peut pas
connaître — l’opérateur rattache le GeoPackage à son contexte sur place.
Et le nom de commune affiché vient de `commune_geometry`, pas de la
colonne `commune` des parcelles : celle-ci porte le **code INSEE**, et
`48042` ne dit rien à un marteleur sur le terrain.

#### Ce qui manque encore — la couche `houppier`

L’estimation automatique des hauteurs demande une segmentation de
couronnes sur MNH (détection des apex + délimitation), c’est-à-dire de
la **logique métier** : elle appartient à `nemeton`, pas ici (règle 1).
Le GeoPackage produit est valide sans elle — le téléphone se contente
alors de ne pas pré-remplir les hauteurs. `lasR`, déjà dépendance de
l’app, expose ce qu’il faut (`chm`, `local_maximum`, `region_growing`,
`hulls`).

Brief émis : `specs/BRIEF-nemeton-houppiers-mnh.md`, avec le point de
vigilance mémoire — ré-échantillonner le MNH avant de segmenter, un
houppier faisant 3 à 10 m de diamètre quand le MNH de Couchey compte 418
M cellules à 0,20 m.

#### Added — Un brief unique de rattrapage pour le cœur

`specs/BRIEF-coeur-rattrapage-2026-08-23.md` regroupe les cinq briefs
ouverts en trois jours : journal `PLAN.md` (quatre releases), houppiers,
`pct_veg` d’`opencanopynemeton`, et le diagnostic OOM/SIGTERM (soldé,
reste à publier). Cinq documents dont deux déjà partiellement traités
font perdre plus de temps qu’ils n’en font gagner : il faut d’abord
établir lequel est encore vrai. Le document unique dit ce qui reste, et
désigne la seule urgence — `pct_veg`, la seule qui empêche aujourd’hui
un calcul d’aboutir.

## nemetonshiny 0.134.1 (2026-08-23)

Implémente
`briefs/vers-nemetonshiny/2026-08-23-reponse-oom-sigterm-scope.md`.
**Aucun plancher relevé** : le message vient du cœur, l’app ne fait que
le relayer.

#### Fixed — La prudence ne s’applique plus à ce qui est certain

Le cœur (`nemeton 0.183.1`) **nomme désormais le scope transitoire** et
demande son verdict à systemd, au lieu de l’inférer d’un code de sortie.
Quand il écrit « ran out of memory », le dépassement est **constaté**.
Or `.compute_error_message()`, livré en v0.134.0, recouvrait ce message
de sa formulation prudente — « la cause habituelle est le plafond
mémoire » — et rendait à l’utilisateur une incertitude que le cœur
venait de lever. Le brief l’avait vu venir ; c’est corrigé.

Quatre messages du cœur, quatre traitements distincts :

| Message du cœur | Ce qui est su | Ce qu’affiche l’app |
|----|----|----|
| `ran out of memory … (ceiling: X)` | `Result=oom-kill` : **certain** | le plafond a été dépassé, affirmatif |
| `was killed (signal N; verdict unavailable)` | tué, cause inconnue | le plafond est la cause *habituelle* |
| `failed … (systemd: "signal")` | systemd dit que ce **n’est pas** la mémoire | passe tel quel |
| autre | erreur R ordinaire | passe tel quel |

La formulation prudente **garde donc un objet**, mais un seul : le mode
dégradé, sans cgroup ni `systemctl`, où un scope arrêté et un `kill`
extérieur ont exactement le même visage qu’un dépassement. Le cas de
l’incident du 2026-08-22 — un `exit -15` nu, sur un cœur antérieur — y
reste rattaché, le plancher n’ayant pas bougé.

**Le plafond en vigueur remonte désormais à l’écran**
(`Plafond en vigueur : 10G`), extrait de l’une ou l’autre des deux
formulations du cœur. C’est lui qu’il faut relever ; le connaître évite
de deviner. Le code de sortie, lui, ne s’affiche toujours pas — il ne
dit rien à personne.

**Un faux positif est explicitement refusé** : quand systemd dit
`signal`, le cœur précise « This is not the memory ceiling » et l’app ne
le contredit pas. C’est exactement le piège que le cœur a évité en
refusant d’élargir la reconnaissance à `-15`, et il aurait été absurde
de le réintroduire par le bas.

#### Note de calendrier

`nemeton 0.183.1` n’est **pas encore publié** au moment de cette release
: le travail cœur est sur la branche `fix/oom-diagnostic-scope-result`,
ni mergé ni tagué. Cette version de l’app est donc prête *pour* lui,
sans en dépendre — aucun changement d’API, aucun plancher à relever, et
les quatre cas ci-dessus sont testés sur les chaînes exactes que le cœur
produira. Les deux premières lignes du tableau ne s’observeront en vrai
qu’une fois `v0.183.1` taguée, que `Remotes: @*release` la tire et
qu’elle soit installée.

#### Reliquat signalé par le cœur

`.reconfort_run_py()` (chaîne RECONFORT) ne rend qu’un code de sortie et
reste aveugle au même défaut. L’outillage cœur l’attend déjà (`unit =`,
`.capped_scope_result()`). Hors périmètre ici : ce chemin ne passe pas
par `.compute_error_message()`.

## nemetonshiny 0.134.0 (2026-08-23)

Implémente `briefs/vers-nemetonshiny/2026-08-22-plafond-memoire.md`.
Plancher relevé à `nemeton (>= 0.183.0)`.

#### Removed — Le plafond mémoire n’est plus décidé ici

L’app portait sa propre politique de plafond, et le cœur a tranché en sa
faveur sur le fond : **50 % de `MemTotal`**, exactement le chiffre que
`.compute_memory_max()` avait choisi contre le défaut cœur de 70 %. Le
constat qui l’avait motivé est confirmé — sur la station de référence,
70 % font 21 Go quand `systemd-oomd` avait déjà tué la session à 17,1
Go. *Un plafond qui se déclenche après l’exécuteur n’est pas un
plafond.*

Avoir raison ne justifiait pas de garder la copie. Elle avait produit
**trois plafonds dans la même session** : le calcul des indicateurs à 50
%, FORDEAD et la reGénération au défaut cœur de 70 %. Trois travaux
lourds, trois limites — la même classe de défaut que le fork
d’`INDICATOR_FAMILIES`, et elle se corrige au même endroit : en n’ayant
plus de copie du tout.

Partent donc `.compute_memory_max()`, `.total_memory_bytes()`
(`service_compute.R`) et `.capped_memory_max()`
(`service_monitoring.R`). Aucun site d’appel ne passe plus `memory_max`
: le cœur lit `NEMETON_MEMORY_MAX` lui-même, avec les mêmes valeurs de
désactivation. La variable continue d’être transmise au worker
(`.capture_worker_envvars()`) — c’est lui qui lance l’enfant, donc lui
qui résout le plafond.

Un test interdit désormais toute fraction de RAM dans les trois fichiers
concernés : le remède à trois plafonds n’est pas d’en choisir un
meilleur ici, c’est de n’en avoir aucun.

#### Fixed — « exit -15 » ne dit rien ; il dit maintenant « plafond mémoire »

Un calcul sur Couchey a été tué après 3 h 20 de CPU, 11 Go de cache et
**zéro indicateur**, avec pour tout diagnostic :

    "start_computation" failed in its capped child process (exit -15).
    ✖ ExtendedTask failed

Le journal système disait la vérité à la même minute :
`run-r11dc…scope: Failed with result 'oom-kill'`.

**L’écart vient de qui surveille quoi.** `processx` surveille le client
`systemd-run`, pas le R qui tourne dans le scope. Quand le plafond est
atteint, l’OOM killer tue le R (SIGKILL, −9), systemd démonte ensuite le
scope, et le client sort en **SIGTERM (−15)**. Or le cœur ne reconnaît
comme mémoire que −9 et 137 : le cas le plus fréquent tombait dans la
branche générique, à côté du message « ran out of memory (ceiling: …) »
qui aurait tout dit.

L’app traduit désormais elle-même (`.compute_error_message()`) :
processus tué → le plafond mémoire est la **cause habituelle**, et le
remède est nommé (`NEMETON_MEMORY_MAX`, emprise plus petite). Pas « la
cause » : un code de sortie ne permet pas de l’affirmer, et le message
ne prétend pas plus que ce qu’il sait. Le code de sortie, lui, ne
remonte plus à l’écran — il ne dit rien à personne.

Au passage, ce message était un `paste("Erreur de calcul:", …)` **en dur
en français**, contraire à la règle i18n depuis longtemps. Il est
bilingue, et le message brut du moteur est échappé avant affichage.

Deux briefs partent avec cette version — le vrai correctif est ailleurs
: `specs/BRIEF-opencanopy-pct-veg-values.md` (la ligne qui a provoqué
l’OOM) et `specs/BRIEF-nemeton-oom-sigterm-scope.md` (la reconnaissance
du −15).

## nemetonshiny 0.133.0 (2026-08-22)

#### Changed — Un import CSV remplace le projet courant, et le dit avant

L’import créait un projet **à côté** : rien n’était écrasé sur le disque
(`create_project()` forge toujours un id neuf), mais l’ancien projet
restait là, orphelin. Il est désormais **supprimé et remplacé dans
toutes ses composantes** — parcelles, UGF, indicateurs, commentaires,
exports.

**L’ordre n’est pas négociable, et c’est la partie qui compte.** Le
nouveau projet est créé, chargé, croisé avec l’ONF — *puis* l’ancien est
détruit. Tous les chemins d’échec (nom hors convention, cadastre muet,
aucune référence appariée, chargement raté) repartent **avant** ce
point, projet courant intact. Détruire d’abord aurait laissé
l’utilisateur sans rien sur un import à mi-chemin. Un garde porte
l’invariant plutôt qu’un commentaire : `.remplacer_projet_courant()` ne
détruit rien si le remplaçant n’a pas d’id, et un test le vérifie sur
quatre formes de remplaçant invalide.

**Le geste se dit avant de partir.** La modale affiche le nom du projet
qui va disparaître et ce qu’il emporte, et son bouton de confirmation
passe au **rouge** — la règle des couleurs réserve `btn-danger` à ce qui
détruit des données. Sans projet ouvert, ni bandeau ni rouge : il n’y a
rien à détruire, et une alerte qui crie au loup dès le premier import
cesse d’être lue.

#### Fixed — `project_id` ne suivait pas le projet importé

Trouvé en répondant à la question « l’import écrase-t-il un projet ? ».
Le handler posait `current_project` mais **jamais
`app_state$project_id`** — alors que l’autre créateur de projet
(`mod_project.R`) et le chemin d’ouverture normal (`mod_home.R`) posent
les deux. Trois conséquences, toutes silencieuses :

- **Les commentaires partaient dans le mauvais projet.**
  `save_comments()` lit `app_state$project_id` (`mod_synthesis.R:845` et
  `:883`, `mod_family.R:599`) : après un import, la perspective IA et
  les commentaires de famille du nouveau projet s’écrivaient dans le
  répertoire du **précédent**.
- **Le verrou ne suivait pas.** Tout son cycle de vie est branché sur
  `observeEvent(app_state$project_id)` (`app_server.R:364`) : l’ancien
  projet restait verrouillé en base, le nouveau ne l’était pas, et
  `readonly` continuait de décrire l’ancien.
- Les gardes qui comparent `project_id` (`mod_home.R:369`, `:490`,
  `mod_search.R:613`) raisonnaient sur le projet précédent.

Les deux valeurs bougent maintenant ensemble, dans le même helper —
c’est leur désynchronisation qui était le défaut, pas l’oubli d’une
ligne en particulier. `reset_project_state()` de `mod_home` est scindé
pour cela : `reset_computation_state()` remet à zéro le calcul, le
minuteur et les cartes de progression **sans toucher au projet
courant**, puisque le nouveau vient d’y être posé.

#### Changed — Le bouton d’import CSV rejoint le bloc « Tableau UGF » du sidebar

Il vivait en en-tête du tableau, dans le panneau principal, sur la même
ligne que le titre. Il est maintenant dans le **bloc repliable « Tableau
UGF » du sidebar gauche**, en tête, séparé par un filet des trois
actions qui le suivent.

**C’est un défaut de nommage qui l’a fait chercher au mauvais endroit.**
Deux surfaces portent le nom « Tableau UGF » : le bloc du sidebar et
l’onglet du panneau principal. L’entrée de la v0.132.0 disait « dans le
bloc *Tableau UGF* du sous-onglet du même nom » — une phrase qui ne
tranche pas entre les deux, et qui se lit spontanément comme le sidebar.
C’est là qu’on le cherche.

Le placement d’origine avait sa raison, et elle reste vraie : les trois
actions du sidebar (Fusionner, Diviser, Renommer) opèrent sur les
**lignes sélectionnées** du tableau, alors que l’import **crée un projet
entier** et remplace le courant. Mettre le bouton parmi elles risquait
de le faire lire comme une quatrième action de sélection. Cette
différence est donc **dite** plutôt que traduite par un éloignement : un
filet le sépare du groupe, et une mention sous le bouton — *« Crée un
projet entier — n’agit pas sur la sélection du tableau »* — porte la
portée là où le geste se déclenche.

Le bouton n’est **pas dupliqué** : deux points d’entrée pour un geste
qui remplace le projet courant, ce serait deux fois l’occasion de le
déclencher par erreur. Un test l’interdit explicitement, en plus de
celui qui vérifie sa présence dans le sidebar.

## nemetonshiny 0.132.1 (2026-08-22)

#### Changed — La famille F est décroisée dans le cœur, et l’app n’avait rien à corriger

`nemeton 0.182.0` (spec 049) remet la famille F d’aplomb : le créneau
**F1** portait le libellé « Risque d’érosion » et la colonne
`indicateur_f2_erosion`, et réciproquement. Les deux erreurs
s’annulaient à l’affichage — c’est décroisé, **F1 = fertilité, F2 =
érosion**.

**Aucune valeur ne bouge, aucun recalcul n’est nécessaire** — rien à
voir avec l’inversion de la famille R (v0.131.0), qui imposait, elle, de
tout recalculer. Les noms de colonnes étaient déjà justes et sont
inchangés.

**L’app a traversé le changement sans une ligne de code.** C’est le
bénéfice du dé-fork : depuis que `.build_indicator_families()` lit
[`nemeton::indicator_families()`](https://pobsteta.github.io/nemeton/reference/indicator_families.html)
/ `indicator_labels()` au lieu de porter sa copie, l’appariement code ↔︎
colonne ↔︎ libellé arrive du cœur ligne par ligne. Aucun axe n’écrit « F1
» en dur, aucune table locale ne suit le slug. Vérifié sur les quatre
contrôles du brief : axe F1 « Fertilité des sols » sur
`indicateur_f1_fertilite`, axe F2 « Risque d’érosion » sur
`indicateur_f2_erosion`, infobulle F2 qui parle bien de TWI, de pente et
de texture, et `famille_fertilite` inchangée — c’est une moyenne,
l’ordre des colonnes n’y entre pas.

Ce qui restait, ce sont **les commentaires**. Quatre blocs expliquaient
le choix de lire le cœur en s’appuyant sur le croisement de F comme sur
un fait présent (`app_config.R` ×2, `mod_family.R`, `utils_i18n.R`), et
deux fichiers de test en faisaient autant. Ils décrivaient la raison
d’être du code ; ils la contredisaient depuis hier. Réécrits au passé,
avec la conséquence dite : plus aucune famille n’est croisée (L
décroisée en v0.176.0, F en v0.182.0), donc ces tests ne peuvent plus
**distinguer** une lecture par colonne d’une lecture par slug — les deux
répondent pareil. Ce qu’ils verrouillent désormais, c’est la concordance
elle-même, et le principe qui survivra au prochain renommage : le
libellé décrit la colonne affichée, jamais le rang qu’elle occupe.

Un test **figeait le croisement comme fixture** :
`test-renommage-famille-L.R` affirmait `F1 -> indicateur_f2_erosion`
pour montrer, par contraste, que L ne l’était plus. Il tombait depuis la
publication du cœur — c’est le seul effet réel du décroisement de ce
côté, et le brief ne l’annonçait pas.

Plancher relevé à `nemeton (>= 0.182.0)` : aucune API nouvelle n’est
consommée, mais 0.182.0 est un correctif de justesse — une app qui
tourne sur un cœur plus ancien affiche une table F croisée.

#### Fixed — Deux tests rouges sur `main`, sans rapport avec la famille F

La suite complète en a révélé deux autres, tous deux figeant une UI qui
a bougé depuis.

`test-03mod_synthesis.R` cherchait l’icône `robot` du bouton « Générer
par IA ». Elle a laissé place aux trois étoiles et à `btn-ia` en
v0.130.9, quand l’accent ambre est devenu la marque du contenu généré.
Le test vérifie maintenant l’accent réel — les étoiles **et** la classe,
puisque c’est le couple qui porte la convention.

`test-info_popover.R` comptait **14** « i » d’information dans la vue
reGénération. Il en reste **10** : quatre ont suivi leurs réglages dans
*Paramètres › Sources & paramètres* en v0.128.0. Baisser le chiffre
aurait suffi à faire passer le test — et aurait perdu ce qu’il
garantissait. Les quatre « i » déplacés sont rendus **côté serveur**
(`output$regen_block`), donc hors de portée de `mod_sources_config_ui()`
: ils pouvaient disparaître sans qu’aucune assertion ne bouge. Un second
test les y retrouve désormais.

#### Added — Brief de rattrapage du `PLAN.md` cœur

`specs/BRIEF-nemeton-plan-md-0.125-0.132.md`. Le journal du `PLAN.md`
partagé s’arrête au 2026-08-14 (v0.124.0) ; **25 releases** se sont
accumulées depuis. La règle 12 interdit à cette session d’écrire dans le
dépôt cœur : le brief livre le texte à coller, les SHA, les cycles dev,
et cinq chantiers à faire correspondre aux cases réelles.

## nemetonshiny 0.132.0 (2026-08-21)

#### Added — Créer un projet depuis une liste CSV de parcelles cadastrales

Un bouton **« Importer un CSV de parcelles »** apparaît dans le bloc
*Tableau UGF* du sous-onglet du même nom, dans l’onglet Sélection. Il
crée un projet entier à partir d’un fichier, croise avec le parcellaire
ONF, et rafraîchit tous les sous-onglets de Sélection.

**Le format.** Un fichier `commune-code_insee.csv` — par exemple
`couchey-21200.csv` — contenant les références cadastrales séparées par
des points-virgules : `A1;A2;A3;…;AO212;AO220`.

**La commune est lue dans le NOM du fichier**, et c’est le point
sensible : son contenu n’en porte aucune trace, et `A1` existe dans
presque toutes les communes de France. Un nom hors convention est donc
**refusé**, jamais deviné — un INSEE erroné irait chercher le cadastre
d’une autre commune, où quelques références s’apparieraient par pure
coïncidence.

**L’appariement porte sur le couple (section, numéro entier).** Le
forestier écrit `A1`, le cadastre stocke `numero = "0001"` : comparer
les chaînes brutes ferait échouer toute la liste. Les sections à deux
caractères (`AO`, `ZB`, `0A`) sont prises en compte — le découpage lit
les **chiffres de fin**, il ne suppose pas une forme « lettres puis
chiffres ».

**Une liste partiellement résolue est un succès**, avec son rapport :
une parcelle a pu être fusionnée ou renumérotée depuis. Refuser l’import
serait excessif ; se taire serait pire — la surface obtenue passerait
pour la surface demandée. Les références introuvables sont listées.

Quatre échecs sont distingués — nom hors convention, fichier sans
référence, cadastre indisponible, aucune référence dans la commune —
parce qu’ils n’appellent pas le même geste. Le dernier signale presque
toujours un code INSEE qui ne correspond pas à la liste.

Le croisement ONF est **optionnel** (coché par défaut) et ses échecs
n’annulent pas l’import : le projet existe, simplement sans UGF
forestières.

Vérifié sur `couchey-21200.csv` : **23 références, 23 parcelles, 535,6
ha**.

## nemetonshiny 0.131.1 (2026-08-21)

#### Added — Le tableau de synthèse dit enfin dans quel sens se lit son Score

Une note sous le tableau : *« Score : plus il est élevé, plus la
situation est favorable — pour les douze familles. La famille R comprise
: un score haut y signifie une bonne résilience, donc peu de risque. »*

L’inversion de R1–R4 (v0.131.0) a rendu visible un manque plus ancien :
**aucune colonne `Score` ne disait sa direction**. Tant que « Risques &
Résilience » se lisait « haut = beaucoup de risque », l’intuition
suffisait. Elle donne maintenant le contraire de la vérité.

**Deux options ont été écartées.** Renommer l’axe du radar : il n’y en a
pas à renommer, le radar ne porte que des **lettres** (B, W, A, F, L, T,
R…), et non des noms de famille. Renommer la famille en « Résilience » :
son nom vient du cœur et reste **juste** dans l’onglet Famille, où l’on
voit les grandeurs brutes — `R1 = 100` y signifie bien un fort risque
incendie. Le renommer aurait rendu cet onglet faux à son tour.

Le partage retenu : **on compare des scores dans la Synthèse, on examine
des mesures dans l’onglet Famille.** Le risque reste le risque là où on
l’examine, et devient résilience là où on le compare — la note fait la
jonction.

Elle est placée **sous le tableau**, pas repliée dans un « i » : c’est
la clé de lecture des douze lignes, pas une précision facultative.

## nemetonshiny 0.131.0 (2026-08-21)

Implémente `briefs/vers-nemetonshiny/2026-08-20-sens-famille-risque.md`
(spec 048). Plancher relevé à `nemeton (>= 0.181.0)`.

#### Fixed — La famille R disait l’inverse de la vérité

`nemeton 0.181.0` inverse **R1** (feu), **R2** (tempête), **R3**
(sécheresse) et **R4** (abroutissement) à la normalisation, comme R5
depuis 0.99.1. Leur grandeur brute est « haut = mauvais » et passait
telle quelle sur le radar : une UGF très exposée obtenait un
`famille_risque` **élevé**, donc flatteur — et R5 pointait à l’opposé
des quatre autres dans sa propre famille.

L’app n’a **aucun calcul** à changer : le cœur rend désormais la valeur
dans le bon sens, et toute inversion applicative annulerait la
correction. Un test parcourt les sources pour s’assurer qu’aucune
n’apparaît — elle passerait inaperçue, le radar remontant sur les
massifs exposés sans qu’aucun test ne tombe.

Deux choses relevaient en revanche de l’app.

**Les indicateurs déjà calculés sont faux.** Un `indicators.parquet`
produit sous l’ancien sens reste parfaitement **lisible** : mêmes
colonnes, mêmes types, aucune erreur au chargement.
`compute_all_indicators()` le relirait donc, constaterait que le travail
est fait, et sauterait le recalcul en propageant des `famille_risque`
faux. Un marqueur `indicator_sense_version` déclenche une invalidation
**unique**, à la première ouverture du projet après la montée de
version. Il est posé même quand il n’y a rien à invalider, sinon le test
se rejouerait à chaque ouverture.

**La palette de la carte se retournait toute seule.** `famille_risque`
était peint en YlOrRd (jaune → rouge), ce qui convenait tant que « haut
= plus de risque ». Orienté « haut = bon », il aurait coloré en **rouge
les UGF les moins à risque**. Le brief annonçait que les couleurs ne
changeaient pas : c’est vrai du radar, pas de cette palette.
`famille_risque` en sort ; les codes bruts R1..R4 la gardent, leur sens
n’ayant pas bougé.

#### À savoir avant de comparer des scores

Un projet rouvert affichera un `famille_risque` **différent**, souvent
nettement plus bas sur les massifs exposés. Ce n’est pas une régression
: c’est la première fois que le radar dit vrai sur cette famille.

**Une comparaison de scores d’avant et d’après le 2026-08-21 n’a aucun
sens.**

## nemetonshiny 0.130.10 (2026-08-20)

#### Changed — L’accent IA couvre toute l’app, et entre dans la règle

Le bouton « Générer par IA » des vues **Famille** rejoint l’accent ambre
et les trois étoiles. Les quatre surfaces qui produisent du contenu
généré partagent désormais la même signalétique : Synthèse, Plan
d’actions, reGénération, Famille.

**Une ligne « Ambre » entre dans le tableau des couleurs de bouton du
`CLAUDE.md`.** Sans elle, la règle décrivait une hiérarchie — vert,
brun, blanc, goldenrod, rouge — où `btn-ia` n’existait pas : une
relecture y aurait vu une entorse esthétique, ce que la règle interdit
explicitement, et l’aurait « corrigée » en repassant le bouton en vert.

La ligne dit aussi **pourquoi** l’ambre échappe à la hiérarchie sans la
rompre : les cinq autres fonds répondent à « quel est le niveau d’action
? », l’ambre répond à « d’où vient ce contenu ? ». Et elle interdit de
l’employer pour une action de l’utilisateur — il perdrait son pouvoir de
signalement.

#### Fixed — L’accent se défaisait dès la première génération

`updateActionButton()` restaurait l’icône **robot** après chaque
génération, dans la Synthèse comme dans les vues Famille. L’accent posé
en v0.130.9 tenait donc jusqu’au premier clic, puis disparaissait.

Aucun test d’interface ne pouvait le voir : ces appels ne s’exécutent
qu’en session. Un test lit désormais les sources et exige qu’**aucune**
icône `robot` ne subsiste — c’est la seule façon d’attraper ce genre de
restauration.

Le bouton « insérer le conseil IA » de reGénération, qui avait échappé
au lot précédent, prend également l’accent.

## nemetonshiny 0.130.9 (2026-08-20)

#### Changed — Le bouton « Générer par IA » de la Synthèse prend l’accent ambre

Fond **ambre `#E8A33D`** et icône **trois étoiles**
(`bs_icon("stars")`), à la place du contour vert et de l’icône robot.

Cette couleur ne suit **pas** la palette sémantique des boutons — vert =
action principale, brun = secondaire, rouge = destructif — et c’est
délibéré : elle ne dit pas un *niveau d’action*, elle dit une
**provenance**. Ce que ce bouton produit est généré, pas mesuré. Un
accent réservé aux suggestions, prédictions et analyses automatiques.

Deux jetons entrent dans la palette, `--nemeton-ia` et
`--nemeton-ia-dark`, plus une classe `.btn-ia`.

**Le texte reste sombre**, et c’est mesuré : `#2C3E50` sur cet ambre
donne **5,09:1**, au-dessus du seuil AA de 4,5 ; du blanc tomberait à
**2,16:1**. Un bouton d’accent illisible n’accentue rien. Un test
verrouille ce choix.

#### Changed — Les panneaux IA du Plan d’actions et de reGénération suivent

Même accent sur les deux panneaux de dialogue : fond ambre et trois
étoiles, à la place du **bleu « information »** (Plan d’actions) et du
**vert « succès »** (reGénération). Un espace de conversation avec un
modèle n’est ni une information ni un succès.

Une classe `.bg-ia` accompagne `.btn-ia`, sur le même jeton. Trois
surfaces partagent désormais l’accent — le bouton de génération de la
Synthèse et ces deux panneaux — et un test vérifie qu’elles restent
alignées : une charte d’accent qui ne vaut que pour un écran n’est pas
une charte.

Le vert du bloc **« Tableau des actions »** n’est pas touché, et un test
le verrouille : c’est un bloc d’actions de l’utilisateur, pas une
surface IA. Confondre les deux viderait l’accent de son sens.

Reste inchangé pour l’instant : le bouton IA de la vue **Famille**.

## nemetonshiny 0.130.8 (2026-08-20)

#### Fixed — Une couche orange restait affichée sur la Carte UGF, impossible à masquer

Deux défauts se combinaient pour laisser un calque de polygones orange
en permanence sur la carte, y compris après la purge des parcelles hors
forêt — au point de faire croire que la couche « Dessin » peignait le
cadastre.

**La couche « Parcellaire ONF » n’avait pas de case.** Elle était
ajoutée par `addPolygons(group = "Parcellaire ONF")` mais absente des
`overlayGroups` des **deux** contrôles de couches (le rendu initial, et
celui recréé après `clearControls()` à chaque redessin). Sans case,
impossible de la décocher : elle restait visible quoi qu’on fasse.
Décocher « UGF » et « Tenements » ne changeait rien, ce qui laissait «
Dessin » — seule case encore cochée — comme coupable apparent.

**La prévisualisation n’était jamais effacée.** `rv$onf_preview` était
posé avant le croisement et jamais remis à `NULL` après. La surcouche
restait donc superposée au résultat indéfiniment, et affichait un
parcellaire forestier indépendant de ce que le projet contenait
réellement — trompeur en particulier après une purge.

Les UGF créées **sont** ce parcellaire : une fois le croisement fait, la
surcouche n’a plus rien à montrer que le résultat ne montre déjà.

#### Added — Dire pourquoi « Hors forêt publique » survit à une purge

Un second message suit désormais celui du nombre de parcelles supprimées
:

> N parcelle(s) rest(e/ent) partiellement forestière(s) : leur part hors
> forêt est conservée, sinon la parcelle serait trouée. C’est ce qui
> maintient l’UGF « Hors forêt publique ».

Le premier message rend compte de l’action demandée ; celui-ci désamorce
une lecture erronée du résultat. Une ligne « Hors forêt publique » qui
subsiste après avoir explicitement demandé la suppression se lit comme
un échec, tant qu’on ignore qu’elle porte les fragments des parcelles
mi-forestières.

Il ne s’affiche que s’il y a effectivement des parcelles partielles.

## nemetonshiny 0.130.7 (2026-08-20)

Implémente `specs/001-rafraichir-selection-parcelles.md`.

#### Fixed — L’onglet Sélection affichait des parcelles supprimées

Depuis la v0.130.6, la purge « hors forêt publique » retire réellement
des parcelles du projet. L’onglet **Sélection** continuait pourtant de
les afficher, et de les compter comme sélectionnées.

La raison : cet onglet ne lit pas `app_state$current_project`. Sa carte
tient son propre état, alimenté par un signal unique —
`app_state$restore_project` — que `mod_home` pose **au chargement d’un
projet**. Rien ne le reposait ensuite.

Un signal étroit est ajouté, **`app_state$parcels_changed`**, posé par
tout module qui modifie `projet$parcels` et écouté par la carte seule.
Elle redessine la couche et **restreint** la sélection aux parcelles
encore présentes — sans jamais en ajouter : le signal annonce une
modification, pas une sélection neuve.

**Pourquoi pas simplement reposter `restore_project`** — la solution
évidente, écartée pour deux raisons :

- il est aussi écouté par `mod_search`, qui peut relancer un appel à
  `geo.api.gouv.fr` : un rafraîchissement purement local déclencherait
  une requête réseau ;
- il exige `commune_code` et `department_code`, dérivés des parcelles
  par une logique propre à `mod_home` — les reconstruire ailleurs
  dupliquerait ce code, les omettre produirait une restauration
  partielle.

Un signal qui en dit plus que nécessaire finit par déclencher plus que
nécessaire.

Garde-fous : idempotence par horodatage (comme `restore_project`), et un
signal mal formé — sans `parcels`, à 0 ligne, ou sans colonne `id` —
laisse la carte intacte plutôt que de la vider. Mieux vaut un affichage
périmé qu’un affichage vide.

Sans purge, aucun signal n’est posé et rien ne change.

## nemetonshiny 0.130.6 (2026-08-20)

#### Added — Supprimer les parcelles que la forêt publique ne couvre pas

Une coche apparaît dans Carte UGF, sous le sélecteur de domanialité :
**« Supprimer les parcelles hors forêt publique (\< 10 %) »**,
**décochée par défaut**. Elle retire du projet, à l’issue du croisement,
les parcelles cadastrales que la forêt publique ne couvre pas ou couvre
à moins de 10 %.

Une parcelle que la forêt effleure à 3 % est un effet de bord de
numérisation, pas un peuplement à gérer — et la porter dans le plan
dilue tous les indicateurs calculés par unité.

**Le raisonnement porte sur la PARCELLE, jamais sur le tènement.** Une
parcelle forestière à 10 % ou plus est conservée **entière**, sa part
hors forêt comprise : supprimer cette part seule trouerait une parcelle
que l’utilisateur possède, et romprait le pavage. Ou la parcelle entière
part, ou rien.

Trois points de conception :

- **La part se lit sur `surface_m2`**, la surface cadastrale déjà
  répartie entre tènements par le découpage. Aucune géométrie n’est
  touchée — comparer des parts dans une même parcelle ne demande aucun
  recalcul d’aire.
- **Au seuil exact, la parcelle reste** (`<`, pas `<=`).
- **Pas de réglage exposé** : le seuil est un paramètre du service, 10 %
  par défaut, joignable par le code. L’exposer ferait arbitrer par
  l’utilisateur une question qui a une bonne réponse par défaut.

Les parcelles retirées le sont de `$parcels` **et** de `$tenements`, et
`parcels.gpkg` est réécrit — sans quoi elles reviendraient au prochain
chargement du projet, cette fois sans tènements.
`app_state$current_project$parcels` est mis à jour dans la foulée.

Décochée, la coche ne change rien : le comportement antérieur est
intact.

## nemetonshiny 0.130.5 (2026-08-20)

Implémente `briefs/vers-nemetonshiny/2026-08-20-t3-reference-year.md`
(§8). Aucun changement de plancher : `reference_year` existe dans le
cœur depuis l’origine.

#### Fixed — « Les 5 dernières années » veut enfin dire les 5 dernières années

L’indicateur **T3 (coupes rases)** recevait bien `window_years` et
`min_proba` depuis les réglages, mais **jamais `reference_year`**.
Laissé à `NULL`, le cœur déduisait alors l’ancrage de la fenêtre de **la
coupe la plus récente trouvée dans les UGF analysées**.

La fenêtre avait donc la bonne largeur, mais un point d’appui flottant :

- un massif dont les dernières coupes datent de 2021 était jugé sur
  **2017-2021** — une coupe de 2018 y comptait comme « récente » ;
- deux projets n’étaient **pas comparables** dès lors que leur coupe la
  plus récente différait, même réglés sur la même fenêtre.

Mesuré côté cœur sur les 94 UGF de La-Vieille-Loye / Chaux :
`reference_year` valait 2025 et excluait **565 des 1 260** pixels
détectés. Cohérent pour « la pression récente », mais ce 2025 venait des
données, pas d’un choix.

La fenêtre s’ancre désormais sur l’**année courante**. Un massif sans
coupe récente descend vers 0 au lieu d’être jugé sur une fenêtre
ancienne — ce qui est le résultat attendu : pas de coupe récente, pas de
pression.

**À prévoir** : les scores T3 déjà calculés peuvent changer sur les
projets dont la dernière coupe est antérieure à l’année courante. Ce
n’est pas une régression, c’est la correction ; mais si un banc compare
des sorties T3 d’avant et d’après, c’est le premier facteur à regarder.

Pas de troisième réglage exposé : ce serait faire arbitrer par
l’utilisateur une question qui n’a qu’une bonne réponse par défaut. Le
paramètre reste joignable par le code pour une analyse rétrospective.

## nemetonshiny 0.130.4 (2026-08-20)

#### Removed — Le tri des parcelles remonte dans le cœur

`nemeton 0.180.0` écarte lui-même les parcelles cadastrales qu’aucune
parcelle forestière ne rencontre, et expose le compteur via un attribut
`parcelles_concernees`. L’app cesse donc de le faire :
`.onf_parcelles_concernees()` et la réinjection maison sont supprimées,
`onf_projet_croise()` redevient un appel direct, et le compteur « N
parcelles sur M » est **lu** plutôt que recalculé. Plancher relevé à
`nemeton (>= 0.180.0)`.

Le résultat reste identique : 1 365 tènements, 86 UGF, même répartition,
mêmes surfaces (9 028 796 m²), 1 271/1 271 parcelles couvertes,
invariants verts.

**Une prédiction démentie, à consigner.** Le brief adressé au cœur
affirmait que déplacer ce tri restaurerait le pavage exact — les
0,001231 % d’écart introduits en v0.130.3 étant attribués à
l’aller-retour de projection qu’imposait la réinjection côté app. C’est
faux : le cœur émet bien les parcelles écartées sans aucune
reprojection, et l’écart reste **0,001231 %**.

La cause n’est donc pas identifiée. Une hypothèse non vérifiée : la
mesure somme des aires *géodésiques* (le cadastre IGN arrive en 4326)
des morceaux et les compare à l’aire du tout — or en géodésique la somme
des parts n’égale pas exactement le tout, et l’écart serait alors un
artefact de mesure plutôt que du calcul. À trancher si la question
ressort.

Le changement reste justifié par ses autres motifs : la question «
quelles parcelles rencontrent la forêt » est géométrique, donc métier
(règle 1), et l’app y perd 46 lignes plus une réinjection. Mais
l’argument présenté comme décisif dans le brief ne tenait pas.

## nemetonshiny 0.130.3 (2026-08-20)

#### Changed — Le bouton ONF ne demande plus de sélection préalable

« Créer les UGF avec le parcellaire ONF » détermine désormais lui-même
les parcelles cadastrales concernées : celles du projet qui rencontrent
le parcellaire forestier retenu. Un toast dit lesquelles — « N parcelles
cadastrales sur M touchent la forêt publique retenue ».

Le croisement ne porte plus que sur elles ; les autres sont réinjectées
entières sous « Hors forêt publique », ce qui est **mot pour mot** ce
que le croisement complet en aurait fait — une ligne, la parcelle
entière, `hors_ugf = TRUE` — obtenu sans calcul géométrique. Mesuré sur
La-Vieille-Loye : **181 parcelles retenues sur 1 271**, et le calcul
passe de **31,5 s à 11,1 s**.

Résultat vérifié identique au croisement complet : mêmes tènements (1
365), mêmes UGF (86), même répartition, mêmes surfaces (9 028 796 m²),
toutes les parcelles couvertes.

**Une nuance mesurée** : le pavage passe de 0,000000 % à **0,001231 %**
d’écart maximal — la réinjection impose un aller-retour de projection,
qui arrondit. C’est 40 fois sous la tolérance de `validate_tiling()`
(0,05 %), laquelle existe précisément pour absorber ce genre d’arrondi.
Le correctif propre est côté cœur (voir ci-dessous).

#### Changed — Domanialité : deux cases au lieu de trois choix

Le radio *Toutes / Domaniales / Communales et autres* devient deux
cases, **Domaniales** et **Communales et autres**, cochées toutes deux
par défaut. « Toutes » n’était que leur conjonction — une troisième
façon de dire la même chose, qui invitait à se demander en quoi elle
différait.

Le filtre agit **en amont** du croisement : ne cocher que « Domaniales »
restreint aussi les parcelles cadastrales auto-sélectionnées. Ne rien
cocher n’est pas « tout » mais une question sans objet, et le dit — sans
lancer de requête.

#### Changed — La note de calage passe dans un « i »

Le paragraphe permanent sous le sélecteur devient un popover à droite du
bouton, qui porte les deux explications : l’absence de sélection
préalable et le calage cadastral. Ce sont des explications qu’on lit une
fois, pas des valeurs qu’on surveille — et le paragraphe repoussait le
bouton vers le bas.

#### Dette identifiée — le tri des parcelles appartient au cœur

`.onf_parcelles_concernees()` répond à une question géométrique sur le
domaine, pas de présentation : sa place est dans `nemeton`, idéalement
**absorbée dans `croiser_parcelles_onf()`**. Le cœur pourrait alors
émettre directement les lignes `hors_ugf` des parcelles écartées, dans
le bon CRS — récupérant le gain de vitesse **et** le pavage exact, pour
tous ses consommateurs. Brief à suivre.

## nemetonshiny 0.130.2 (2026-08-19)

#### Changed — Le calage sur les limites cadastrales devient systématique

La coche « Caler les UGF sur les limites cadastrales » est retirée : le
calage s’applique désormais toujours. Une parcelle cadastrale couverte à
90 % ou plus par une UGF lui revient entière.

Le raisonnement : les limites forestières ONF sont **approximatives au
bord**. Une UGF dont le tracé ne suit pas la parcelle qu’elle recouvre
presque entièrement est un artefact de numérisation, pas une décision de
gestion — et laisser le choix à l’utilisateur revenait à lui demander
d’arbitrer une question technique qui n’a qu’une bonne réponse. Mesuré
sur La-Vieille-Loye : **170 → 124 tènements** et **13 → 41 bords
exactement cadastraux**.

Les deux garde-fous du cœur restent entiers : une parcelle réellement
partagée entre deux UGF **n’est pas** calée, et le reliquat « hors UGF »
ne peut jamais prendre une parcelle — supprimer de la forêt ne serait
pas une correction.

Le calage n’est pas silencieux pour autant : une note permanente
l’annonce sous le sélecteur de domanialité. Sans elle, une UGF dont le
bord suit le cadastre plutôt que le tracé ONF serait incompréhensible.

Côté service, `caler_sur_cadastre` passe à `TRUE` par défaut mais
**subsiste comme paramètre** : le comportement brut reste joignable et
testable.

#### Changed — Le bouton dit ce qu’il fait

« Croiser avec le parcellaire ONF » devient **« Créer les UGF avec le
parcellaire ONF »**. Le croisement est le moyen ; créer les UGF est le
but, et c’est ce que l’utilisateur cherche dans cette barre d’actions.

## nemetonshiny 0.130.1 (2026-08-19)

#### Removed — Le bouton « Importer le parcellaire ONF »

Carte UGF n’offre plus qu’**une** action ONF : « Croiser avec le
parcellaire ONF ». Le second bouton, qui *remplaçait* les parcelles du
projet par les parcelles forestières, est retiré.

Les deux partaient de la **même emprise** — la sélection cadastrale du
projet — et produisaient les **mêmes UGF**, avec les mêmes libellés. La
seule différence tenait à ce qu’« Importer » jetait au passage :

|  | Croiser | Importer |
|----|----|----|
| Parcelles cadastrales | conservées | écrasées |
| Composition d’une UGF | traçable | perdue |
| `part_ugf` (« vous ne détenez que 40 % de cette parcelle forestière ») | disponible | indisponible |

C’était donc un cas **dégradé** du croisement, destructif de surcroît,
qui coûtait un bouton, une modale de confirmation et une
prévisualisation dédiée.

Ce qu’on perd : obtenir les parcelles forestières *entières*, y compris
leurs parties hors de la sélection. C’est le comportement voulu pour un
propriétaire — une parcelle forestière qui déborde de son bien ne doit
pas entrer entière dans son plan de gestion, et `part_ugf` dit
précisément quelle fraction il détient.

Retirés avec lui : `onf_projet_from_parcelles()` et ses tests, six clés
i18n devenues orphelines. Un test verrouille l’absence du bouton pour
qu’il ne revienne pas par mégarde.

## nemetonshiny 0.130.0 (2026-08-19)

Recette de la spec 046 exécutée contre le **vrai** service WFS ONF
(forêt domaniale de Chaux), et correction du défaut qu’elle a révélé.

#### Fixed — L’import du parcellaire ONF échouait sur données réelles

`onf_projet_from_parcelles()` plantait dès que le parcellaire forestier
n’avait pas exactement le même nombre de lignes que les parcelles du
projet :

    Error in `[[<-.data.frame` : replacement has 427 rows, data has 1

La cause est l’idiome
`utils::modifyList(projet, list(parcels = parcelles))`, repris de
l’esquisse du brief.
[`modifyList()`](https://rdrr.io/r/utils/modifyList.html) **récurse dans
les listes** — et un `data.frame` en est une : au lieu de remplacer
l’objet `parcels`, il fusionne les colonnes de l’ancien parcellaire avec
celles du nouveau. Erreur immédiate à tailles différentes, et fusion
**silencieuse** à tailles égales, ce qui est pire. Remplacé par une
affectation directe.

Les tests unitaires ne pouvaient pas le voir : leurs fixtures avaient 2
parcelles cadastrales et 2 parcelles forestières, donc la fusion «
marchait » par accident. C’est exactement la configuration qui ne se
produit jamais en vrai, où une poignée de parcelles cadastrales
rencontre des centaines de parcelles forestières. Un test de régression
fixe désormais des tailles volontairement différentes.

#### Changed — Recette §6 validée contre le service réel

| Cas | Attendu par le brief | Mesuré |
|----|----|----|
| Chaux, emprise 4×4 km | ~200 UGF ; 217 parcelles / 2 105 ha / 5,8 s | **213 parcelles / 2 114 ha / 1,1 s** — 189 « Forêt domaniale de Chaux » + 24 « Forêt communale de La-Vieille-Loye » |
| filtre `domaniale` | seules les domaniales subsistent | 394 / 394 ; `autre` → 33, aucune domaniale |
| plaine agricole | « aucune forêt publique » | `status = empty` en 0,4 s |
| service coupé | message d’indisponibilité, repli cadastral | `status = unavailable` en 0,1 s, `NULL` rendu |

Bout-en-bout sur les 427 parcelles réelles : import en 0,1 s (427 UGF,
invariants verts) ; croisement produisant 586 tènements pour 423 UGF,
avec identifiants uniques, invariants verts et surtout un **pavage exact
des parcelles cadastrales à 0,000000 %** — l’invariant qui se serait
cassé en silence.

#### Changed — Le calage cadastral, validé sur cadastre réel

La case « caler les UGF sur les limites cadastrales » reproduit
**exactement** les mesures du brief, sur le vrai cadastre de
La-Vieille-Loye (1 271 parcelles cadastrales × 94 parcelles forestières)
:

|                                  | Brief (cœur) | Mesuré (app) |
|----------------------------------|--------------|--------------|
| Tènements forestiers sans calage | 170          | **170**      |
| Tènements forestiers avec calage | 124          | **124**      |
| Bords cadastraux sans calage     | 13           | **13**       |
| Bords cadastraux avec calage     | 41           | **41**       |

Le réglage était resté non vérifiable tant qu’on l’éprouvait sur un
cadastre *synthétique* : une grille régulière est par construction
désalignée du parcellaire forestier, l’UGF dominante n’y détenait jamais
plus de **30,1 %** d’une maille, contre les **90 %** qu’exige le calage.
Sur cadastre réel la médiane monte à **0,95**, et 41 parcelles sur 64
franchissent le seuil.

Au niveau du projet : 1 422 → 1 365 tènements et 87 → 86 UGF — une UGF
forestière disparaît, ne tenant que des échardes absorbées par l’UGF
dominante.

#### Fixed — Le croisement était 95 fois plus lent que nécessaire

`tenement_import_replace()` pesait **628,9 s** sur ce même croisement,
contre 24,9 s pour tout le calcul du cœur : 96 % du coût. Deux causes,
toutes deux dans l’app :

- pour **chacun** des 1 422 fragments, la fonction intersectait la
  totalité des 1 271 parcelles — et n’utilisait jamais le résultat. Du
  calcul intégralement mort. Le `st_intersects()` qui suivait était lui
  aussi refait par fragment, au lieu d’être calculé une fois via l’index
  spatial ;
- surtout, les comparaisons d’aires appelaient `st_area()` sur des
  géométries portant un CRS. `sf` en relit alors les paramètres à chaque
  appel pour attacher une unité : `CPL_crs_parameters` représentait
  **76,8 %** du temps, quand les intersections GEOS elles-mêmes n’en
  prenaient que 1,14 s. Ces aires ne servent qu’à départager des
  candidates — l’unité n’y joue aucun rôle.

Corrigé : index calculé une fois, calcul mort supprimé, court-circuit
quand un fragment ne touche qu’une parcelle, et comparaisons d’aires sur
des copies sans CRS (les géométries stockées gardent le leur).

**628,9 s → 6,6 s**, à résultat *strictement identique* — mêmes
tènements, mêmes parents, mêmes UGF, même répartition, surfaces au
centième près, invariants verts. Un croisement complet passe de 654 s à
31,5 s. Le gain profite aussi à l’import de découpage QGIS, qui emprunte
la même fonction.

Les versions antérieures à 0.130.0 sont dans
[NEWS-archive.md](https://github.com/pobsteta/nemetonshiny/blob/main/NEWS-archive.md).
