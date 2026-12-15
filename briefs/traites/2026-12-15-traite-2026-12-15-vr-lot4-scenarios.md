# Brief vers `nemetonshiny` — onglet « Scénarios » de Valeur & risque (lot 4)

> Mission 262 (nemeton), le 2026-12-15. Spec : `specs/076-valeur-et-risque/spec-lot4.md` (§ 4 à 8, § 12 D108 à D111, annexe A n° 9). Suite du brief du lot 3 (`2026-12-14-vr-lot3-risque.md`). **Ne rien calculer côté app** : tout vient des fonctions exportées de `nemeton`. La copie de référence est la spec, dans le dépôt `nemeton`.

## Plancher de version

`nemeton` >= la première release stable qui contient `coefficient_climatique()`, `test_de_crise()`, `simulation_rotation()`, `tableau_regret()` et `bilan_elargi()` (la release qui suivra la PR de la mission 262 ; la version `.9000` du dépôt ne suffit pas). À vérifier par `gh release list` côté nemeton, jamais par le clone local.

## Ce qu'il faut afficher

1. **`k_climat` en deux scénarios** : `coefficient_climatique(x, k_climat)` avec `0,96` (« tendance observée », source dérivée IGN 2023 et 2024) et `0,8` (« climat dégradé », provisoire), à côté du central (`1`). Montrer `delta_k`, la décision et le temps net. `k_climat` ne touche que la croissance : ni prix, ni λ, ni d. `k_superieur_a_1` si `k > 1` (accepté, dit).
2. **Test de crise** : `test_de_crise()` rend la **perte physique** (bois emporté, en valeur avec `d`, D105) et l'**effet des cours** (baisse π sur le bois sain restant, temporaire) **séparément ; ne jamais les additionner**. Montrer aussi le temps de reconstitution, `sensibilite_duree_pi` (2 et 6 ans autour de 3) et, si fourni, le carbone du sinistre.
3. **Graphique de la traîne** (`simulation_rotation(risque)$valeurs$histogramme`) : histogramme par tranches de 5 ans (colonnes `borne_inf`, `borne_sup`, `libelle`, `n`), **dernière tranche « 70 ans et plus »** (censurés compris ; somme = `n_tirages`), **jamais d'axe tronqué**. Trois repères : **sans sinistre** (`T_sans_sinistre`), **médiane** (`mediane`), **seuil de prudence** (`T_prudence`, durée tenue neuf fois sur dix, 10 % réglable). Un quantile dont l'intervalle touche la censure porte `libelle` « > 100 » : l'afficher tel quel. **Explication en trois phrases** (texte de l'app, à traduire) : (a) chaque histoire tire les sinistres année après année ; (b) la médiane est la durée atteinte une fois sur deux, le seuil de prudence celle tenue neuf fois sur dix ; (c) la queue à droite, ce sont les histoires avec sinistres répétés. **Tableau** « nombre de sinistres, part des histoires, rotation médiane » = `par_nombre_sinistres` (`libelle` 0, 1, 2, « 3 et plus » ; `part` ; `mediane`) ; `part_sans_sinistre_systemique` avec son intervalle de Wilson. Afficher `graine`, `n_tirages` et l'erreur de Monte-Carlo (`moyenne$erreur`). Avec `fourchette = TRUE`, trois jeux (`bas`, `central`, `haut`) : montrer la fourchette, jamais un seul chiffre.
4. **Valeur, pas volume (D108)** : la sortie principale `valeurs$valeur` est **en euros** (`perte_annuelle_moyenne` = part du capital, `perte_annuelle_moyenne_eur`, `devise`). `valeurs$volume` n'existe en chiffres que si le lot 3 fournit `d_volume` ; sinon `volume_non_disponible = TRUE` (raison `part_perdue_volume_absente`) : **afficher « volume non disponible », jamais la valeur sous le libellé volume**. `mesure_sans_sinistres_non_simule` : seule la borne favorable `T = K/G` est rendue (`borne_favorable`), à dire « favorable ».
5. **Tableau de regret** : `tableau_regret(classes)` rend `W` et `regret` (options × scénarios), `regret_maximal`, `option_regret_minimal` (jamais « recommandée »), `ex_aequo`. Libellés imposés ci-dessous. Une entrée manquante d'une classe laisse **toute la matrice à `NA`** (D110) avec la raison `entree_manquante:<classe>:<entree>` (`capital`, `gain_valeur`, `pertes_retirees`) : nommer la classe et l'entrée à l'écran, ne pas masquer des lignes.
6. **Bilan élargi** : `bilan_elargi()` à côté du bilan bois (qui ne change pas). **Trois prix du carbone affichés avec leur sens** : valeur de l'action pour le climat (défaut, édition de mars 2025, provisoire), Label bas-carbone (35 €/tCO₂, 20 à 70 en forêt), quota européen (observation du jour, daté). **Biodiversité en deux groupes** : « sensibles à la gestion » (`$sensibles`) et « contexte » (`$contexte`), **une ligne par indicateur**, `raison` en **colonne-liste** (plusieurs raisons possibles par ligne : les afficher toutes) ; aucun euro, aucune somme, aucune colonne `total`.

## La valeur du carbone est déflatée (D111)

La valeur du carbone est **en euros de l'année du bilan** : l'afficher avec `euros_annee_resultat`, et garder `valeur_avant_deflateur_eur` en info-bulle. Raisons : `deflateur_manquant` (indice absent : valeur `NA`, pas d'erreur) et `annee_absente`. Un seul inventaire : `ΔC = NA` (`second_inventaire_absent`), stock aérien rendu sans valeur en euros. Contrôle IGN 81 tC/ha affiché, jamais bloquant.

## Libellés imposés (à répéter dans l'écran)

* « Les aléas et les années sont supposés indépendants, y compris vis-à-vis du climat » (décision n° 5 de Pascal, 2026-12-12), près de toute valeur simulée ; tirer `hypotheses` de la sortie (déjà accentuées).
* « Le regret est une information, pas une recommandation. Le minimax dépend des options proposées : ajouter une option peut changer le classement des autres. » (Chernoff 1954 ; Milnor 1954.)
* « La biodiversité n'est pas monétisée ; elle ne s'ajoute ni au bilan bois ni au carbone. »
* « Carbone aérien seul » : sol, litière et racines exclus (`reservoirs_exclus`) ; les arbres vivants ne font que 45 % du carbone de l'écosystème.
* Statut `indicatif` tant que `vr_scenarios_parametres.yml` est provisoire : le dire. Frais de vente, impôts, reboisement et aménités ignorés (regret).

## Raisons et statuts à traduire (i18n, `i18n$t()`, FR/EN)

Rien en littéral. Au minimum : `parametres_provisoires`, `pi_provisoire`, `duree_pi_provisoire`, `k_superieur_a_1`, `crise_apres_horizon`, `d_absent`, `r_absent`, `delta_absent`, `duree_absente`, `duree_nulle`, `capital_nul`, `surface_absente`, `pertes_retirees_absentes`, `gain_nul`, `rotation_infinie`, `seuil_decision_defaut`, `stock_carbone_absent`, `part_perdue_volume_absente`, `part_perdue_volume_absente_d_utilise`, `part_perdue_borne_haute`, `volume_non_disponible`, `valeur_non_disponible`, `mesure_sans_sinistres_non_simule`, `ugf_ecartees`, `p4_absent`, `regret_minimal_ex_aequo`, `regret_non_calculable`, `une_seule_option`, `entree_manquante:<classe>:<entree>` (motif : traduire le gabarit, insérer classe et entrée), `second_inventaire_absent`, `volumes_absents`, `methode_differente`, `lidar_sous_echantillonne`, `proxy_teledetection`, `indicateur_absent`, `deflateur_manquant`, `annee_absente`, `capital_absent`, `fraction_par_defaut`, `fraction_par_groupe`, `annee_hors_trajectoire`. Statuts : `complet`, `indicatif`, `p4_absent`. Valeurs de `perimetre` (réservoirs du carbone) : `part_aerienne_seule_incluse`, `exclu` (à traduire aussi). Comparaison faite à la reprise 1 : la liste ci-dessus a été confrontée à toutes les chaînes de raison et de statut de `R/vr_scenarios.R`, `vr_simulation.R`, `vr_regret.R` et `vr_bilan_elargi.R` ; elle est complète. Toutes les `hypotheses` rendues par ces fonctions sont accentuées : les afficher telles quelles. Lire la liste réelle dans `indicatif_raisons` et prévoir un libellé de repli pour une raison inconnue (ne jamais planter, ne jamais afficher la clé brute sans repère). `NA` n'est jamais 0.

## Entrées à fournir

`simulation_rotation()` prend la sortie de `risque_valeur()` (qui garde `ugf` et `valeur` pour elle), en option `rotation = temps_rotation_capital(...)` ; `n_tirages` >= 100 (`nemeton_vr_n_tirages_trop_petit`), `horizon_ans` entier positif (`nemeton_vr_simulation_horizon`). `tableau_regret()` : une ligne par classe de diamètre (`classe`, `capital`, `gain_valeur`, `pertes_retirees`), `parametres = list(r =, d =)` (`r_absent` / `d_absent` sinon) ; une erreur typée `nemeton_vr_regret_*` ou `nemeton_vr_crise_*` s'affiche, elle ne plante pas l'app. `bilan_elargi()` n'a **pas** de `parametres` : `prix_carbone` est `NULL`, un nombre ou une liste (édition `fs_2025` ou `fs_2019`).

## Échantillons terrain

Avant de livrer l'écran, tester sur au moins : un hêtre/frêne (Q11), une pessière (crise : π épicéa), un chêne sessile, une forêt à un seul inventaire (ΔC `NA`), une forêt sans `d_volume` (« volume non disponible »). Vérifier qu'aucun `NA` ne s'affiche comme 0 et que la traîne somme bien à `n_tirages`. **Points au sol pour Pascal** (spec, annexe C) : prix récent d'un lot sain et d'un lot scolyté d'épicéa, π hêtre/chêne de qualité secondaire, prix réellement payé d'un certificat LBC forestier dans la région.

## Hors périmètre

Aléas corrélés (piste : série annuelle DSF), prix variables dans la simulation, sol et litière du carbone : hors lot 4.
