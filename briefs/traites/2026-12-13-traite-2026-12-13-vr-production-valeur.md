# Brief vers nemetonshiny — vue « Production de valeur » (spec 076, lot 2)

> Émis le 2026-12-13 par la mission 246 de nemeton (spec 076 lot 2, annexe A n° 6 et 8 ; spec § 8 de `specs/076-valeur-et-risque/spec-lot2.md`). À traiter **après** la release de `nemeton` qui porte `production_valeur()` (plancher ci-dessous). Copie de référence versionnée côté cœur ; la copie qui transite est dans `~/dev/briefs/vers-nemetonshiny/`.

## Règles de la maison

Aucune logique métier dans `mod_*.R` : la vue appelle `production_valeur()` (exportée par `nemeton`) et affiche ce qu'elle rend. Tous les textes passent par `i18n$t("clé")` (FR/EN, `TRANSLATIONS`). Ne rien recalculer dans l'app (pas de δ, de taux, de part, de statut). Un champ `NA` s'affiche « non calculable » avec sa raison, **jamais 0**.

## Plancher de version

`nemeton` ≥ **la première version stable qui contient `production_valeur()`** (la release suivant `2026.12.10` ; version exacte à lire sur `gh release list`, pas sur le clone local). Poser ce plancher dans `DESCRIPTION` (`Imports: nemeton (>= …)`) une fois la release publiée. Avant, la fonction n'existe pas : ne pas la proposer.

## Appel

```r
production_valeur(inventaire_t1, inventaire_t0 = NULL, flux = NULL,
                  accroissement_diametre = NULL, tarif_volume = NULL, date_calcul = NULL,
                  prix = NULL, prix_t0 = NULL, deflateur = NULL,
                  taux_proprietaire = NULL, statut_foret = NULL)
```

Mêmes entrées que `bilan_valeur_risque()` (inventaires par `inventaire_depuis_projet()`, `flux`, `prix`, `deflateur`, `taux_proprietaire`, `statut_foret` : réutiliser ce que l'onglet « Valeur & risque » du lot 1 fournit déjà), plus :

* `tarif_volume` : `data.frame(essence, type, numero)`, type Schaeffer `SCHR`, `SCHI`, `SCHL`, `SCHTL`. Sans entrée pour une essence : `NA`, raison `tarif_absent`.
* `accroissement_diametre` : table **sans valeur par défaut** (`essence`, `classe_diametre_cm`, `accroissement_cm_an`, `convention_classe`, `grandeur`, `ecorce`, `source`, facultative `n_arbres`). L'app ne l'invente pas : tant qu'elle n'a pas de source (la production depuis l'IFN est au lot 3), elle la laisse `NULL` et la vue dit « production de référence non calculable sans table d'accroissement ».

## Ce que la vue montre (les neuf points du § 8)

1. **Accroissement net** (`mode == "mesure"`, `libelle`) ou **accroissement de référence** (`mode == "reference"`, source de la table affichée). Afficher `production$delta_eur_ha_an`, le `statut`, la `fourchette` (`delta_eur_ha_an` = c(bas, haut), `methode` « appariée » / « indépendante ») et la phrase « net de la mortalité naturelle et, tant que le lot 3 n'est pas là, des pertes non observées ». Si δ < 0 : « décroissance nette ».
2. **Effet de volume / effet de composition (bois mieux payés)** : barre empilée (`part_volume_eur_ha_an`, `part_composition_eur_ha_an`, `part_composition_pct`). En mesuré, la composition est étiquetée « indicatif (recrutement non séparé) ». Si elle n'est pas mesurable (`part_composition_non_mesurable`) : « la grille de prix n'a pas de classes de diamètre », pas 0 %. **Jamais le mot « prix »** pour cet effet.
3. **Taux de fonctionnement** (`taux_fonctionnement$valeur`) avec son dénominateur (`denominateur`, `vc_eur_ha` : capital moyen de la forêt), le taux r utilisé (`taux_r`) et sa source (`source_taux_r`), l'`ecart`, et la mention « avant prise en compte du risque ».
4. **Taux de prélèvement** (`prelevement$taux_volume`, `taux_valeur`) avec repère à 100 % et `lecture` (`stable`, `capitalisation`, `decapitalisation`). En référence : `nature` « de référence, brut, arbres sains », libellé « non comparable à l'IFN ».
5. **Écart référence − mesuré** (`ecart_reference_mesure_eur_ha_an`) avec ses trois causes (`ecart_reference_mesure_causes` : vigueur des arbres sains, recrutement, mortalité) ; seulement si les deux modes sont calculés.
6. **Effet des cours** : poste « pour mémoire », hors du calcul (`effet_des_cours$reevaluation_pour_memoire_eur`) ; « non mesuré » sans `prix_t0`.
7. **Tableaux par classe et par UGF** (`par_classe`, `par_ugf`, mode mesuré) : rappeler `niveau` (arbre / classe) et la méthode. Un δ à la classe n'est pas comparé à un δ à l'arbre. `par_ugf$variation_capital_eur_ha_an` est **net** du retrait des ventes non exploitées (celle de `bilan_valeur_risque()` est brute) : ne pas mettre les deux colonnes côte à côte sans l'écrire. Pas de parts de volume ni de composition par UGF ni par classe (spec D84) ; `vc_eur_ha` n'existe qu'à l'échelle de la forêt.
8. **Sans second inventaire ni table** : capital seul, « production non calculable » (`libelle`). Sans sommier : δ affiché ; taux de prélèvement mesuré et ventes sans lot dépendent du sommier, le dire.
9. **Infobulle P4** : « δ ne remplace pas `p4_gain_valeur` ».

## Libellés imposés

« accroissement net », « accroissement de référence », « effet de volume », « effet de composition (bois mieux payés) », « taux de fonctionnement », « taux de prélèvement », « avant prise en compte du risque », « pour mémoire », « production non calculable », « décroissance nette », « brut, arbres sains, non comparable à l'IFN ». Ne pas écrire « effet prix ».

## À traduire (i18n, FR/EN)

**Statuts** (`statut`) : `complet`, `indicatif`, `sans_second_inventaire`, `sans_accroissement`, `croissance_nulle_ou_negative`. Un résultat `NA` n'est jamais présenté comme `complet`.

**Raisons d'un statut `indicatif`** (`indicatif_raisons`) : `part_composition_non_mesurable`, `vente_sans_volume`, `tarif_different`, `precomptage_different`, `coupes_apres_inventaire`, `accroissement_net_negatif`, `recrutement_non_separe`, `deflateur_annee_non_publiee`, `gradient_prix_negatif`, `ecorce_sous_ecorce`, `prix_date_apres_t1`, `essence_nouvelle`, `essence_disparue`, `tarif_absent`, `prix_classe_suivante_absent`, `accroissement_absent`. Reprendre aussi celles du lot 1 déjà traduites (`id_placette_absent`, `fourchette_non_calculable`, `ventes_sans_lot_recentes`, …).

**Avertissements et erreurs à relayer, dans la langue de l'utilisateur, sans les avaler** (classes de condition) : `nemeton_vr_prod_accroissement_colonne` (erreur : colonne obligatoire absente), `nemeton_vr_prod_accroissement_invalide` (erreur : valeur négative, non finie ou hors énumération), `nemeton_vr_prod_accroissement_absent`, `nemeton_vr_prod_classe_sans_prix`, `nemeton_vr_prod_essence_nouvelle`, `nemeton_vr_prod_essence_hors_inventaire`, `nemeton_vr_prod_precomptage`, `nemeton_vr_prod_tarif_invalide` (erreur), plus les `nemeton_vr_*` du lot 1 (`nemeton_vr_deflateur_manquant`, `nemeton_vr_taux_invalide`, `nemeton_vr_plan_inconnu`, …).

## Échantillons terrain

* Pour développer et tester la vue sans projet réel : les jeux d'essai de `nemeton`, `tests/testthat/fixtures/valeur_risque/outils-lot2.R` (forêt fictive d'une UGF de 10 ha, chêne sessile, classes 40 et 45 cm ; accroissement 0,4 et 0,3 cm/an ; chiffres de référence : δ ≈ 121,37 €/ha/an en `reference` ; en `mesure` (L2-T5), croissance 10 700 €, δ ≈ 213,91 €/ha/an, avec un lot de 30 m³ vendu 2 100 €).
* Ensuite un projet réel avec sommier et deux inventaires : **à nommer par Pascal** (il n'y en a pas de désigné à ce jour).

## Retour attendu

Une PR dans `nemetonshiny`, selon son `CLAUDE.md`. Déplacer ce brief dans `~/dev/briefs/traites/` une fois traité.
