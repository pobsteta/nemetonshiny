# Brief vers `nemetonshiny` — onglet « Risque » de Valeur & risque (lot 3)

> Mission 255 (nemeton), le 2026-12-14. Spec : `specs/076-valeur-et-risque/spec-lot3.md` (§ 11, annexe A n° 9). Suite du brief du lot 2 (`brief-nemetonshiny-vr-production-valeur.md`). Le graphique de la traîne relève du lot 4, pas de ce brief. Ne rien calculer côté app : tout vient des fonctions exportées de `nemeton`.

## Plancher de version

`nemeton` >= la première release stable qui contient `risque_valeur()`, `temps_rotation_capital()`, `ifn_mortalite()` et `ifn_accroissement_diametre()` (la release suivant la PR de la mission 255 ; la version `.9000` du dépôt ne suffit pas). À vérifier par `gh release list` côté nemeton, jamais par le clone local.

## Ce qu'il faut afficher

1. **Perte si sinistre** : `risque_valeur()` rend la perte par hectare et pour la forêt, par aléa (`incendie`, `tempete`, `secheresse_sanitaire`, `abroutissement`), avec `portee` (`systemique` / `localisee`).
2. **ℓ en fourchette** : `ell` en `bas` / `central` / `haut` par aléa, avec `calage$niveau` et `calage$niveau_fond` (SER, GRECO, national, `greco_agrege`, `national_agrege`). Le calage IFN passe `mortalite = ifn_mortalite(...)` ; un calage sommier est rendu à côté (`calage_sommier`), non injecté dans ℓ.
3. **Décision et son incertitude** : `decision` (règle en fourchette selon `mode_delta` : `p4`, `reference`, `mesure_avec_sinistres`, `mesure_sans_sinistres`) ; montrer la fourchette, jamais un seul chiffre.
4. **Pertes** : `comptes_actifs$pertes_catastrophiques`, `pertes_naturelles` (+ `_m3`), `pertes_naturelles_source` (`observe`, `estime_ifn`, `NA`). `NA` = non connu, **jamais 0**. Limite connue (D99) : un sinistre sans UGF rend `NA` la croissance de chaque UGF de `par_ugf`.
5. **Temps de rotation** : `temps_rotation_capital()` rend `vol` (`brut`, `net_fond`, `net_risque`) et `val` (`reference`, `mesure`, `net`), chacun `bas` / `central` / `haut` + `raison`. Afficher la raison quand la valeur est `NA`.

## Raisons `NA` et statuts à traduire (i18n, `i18n$t()`, FR/EN)

Rien en littéral. Au minimum : `prix_classe_non_applique`, `second_inventaire_absent`, `qualite_non_ventilee`, `table_accroissement_absente`, `mercuriale_classe_qualite_absente`, `mercuriale_colonnes_absentes`, `prix_mercuriale_differents`, `delta_reference_absent`, `donnee_absente`, `rotation_infinie`, `production_absente`, `volume_absent`, `ugf_sans_volume`, `ugf_sans_risque`, `part_perdue_volume_absente`, `production_synthetique`, `accroissement_sains_borne_haute`, `pertes_catastrophiques_dans_delta`, `mortalite_ignoree_mode_p4`, `ifn_mortalite_absente`, `lambda_provisoire`, `essence_sans_correspondance`, `ser_inconnue`, `calage_absent`, `calage_non_injecte_dans_ell`, `r_ref_provisoire`. Statuts : `complet`, `indicatif`. Lire la liste réelle dans `indicatif_raisons` et prévoir un libellé de repli pour une raison inconnue (ne jamais planter, ne jamais afficher la clé brute sans repère).

## Libellés imposés (à répéter dans l'écran)

* « Les aléas et les années sont supposés indépendants » (décision n° 5 de Pascal, 2026-12-12 ; spec § 11), près de toute valeur de risque.
* Statut `indicatif` tant que les paramètres de `vr_risque_parametres.yml` sont provisoires : le dire.
* En mode `p4`, les ℓ du **temps de rotation net en valeur** sont non calés même si l'IFN est fournie (`mortalite_ignoree_mode_p4`) ; le temps en volume, `m_fond` et `niveau` restent calés. Attention : `risque_valeur()` cale toujours en `p4` : deux jeux de ℓ existent pour les mêmes entrées, ne pas les mélanger à l'écran. Hors `p4`, l'abroutissement est exclu de la rotation par défaut ; **en `p4` tous les aléas sont retirés** (D102), abroutissement compris.
* « Prix de classe par qualité » (D43) : si `prix_classe_non_applique`, dire que le temps de référence est calculé au delta et au capital de l'UGF, sans le prix pondéré.

## Entrées à fournir

`ifn_mortalite()` et `ifn_accroissement_diametre()` lisent l'export IFN (long, à mettre en cache côté app) ; le champ `source` de la table d'accroissement dit la campagne, le filtre d'arbres et l'imputation d'IR5 : l'afficher en info-bulle. `production_args` (`inventaire_t1`, `tarif_volume`, `deflateur`) ne doit pas contenir `prix` ni `accroissement_diametre` (erreur `nemeton_vr_rotation_args`).

## Échantillons terrain

Avant de livrer l'écran, le tester sur au moins : une forêt à chêne sessile (CHSE, ESPAR 03), une pessière (épicéa), une pinède maritime des Landes, un cas hêtre/frêne (Q11 de la spec), et une forêt sans `sinistres.csv` (pertes `NA`). Vérifier qu'aucun `NA` ne s'affiche comme 0.

## Hors périmètre

Graphique de la traîne, scénarios, coefficient climatique : lot 4.
