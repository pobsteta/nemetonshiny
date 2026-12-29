# nemetonshiny 2026.12.8.9000 (développement)



## Groupe « Peuplement » du sous-onglet Station (mission 382)

* Les UGF dont un contour se croise sont lues (réparées en Lambert 93) au lieu
  d'afficher « pas encore d'UGF » ; une lecture qui échoue est désormais dite. /
  Self-intersecting management units are read; read errors are reported.
* Atlas : les sous-onglets sont dans l'ordre Sélection, Station, Synthèse.
* Un livrable actif **par producteur** : importer typopeuplement n'écarte plus
  celui de sylvostation ; l'effet de la gestion lit toujours le groupe
  « Station ». / One active deliverable per producer.
* Sélecteur en deux groupes ; « Peuplement » : hauteur potentielle, son
  incertitude (m), types de peuplement. Mentions, péremption et moyennes suivent
  la couche affichée. / New **Stand** layer group.
* `accord_cle` à `null` : « Accord de clé : sans objet » et la raison. L'**import**
  d'un tel contrat demande un nemeton postérieur à la v2026.12.27, et l'app le
  dit si le nemeton installé est trop ancien. Aide d'import par producteur ;
  bandeau de péremption propre au peuplement.
* Aucune première lecture tant que les sous-onglets Station et Événements sont
  cachés (les couches de Station sont relues une fois si le livrable change) ;
  des UGF créées après l'ouverture sont prises en compte ; légende CarHab avec
  le nom des habitats ; noms de bandes traduits.
