# Mission 105 - note d'alignement (plan d'actions P4 dans l'app)

Lecture faite sur `origin/main` 55f3f1677 (partie A fusionnee). Le brief (partie B) a ete ecrit sans lire l'app ; cette note repond aux questions ouvertes 1, 2 et 6 en lisant le code.

## Ou vit quoi aujourd'hui

| Sujet | Existant |
|---|---|
| Service du plan d'actions | `R/service_action_plan.R` : fichier `data/action_plan.json` (`load_action_plan()`, `save_action_plan()`, `validate_action()`, CRUD, audit). Module `R/mod_action_plan.R` (Kanban, onglet « Plan d'actions »). |
| Appel LLM | `R/service_llm_async.R` : `llm_chat_async(system, prompt)` (promesse, worker `future`, mode `nemetonshiny.llm_inline` pour les tests), qui appelle `create_llm_chat()` (`R/mod_family.R`, `ellmer::chat_*`, repli de modele `R/service_llm.R`). Le plan actuel passe par `plan_ia_task` (`ExtendedTask`) dans `mod_action_plan.R`. |
| Profils | `R/llm_prompts.R` : `load_expert_profiles()` lit `inst/experts/*.yml` (champs `label`, `prompt` FR/EN ; un champ en plus est ignore), `build_system_prompt(langue, expert)`. Les profils internes `planificateur` et `regeneration` sont exclus des choix utilisateur (`.INTERNAL_EXPERT_KEYS`). |

## Question 1 - champs actuels d'une action du plan

`validate_action()` et l'en-tete de `service_action_plan.R` : `id`, `ug_id`, `type` (liste fermee : coupe_rase, eclaircie, depressage, plantation, regeneration, cloisonnement, desserte, observation, protection, entretien, autre), `type_libre`, `intensite`, `annee_cible` (entier 1..horizon, decalage depuis `annee_base`), `duree`, `priorite` (haute, moyenne, basse), `objectifs_lies` (codes de famille), `quantite` {volume_m3, surface_ha, nb_tiges, rdi, cout_eur, revenu_eur}, `statut` (proposee, validee, planifiee, realisee, abandonnee, avec transitions), `source` {origine, extrait_texte}, `commentaire`, `cree_par/le`, `modifie_par/le` ; plus un `audit` au niveau du plan. Fichier en `version: 1`, sans migration.

Aucun champ ne porte une option, un tableau (coupes/travaux/aucun), une regle, des valeurs P4, une version de parametres ou un profil. Champs a ajouter, tels que le brief les veut : `option`, `tableau`, `libelle`, `annee`, `justification`, `arbitrage`, `conflit_profils`, et pour la tracabilite `regle`, valeurs P4, `version_parametres`, `version_regles`, `profil`, `origine` (llm ou repli).

**Choix (le plus prudent et reversible, a trancher par Pascal)** : ne pas greffer ces champs sur `action_plan.json`. Une action P4 n'a pas de `type` Kanban naturel (le faire correspondre a `eclaircie` ou `observation` serait une invention), et le fichier existant ne se migre pas. Le plan P4 vit dans son propre fichier versionne `data/plan_p4.json` ; un projet existant n'a pas ce fichier et se charge a l'identique, `action_plan.json` n'est ni lu ni ecrit. Les statuts reprennent les mots du Kanban (proposee, validee, abandonnee) pour qu'un pont soit possible. Le pont vers le Kanban (une action P4 validee devient une action du plan) est une decision de perimetre : question ouverte 1.

## Question 2 - le LLM choisit-il librement ou dans une liste ?

**Librement.** `build_action_plan_prompt()` donne au LLM les commentaires de synthese et de famille, la liste des `ug_id` autorises et la liste des `type` ; il invente les actions, leur quantite et leur calendrier, et `parse_action_plan_response()` ne rejette que les actions qui violent `validate_action()` (une action invalide est ignoree, les autres sont gardees). Aucune liste de candidates, aucune priorite fournie, aucune garde de vocation.

Le plan P4 inverse cela : le LLM recoit les options calculees par le coeur (`p4_options()`, contexte `p4_contexte_llm()`), en retient une par UGF dans cette liste fermee et la redige ; la sortie est validee contre un schema strict (toute violation rejette toute la reponse, remplacee par le plan degrade du coeur). Les deux plans coexistent : le generateur libre existant n'est pas modifie.

## Question 6 - ou sont exposes les conflits entre profils ?

**Nulle part.** Le profil se choisit a chaque generation (`input$expert_profile`) et rien ne compare deux profils : ni champ, ni affichage. Le plan P4 ajoute `conflit_profils` : le LLM y nomme, parmi les cles de profil connues, ceux qui auraient choisi autrement, **si c'est connu** (sinon liste vide). C'est une indication a l'utilisateur, affichee telle quelle ; **l'app ne resout aucun conflit et ne recalcule rien** : l'utilisateur tranche en acceptant, modifiant ou rejetant. Les cles inconnues sont rejetees (la reponse entiere) pour qu'un nom invente ne s'affiche pas.

## Valeurs provisoires de `poids_p4` (a relire par Pascal)

Le tableau ne cite que des fichiers qui existent dans `inst/experts/`. `CLAUDE.md` liste un profil « Proprietaire prive » (`proprietaire_prive`) qui n'a pas de fichier : dans l'app il est porte par `owner` (alias `owner` -> `proprietaire_prive` du corpus RAG, `R/service_rag.R`), range donc sous `owner`. De meme `hunter` porte le profil « Chasseur ».

Regle de la fiche : `fort` si P est une famille prioritaire du profil, `faible` pour le naturaliste, `moyen` sinon. Les profils dont la liste est « Toutes » (gestionnaire expert, chercheur) sont mis a `moyen` : « toutes les familles » ne designe pas P en particulier. Les profils historiques sans liste dans `CLAUDE.md` ont ete classes d'apres leur prompt (`owner`, `producer` : rentabilite et production, donc `fort` ; `manager`, `hunter`, `adaptation_climat`, `generalist` et les deux profils internes : `moyen`).

| fort | moyen | faible |
|---|---|---|
| gestionnaire_onf, gestionnaire_coop, elu_regional, industrie_bois, bucheron, investisseur, owner, producer | gestionnaire_expert, chercheur, proprietaire_public, technicien, elu_local, hunter, citoyen, manager, adaptation_climat, generalist, planificateur, regeneration | naturaliste |

## Decisions de sens prises par prudence (a confirmer)

1. **UGF sans option a arbitrer** (decision equilibre sans alea au-dessus du seuil, ou toutes les options ecartees par une garde : UGF 2 et 4 de la foret de reference) : aucune action dans le plan, l'UGF est listee « sans option a arbitrer » avec ses candidates. Le plan degrade du coeur ne les rend donc pas non plus. Le brief dit que le LLM « retient une option par UGF » ; ces UGF n'en ont pas.
2. **UGF en signal seulement** : l'unique choix est la pseudo-option `acquisition` (l'action `inventaire_terrain` du coeur). Toute autre option est rejetee.
3. **Reponse non conforme** : rejetee en bloc (une UGF qui a un choix et qui manque est un rejet), pas de reprise partielle. Le motif de chaque violation est montre a l'utilisateur.
4. **Plan degrade** : par UGF, l'option retenable non dominee de plus haut `p4_net_apres` (egalite : `conserver`), ou l'acquisition ; titre = nom traduit de l'option, justification et arbitrage vides, annee = annee de base.
5. **Ordre du plan** : acquisitions, puis classement principal (rang du coeur), puis UGF concentrantes, puis les autres, dans l'ordre du coeur ; l'app ne calcule aucun rang.
6. **Seuils d'alerte des profils** : aucun profil n'en definit aujourd'hui. Le crochet `garde_profil` est branche sur le champ facultatif `p4.seuil_p4_net_min` d'un profil (option dont le P4 net apres est plus bas : ecartee) ; aucun profil livre ne le renseigne.
7. **Surcharge par projet** des regles du coeur : `metadata$p4_regles_actions` (comme `metadata$p4_parametres` pour les parametres).
8. **Annee** : `AAAA` ou `AAAA-AAAA`, dans [annee de base, annee de base + horizon] ; modifier un plan enregistre vaut acceptation.

## Decisions de Pascal du 2026-11-28

Pascal a tranche les trois questions de sens posees apres la relecture. Elles remplacent, ci-dessus, les points 3, 4 et 5 des « Decisions de sens prises par prudence » (UGF sans option, plan degrade, ordre du plan).

1. **Plan degrade : aucun choix, l'utilisateur choisit.** La regle « option non dominee de plus fort `p4_net_apres` » est retiree. Pour chaque UGF qui a des options, l'action de repli est creee sans option retenue (`option` et `tableau` vides, origine `repli`, statut `proposee`, titre et justification vides). Elle porte les options du coeur avec `p4_net_apres`, le gain de P4, les effets (P, R, E) et la mention dominee ou non. L'utilisateur choisit une option dans l'interface : `option` et `tableau` sont fixes a partir des donnees du coeur, puis il accepte, modifie ou rejette. Une action sans option ne peut pas etre validee (accepter et modifier sont refuses et desactives ; rejeter reste permis). Le format reste en version 1 (jamais publie) ; la lecture accepte `option = ""` seulement pour une action `repli` dont le statut n'est pas `validee`, ou pour une action `coeur`.
2. **Priorites : les trois listes du coeur, separees.** L'ordre fondu est supprime. Le panneau montre un bloc par liste de `p4_prioriser()` : classement principal (ordre du coeur : rang et manque a gagner), UGF concentrant un alea, acquisitions. Chaque bloc suit l'ordre du coeur ; l'app n'en compose aucun. Chaque action garde sa liste (champ `liste` : `principal`, `concentrante`, `acquisition`), liste fermee verifiee a la lecture, et son rang du coeur s'il existe. **Deux ajouts de l'app, a confirmer** : `autre` pour une UGF qui a des options mais n'est dans aucune des trois listes (UGF 5 de la foret de reference, qui serait sinon sans bloc), et `sans_option` (point 3). Une UGF presente dans plusieurs listes du coeur est rangee dans une seule, par priorite acquisition, principal, concentrante ; son appartenance a la liste des concentrantes reste visible (`alea_concentrante`).
3. **UGF sans option : une action a valider.** Chaque candidate retenue du coeur pour une UGF sans option (ex. `coupe_accroissement` pour l'UGF 2) entre au plan comme action `proposee`, origine `coeur` (nouvelle valeur de la liste fermee), sans redaction du LLM. Elle reprend `regle`, `tableau`, le libelle et les valeurs P4 de la candidate. Le LLM ne la recoit pas a arbitrer et le validateur ne lui demande aucune reponse. Une action par candidate ; une coupe ne passe jamais hors des vocations qui recoltent. Pour l'UGF 4 de la foret de reference, le coeur ne rend aucune candidate : aucune action.
4. **Pont vers le Kanban : rien ne change.** Le plan P4 reste a part (`data/plan_p4.json`) ; le pont vers le plan d'actions Kanban est renvoye a une mission suivante (decision de Pascal du 2026-11-28).
