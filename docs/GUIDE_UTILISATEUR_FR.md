# Tableau de bord ICSM Mali – guide d'utilisation

Le tableau de bord traite les données de l'ICSM sans écrire de code. Vous importez des fichiers Excel, vous cliquez sur **Lancer**, puis vous téléchargez le classeur produit.

## Lancer le tableau de bord sur un ordinateur
Tant que le tableau de bord n'est pas publié en ligne :
1. Installez R (version 4.3 ou plus récente) et RStudio, puis installez les packages listés dans `README.md`. C'est à faire une seule fois.
2. Ouvrez `MLI_JMMI_Dashboard.Rproj` dans RStudio.
3. Tapez `shiny::runApp()` dans la console. Le tableau de bord s'ouvre dans le navigateur.

## Chaque mois, dans cet ordre

| Moment | Étape 1 (choix) | Fichiers à importer | Classeur produit |
|---|---|---|---|
| Pendant la collecte (chaque jour) | Suivi quotidien | Export Kobo (.xlsx) + outil Kobo | `MLI_ICSM_<mois>_maj_quotidienne_….xlsx`, avec notamment : **Manques_a_combler** (où relever encore des prix, cercle par cercle), **Nombre_Prix** (rouge = aucun prix ; orange = 1 ou 2 prix, pas assez pour le MEB ; jaune = 3 prix, sous l'objectif de 4 : continuer la collecte), prix médians, **Enqueteurs** (points à vérifier par enquêteur) |
| Fin de la collecte | Nettoyage → Pour suivi | Export Kobo + outil Kobo | `MLI_ICSM_<mois>_suivi_a_verifier_….xlsx`, à remplir par l'équipe de suivi |
| Après la revue | Nettoyage → Finale | Export Kobo + outil Kobo + classeur « suivi à vérifier » **rempli** ; vérifier les taux EUR et USD | `REACH_MLI_Dataset_ICSM_<Mois>-<Année>.xlsx` (données nettoyées, prix en euros et en dollars) |
| Ensuite | Analyse mensuelle | Classeur « Finale » (+ classeur d'analyse du mois précédent, facultatif) | `REACH_MLI_Analyse_ICSM_<Mois>-<Année>.xlsx` (prix médians, coût du panier alimentaire du MEB, score de fonctionnalité, analyse descriptive par cercle ; seulement avec le mois précédent : évolution du MEB et **évolution des prix**) et la **page de synthèse** `REACH_MLI_Synthese_ICSM_<Mois>-<Année>.html` (second bouton de téléchargement ; carte du MEB par cercle, du bleu clair au bleu foncé selon le coût, et fonctionnalité des marchés : score par cercle et par dimension, accès, disponibilité, stocks, approvisionnement, clients et vendeurs) |

## Pendant la collecte : le suivi quotidien
- **Manques_a_combler** (premier onglet) : une ligne par cercle évalué. Elle indique :
  - les articles qui n'ont pas encore 4 prix et combien de prix il reste à relever (ex. « Tomates 2/4 ») ;
  - si le MEB du cercle serait déjà calculable.

  Les cercles à traiter en premier sont en haut :
  - rouge : aucun entretien, ou MEB non calculable ;
  - orange : MEB à interpréter avec prudence ;
  - jaune : sous l'objectif de 4 prix ;
  - vert : complet.
- **Enqueteurs** : indicateurs de qualité par enquêteur et points à vérifier, à discuter avec l'enquêteur pendant la collecte :
  - rouge : entretiens très courts ou prix hors des bornes ;
  - orange : beaucoup de « ne sait pas » ou de réponses « autre », trop d'entretiens par jour, refus fréquents.

  Les parts ne sont jugées qu'à partir de 5 entretiens.

Sous le bouton **Lancer**, le tableau de bord affiche la durée estimée de l'étape. Elle est calculée à partir du nombre d'entretiens du fichier importé.

Pendant le traitement :
- un minuteur affiche le temps écoulé et le temps restant estimé ;
- le bouton **Lancer** reste grisé jusqu'à la fin ;
- si la barre devient orange, le traitement dure plus longtemps que prévu. Ce n'est pas une erreur : patientez.

Le fichier est prêt quand le bouton **Télécharger le fichier** apparaît. La durée réelle s'affiche alors dans l'encadré « Succès ».

Durées mesurées sur un ordinateur portable pour 1 000 entretiens :
- suivi : environ 20 secondes ;
- nettoyage : environ 1 min 30 (Pour suivi), puis 2 min 20 (Finale) ;
- analyse : 3 à 8 minutes selon la charge de l'ordinateur (nettement plus sur un ordinateur avec peu de cœurs).

Le détail des durées (3 000 entretiens, cycle mensuel complet) est dans `DUREES_EXECUTION.md`.

Ne fermez pas la page pendant le traitement.

## Remplir le classeur « suivi à vérifier »
- **Onglet 3_A_verifier.** Une ligne par problème. Choisir une action dans « Que faire ? » **pour chaque ligne** (une ligne vide bloque la Finale) :
  - Ne rien changer ;
  - Corriger la reponse (remplir alors « Nouvelle réponse » : un nombre seul, sans séparateur de milliers, ex. 1500 et non « 1.500 » ou « 1 500 ») ;
  - Mettre une valeur manquante ;
  - Supprimer toute l'enquete.

  Les options de la liste déroulante sont écrites sans accents : choisissez-les dans la liste, sans les retaper ni les modifier. Ne supprimez et ne renommez aucun onglet ni aucune colonne.

  Les entretiens sans consentement sont retirés automatiquement à la Finale.
- **Onglet 4_Verification_prix.** Un bloc par prix inhabituel. La colonne « Problème détecté » donne :
  - le prix ramené à l'unité standard ;
  - son écart à la médiane du cercle ;
  - les bornes plausibles de l'article.

  La colonne grise **« Correction suggeree (a verifier) »** propose une piste quand l'erreur est probable, par exemple « Zero(s) en trop ? Prix saisi / 10 = 555 » ou, sur la ligne du poids de l'unité, « x 10 = 250 ». Vérifiez-la avec l'enquêteur si besoin. C'est vous qui choisissez l'action et tapez la valeur dans « Nouvelle reponse » : rien n'est appliqué automatiquement.

  Corrigez le prix saisi ou l'unité si c'est une erreur. Le prix normalisé, en euros et en dollars, est recalculé automatiquement.
- **Onglet 5_Reponses_autres.** Pour chaque réponse « autre » : réécrire, réattribuer à un choix existant ou supprimer.
- **Onglets 6 et 7.** Corrections ou suppressions supplémentaires que la revue automatique n'a pas signalées (par exemple après un rappel au commerçant) :
  - **6_Journal_additionnel**, une ligne par correction :
    - `uuid` : l'identifiant de l'enquête ;
    - `variable` : le nom de la question (ex. `cowpea_price_input_item`) ;
    - `issue` et `feedback` : la raison ;
    - `change_type` : `change_response` (corriger), `blank_response` (vider) ou `remove_survey` (supprimer l'enquête) ;
    - `old_value` et `new_value` : l'ancienne et la nouvelle valeur.

    Pour une question à choix multiples, écrire les codes de l'outil séparés par une espace (ex. `manque_transport penurie_carburant`). Les colonnes par choix sont mises à jour automatiquement.
  - **7_Journal_suppression** : `uuid` et `reason_deletion` (raison obligatoire, reprise dans le journal de suppression).
  - Une correction d'un prix saisi recalcule le prix normalisé, en euros et en dollars.

Les valeurs -999 (« ne sait pas ») et les réponses du type « RAS » sont mises à vide automatiquement. Ces changements sont notés dans le journal de nettoyage.

## Taux de change
- **EUR :** parité fixe, 655,957 XOF pour 1 EUR.
- **USD :** cours de référence de la BCEAO de la période de collecte. Il est pré-rempli à 601,41 XOF (cours du 01/12/2026) ; à vérifier chaque mois sur <https://www.bceao.int>.
- Le tableau de bord refuse un taux EUR différent de 655,957, des taux EUR et USD inversés, ou un taux USD hors de 400 à 900 XOF. Entre 400 et 520 ou entre 700 et 900, il lance le traitement mais affiche un avertissement.

## La page de synthèse
- Elle reprend les chiffres de la fiche d'information : MEB par cercle, écarts et évolution des prix, fonctionnalité des marchés (score par cercle et par dimension, accès, disponibilité, stocks, approvisionnement, clients et vendeurs).
- Les **messages clés** et les paragraphes **« Lecture »** sont un **projet de texte**, rédigé automatiquement à partir des chiffres du mois. Ils ne connaissent pas le contexte (sécurité, saison, carburant, informations des partenaires) : vérifiez-les, complétez-les et reformulez-les avant de les reprendre dans la fiche.

## Ce qu'il faut savoir sur le panier alimentaire du MEB
- **Composition par zone :** le panier dépend de la zone du CWG (ancienne région). Seules la céréale et le tubercule changent : mil, maïs et pomme de terre à Sikasso, riz, ou semoule à Kidal.
- **Calcul :** le coût est calculé par cercle (marché) et pour l'ensemble des marchés (pas de total par région ni par zone du CWG). Il est donné par personne et pour un ménage de 5 personnes. La colonne Note indique, pour chaque cercle, les articles payés au prix de secours.
- **Assez de prix ?**
  - un article compte dans un cercle à partir de **3 prix** ; en dessous, il prend le prix de la région, sinon de la zone du CWG, sinon du pays ;
  - le MEB d'un cercle n'est calculé que si **au moins 9 des 13 articles** de son panier ont 3 prix ; sinon la case reste vide (« données insuffisantes », en rouge) ;
  - avec 9 ou 10 articles, le coût est « à interpréter avec prudence » (en ambre).

  D'où l'importance de viser 4 prix par article et par marché pendant la collecte (suivi quotidien).
- **Valeurs provisoires :** les quantités ne sont pas encore validées par le CWG : ne pas publier ces coûts comme MEB avant validation.
- **Méthode complète :** bouton « Télécharger la méthodologie » du tableau de bord.

## En cas d'erreur
Le tableau de bord affiche un encadré rouge, avec la cause probable et ce qu'il faut faire. Le journal d'exécution, en dessous, donne le détail technique à transmettre à l'équipe REACH si besoin.

Le tableau de bord vérifie les fichiers avant et pendant le traitement. Il **s'arrête** par exemple si :
- un fichier est dans la mauvaise case (il reconnaît chaque fichier à ses onglets, pas à son nom) ;
- le fichier est un CSV ou un ancien .xls ;
- l'export a été modifié dans Excel (texte dans une colonne de prix, colonnes supprimées) ;
- l'export contient des enquêtes de plusieurs mois, ou des dates dans le futur ;
- le classeur rempli ne correspond pas aux données brutes importées (export plus récent que celui de « Pour suivi ») ;
- il reste des lignes sans décision dans « Que faire ? ».

## Encadré jaune « À vérifier »
Le traitement a abouti, mais un point est à vérifier avant d'utiliser le fichier. Exemples :
- doublons ou entretiens sans consentement retirés ;
- prix hors des valeurs habituelles ;
- coût du panier d'un cercle très éloigné des autres ;
- classeur du mois précédent inutilisable ou du même mois.

Ces avertissements restent dans le tableau de bord et dans le journal d'exécution ; ils ne sont pas écrits dans le classeur. Notez-les avant de partager le fichier.

Le résultat affiché disparaît dès que vous changez d'étape ou de fichier : relancez pour obtenir le nouveau fichier.
