# Tableau de bord ICSM Mali – durées d'exécution

Mesures du 3 décembre 2026, sur un ordinateur portable (Windows 11, R 4.5.3, 12 processeurs logiques).

## Mise à jour du 4 décembre 2026 : échantillon réaliste et analyse accélérée

L'échantillon de test a été refait : les commerçants relèvent environ 7 articles chacun, comme le prévoient les TdR (au moins 4 prix par article et par cercle). La feuille « Analyse » a donc plus de réponses à calculer.

| Étape (1 000 entretiens, 951 après nettoyage) | Avant l'accélération | Après |
|---|---|---|
| Analyse mensuelle | 21 à 25 min | **4 min 20 s** |
| Analyse mensuelle avec le classeur du mois précédent | 28 min | **4 min 34 s** |
| Test complet sans interface | environ 45 min | environ 15 min |

Ce qui a changé (résultats identiques, vérifiés cellule par cellule sur les 21 feuilles du classeur d'analyse) :
- **Un plan de sondage par question,** limité à ses propres colonnes. Avant, chaque question recopiait les 699 colonnes analysées pour chaque région : 90 % du temps.
- **Les questions sont réparties entre 6 processus R.** Le réglage est `PROCESSUS_ANALYSE` dans `scripts/parametres_mli.R` : 0 = automatique, 1 = un seul processus.
  - Sur un seul processus, l'analyse prend environ 13 minutes.
  - Si les processus ne peuvent pas être lancés, l'analyse repasse automatiquement à un seul processus.
- **La ligne des libellés de `clean_data`** est lue dans le classeur déjà chargé : 31 s → 3 s.

Les autres étapes varient avec la charge de l'ordinateur : Pour suivi 1 à 2 min, Finale 1 min 40 s à 2 min 20 s. Les tableaux ci-dessous datent du 3 décembre, avec l'ancien échantillon.

Les données sont simulées avec l'outil v11 : 1 000 entretiens (`sample_input/`) et 3 000 entretiens. Chaque étape a été lancée seule. Ce sont des mesures uniques, qui peuvent varier d'environ 10 %.

## Durée de chaque étape

| Étape | 1 000 entretiens | 3 000 entretiens | Classeur produit (1 000 entretiens) |
|---|---|---|---|
| Suivi quotidien | 17 s | 21 s | 3,0 Mo |
| Nettoyage – Pour suivi | 1 min 32 s | 1 min 49 s | 1,5 Mo |
| Nettoyage – Finale | 2 min 18 s | 2 min 57 s | 2,5 Mo |
| Analyse mensuelle | 6 min 21 s à 6 min 43 s (955 entretiens après nettoyage) | 8 min 28 s (2 859 après nettoyage) | 7,0 Mo |
| Analyse mensuelle avec le classeur du mois précédent | 6 min 21 s | non mesuré | 7,0 Mo |

Ces durées ne comptent que le traitement. Elles n'incluent pas :
- l'envoi des fichiers depuis le navigateur, qui dépend de la connexion ;
- le travail de l'équipe de suivi sur le classeur « suivi à vérifier ».

Le nettoyage dépend surtout du nombre d'entretiens.

L'analyse est surtout un coût fixe : environ 210 questions, calculées pour le Mali puis pour chaque région. Tripler le nombre d'entretiens ne l'allonge que d'environ 2 minutes.

## Un cycle mensuel complet (1 000 entretiens)

| Étape | Combien de fois | Temps de calcul |
|---|---|---|
| Suivi quotidien | une fois par jour de collecte (par ex. 10 fois) | environ 3 min au total |
| Nettoyage – Pour suivi | une fois, ou plus si la collecte continue | 1 min 30 par lancement |
| Nettoyage – Finale | une fois | 2 min 20 |
| Analyse mensuelle | une fois | environ 5 min (depuis le 4 décembre) |
| **Total** | | **environ 12 minutes de calcul par mois** |

## Autres durées

| Action | Durée |
|---|---|
| Démarrage du tableau de bord (`shiny::runApp()`) | 3 s |
| Téléchargement de la méthodologie (HTML) | moins de 1 s |
| Lecture du nombre d'entretiens à l'import d'un fichier, pour la durée estimée | moins de 1 s |
| Test complet sans interface (`Rscript tests/test_pipeline_mli.R`, les 4 étapes, 2 analyses et les vérifications, sur 1 000 entretiens) | 17 min 40 s |

## Minuteur du tableau de bord

Sous le bouton **Lancer**, le tableau de bord affiche une durée estimée. Elle se calcule à partir des mesures ci-dessus et du nombre d'entretiens du fichier importé : `DUREE_ETAPES` dans `scripts/parametres_mli.R`.

Pendant le traitement, un minuteur affiche le temps écoulé et le temps restant.

Une fois le tableau de bord en ligne (shinyapps.io), le serveur peut être plus lent que cet ordinateur. Dans ce cas :
1. Comparez la durée réelle, affichée dans l'encadré « Succès », à l'estimation.
2. Si l'écart est régulier, modifiez `FACTEUR_DUREE_SERVEUR` (par ex. `1.5` si le serveur est 1,5 fois plus lent). Ne modifiez pas les durées de chaque étape.

Pour refaire les mesures, lancez `Rscript tests/test_pipeline_mli.R` : la durée de chaque étape s'affiche (ligne « duree : … s »).

## Remarques
- Les durées sur 3 000 entretiens du nettoyage ont été mesurées plus tôt le 3 décembre, avant les dernières corrections de la revue. Ces corrections ne touchent pas aux parties longues du calcul.
- Avant l'optimisation du 3 décembre, l'analyse prenait 31 à 34 minutes sur 3 000 entretiens. Le plan de sondage est désormais limité aux colonnes analysées, et les résultats sont identiques (vérifié).
