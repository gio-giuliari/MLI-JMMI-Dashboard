# Score de Fonctionnalité des Marchés (SFM / MFS) – méthode de calcul, ICSM Mali

Référence technique du calcul fait par `calculate_mfs()` (`scripts/mfs.R`), appelée par `3_analyse_mensuelle.R`.
La page de méthodologie du tableau de bord (bouton « Télécharger la méthodologie ») en donne la version courte.

- **Source :** *IMPACT Cash and Markets CoP – Guidance on the Market Functionality Score* (v4, nov. 2023) et son
  *MFS indicator menu*. Le guide permet d'adapter les options de réponse au contexte ; les adaptations du Mali
  sont signalées par **Mali** ci-dessous.
- **Statut :** classification **provisoire** : les TdR 2026 prévoient de ne publier les catégories qu'après deux
  cycles pilotes.
- **Dernière vérification :** 04/12/2026, par un recalcul indépendant sur les 1 000 entretiens simulés
  (`tests/verifier_resultats.R`) : les 5 piliers, le score total et la classification des 40 cercles sont
  identiques au calcul du tableau de bord.

## 1. Données et unité de calcul

- **Entrée :** feuille `clean_data` du classeur nettoyé, **entretiens avec consentement seulement**
  (`consent = oui` ; les questions du SFM ne sont posées qu'avec le consentement).
- **Marché = cercle** (Mali) : une ligne par cercle, soit 40 au premier cycle.
- **Parts de commerçants :** calculées sur ceux qui ont répondu à la question (réponse non vide). Une réponse
  manquante ne fait pas passer le cercle en « Données insuffisantes ». Les parts sont comparées aux seuils
  **sans arrondi**.
- **« Ne sait pas » (`nsp`) et « préfère ne pas répondre » (`nspr`)** ne comptent jamais comme un problème.
  Dans les questions oui/non (AC.4, AF.3), ils restent au dénominateur.

## 2. Les 5 piliers

| Pilier | Poids (/100) | Échelle brute |
|---|---|---|
| Accessibilité | 25 | 17 (AC.1 8 + AC.2 4 + AC.3 2 + AC.4 3) |
| Disponibilité | 30 | 3 × articles renseignés dans le cercle |
| Abordabilité | 15 | 27 (AF.1 12 + AF.2 9 + AF.3 6) |
| Résilience | 20 | 3 × articles avec stock renseigné + 3 × catégories renseignées + 12 |
| Infrastructures | 10 | 10 (IN.1 4 + IN.2 3 + IN.3 3), ou 7 sans IN.3 |

`score du pilier = somme brute ÷ échelle brute × poids` ; `score total = somme des 5 piliers` (sur 100).

**Mali :** les échelles de la disponibilité et de la résilience comptent seulement les articles et catégories
renseignés **dans le cercle**. La semoule, demandée seulement dans la région de Kidal, ne baisse donc pas le
maximum des autres cercles.

## 3. Indicateurs

Les seuils s'appliquent à la part (%) de commerçants du cercle. « 5–10 » veut dire « de 5 inclus à 10 exclu ».

### Accessibilité

| Indicateur | Question (`clean_data`) | Calcul | Score |
|---|---|---|---|
| AC.1 accès physique | `mfs_ac1_physical_access_mkt_issues_sm` (choix multiple) | % cochant au moins une option autre que `aucun`, `batiments_dangereux`, `dangers_dommages`, `nsp`, `nspr` | <5 : 8 · 5–10 : 6 · 10–25 : 4 · 25–50 : 2 · ≥50 : 0 |
| AC.2 routes | même question, option `dangers_dommages` | % l'ayant cochée | <5 : 4 · 5–10 : 3 · 10–25 : 2 · 25–50 : 1 · ≥50 : 0 |
| AC.3 discrimination | `mfs_ac3_physical_access_mkt_discrimination_sm` (choix multiple, **Mali**) | au moins un commerçant du cercle coche un groupe autre que `aucun`, `nsp`, `nspr` | oui : 0 · non : 2 |
| AC.4 sécurité | `mfs_ac4_physical_access_security_issues_yn` | % répondant `oui` | <5 : 3 · 5–10 : 2 · 10–20 : 1 · ≥20 : 0 |

AC.4 utilise la question oui/non : la liste de détails qui la suit n'a pas d'option « aucun problème ».

### Disponibilité

**AV.1**, pour chacun des 28 articles (`<article>_availability_market_item`) :
1. dans le cercle, on retient la réponse la plus fréquente parmi `largement_disponible`,
   `disponibilite_limitee` et `totalement_indisponible` ;
2. `nsp` et `nspr` sont retirés avant ce calcul ;
3. en cas d'égalité, la priorité est disponible > limitée > indisponible ;
4. score : 3, 2 ou 0 ;
5. un article sans réponse valide dans le cercle ne compte ni au score ni au maximum.

### Abordabilité

**AF.1**, pour chaque article (`<article>_price_item`, prix par unité standard) : la médiane du cercle est comparée
à la médiane nationale. La médiane nationale est la médiane des médianes des cercles, comme dans toutes les
feuilles de prix. La CAR prenait la médiane de tous les prix.

| Prix du cercle / prix national | > 150 % | > 125 % | > 110 % | > 90 % | > 75 % | > 50 % | ≤ 50 % |
|---|---|---|---|---|---|---|---|
| Score | −2 | −1,5 | −1 | 0 | 1 | 1,5 | 2 |

- **Somme :** sur les *n* articles qui ont au moins un prix dans le pays. Un article sans prix dans le cercle
  vaut 0 (neutre).
- **Mise à l'échelle :** `AF.1 = (somme + 2n) ÷ 4n × 12`.

| Indicateur | Question | Calcul | Score |
|---|---|---|---|
| AF.2 difficultés des clients | `mfs_af2_financial_challenges_customers_sm` | % cochant une option autre que `clients_aucun_probleme_financier`, `nsp`, `nspr` | <10 : 9 · 10–25 : 6 · 25–50 : 3 · ≥50 : 0 |
| AF.3 prévision des prix | `mfs_af3_price_forecasting_ability_yn` | % répondant `non` | <10 : 6 · 10–25 : 4 · 25–50 : 2 · ≥50 : 0 |

### Résilience

**RE.1**, pour chaque article avec `<article>_stock_duration_days_item` et `<article>_restock_wait_days_item` :
1. pour chaque commerçant : écart = jours de stock − jours d'attente de réapprovisionnement ;
2. score de l'écart : plus de 3 jours : 3 · 1 à 3 jours : 2 · 0 : 1 · négatif : 0 ;
3. le cercle reçoit la médiane de ce score pour l'article ;
4. RE.1 est la somme sur les articles renseignés.

RE.2 du guide est inclus dans ce calcul.

**RE.3 (Mali)** : 10 catégories de produits (`<catégorie>_supplier_unique_ctgy`) : `grain`, `fresh_produce`,
`animal_product`, `nuts_legumes`, `refined_food_and_drink`, `condiment`, `household_nfi`, `personal_hygiene`,
`water`, `energy`.
- **Calcul :** pour chaque catégorie, % de commerçants répondant `oui` (dépend surtout d'un seul fournisseur).
- **Score par catégorie :** <25 : 3 · 25–50 : 2 · 50–75 : 1 · ≥75 : 0.
- **Total :** somme sur les catégories renseignées dans le cercle, au plus 30.

| Indicateur | Question | Calcul | Score |
|---|---|---|---|
| RE.4 difficultés de réapprovisionnement | `mfs_re4_shop_operational_difficulties_sm` | % cochant une option autre que `aucun`, `nsp`, `nspr` | <5 : 12 · 5–10 : 9 · 10–25 : 6 · 25–50 : 3 · ≥50 : 0 |

### Infrastructures

| Indicateur | Question | Calcul | Score |
|---|---|---|---|
| IN.1 bâtiments | `mfs_ac1_physical_access_mkt_issues_sm`, option `batiments_dangereux` | % l'ayant cochée | <5 : 4 · 5–10 : 3 · 10–25 : 2 · 25–50 : 1 · ≥50 : 0 |
| IN.2 stockage | `mfs_in2_available_storage_facility_so` | % répondant `stockage_autre_installation`, `stockage_domicile`, `non_aucun` ou `autre` (pas de stockage sur le marché) | <10 : 3 · 10–25 : 2 · 25–50 : 1 · ≥50 : 0 |
| IN.3 paiement | `mfs_in3_accepted_payment_modality_sm` | % acceptant au moins un moyen autre que `especes_monnaie_locale`, `especes_devises_etrangeres`, `nsp`, `nspr` | >75 : 3 · >50 : 2 · >25 : 1 · ≤25 : 0 |

**Mali :** la question des moyens de paiement est dans le module finance, prévu pour le premier cycle seulement.
Si elle est absente ou vide, IN.3 est retiré : le pilier est calculé sur 7 puis ramené à 10, et le journal le
signale.

## 4. Classification (provisoire)

Un pilier est **bas** s'il est sous 50 % de son poids : accessibilité < 12,5 · disponibilité < 15 ·
abordabilité < 7,5 · résilience < 10 · infrastructures < 5. Les règles sont appliquées dans cet ordre ; la
première qui s'applique l'emporte :

1. **Données insuffisantes** : un pilier ne peut pas être calculé.
2. **Problèmes graves** : score < 25, ou au moins 3 piliers bas.
3. **Mauvaise fonctionnalité** : score < 50, ou 2 piliers bas.
4. **Fonctionnalité complète** : score > 80 et aucun pilier bas.
5. **Fonctionnalité limitée** : tous les autres cas.

Les conditions du guide se recouvrent (un cercle à 60 avec 2 piliers bas remplit « limitée » et « mauvaise ») :
appliquées de la meilleure à la pire, la catégorie « problèmes graves » ne serait jamais atteinte.

## 5. Sorties

- **Feuille « Score de Fonctionnalité »** :
  - une ligne par cercle ;
  - piliers arrondis à l'unité, total en pourcentage ;
  - classification colorée.
- **Ligne nationale** :
  - chaque pilier et le total sont la médiane des cercles, calculées séparément : la somme des piliers
    nationaux peut différer du total national ;
  - la classification applique les règles du § 4 à ces médianes.
- **`mfs_analysis`** (format HQ) :
  - niveaux admin2 (cercle), admin1 (médiane des cercles de la région) et admin0 (médiane des cercles) ;
  - scores arrondis à l'unité ;
  - classification aux niveaux cercle et national.

## 6. Maintenance

Les codes de choix changent souvent d'un outil à l'autre, et une comparaison à un code disparu ne provoque
**aucune erreur** : l'indicateur vaut 0 partout, sans alerte. Tous les codes utilisés sont déclarés une seule fois
en haut de `scripts/mfs.R` (section *CHOICE CODES*). À chaque analyse, `check_mfs_codes()` vérifie que chaque
code existe dans la liste de choix de **sa** question et écrit dans le journal ceux qui manquent. Quand l'outil
change, mettez cette section à jour, puis relancez `tests/verifier_resultats.R`.

## 7. Différences avec la version RCA

| Point | RCA | Mali |
|---|---|---|
| Marché | commune | cercle |
| AC.3 | oui/non | choix multiple ; tout groupe coché autre que `aucun`/`nsp`/`nspr` |
| AV.1 | `nsp`/`nspr` comptés dans le mode (l'article pouvait sortir du score) | retirés avant le mode |
| AF.1 | médiane de tous les prix | médiane des médianes des cercles |
| RE.3 | 4 catégories | 10 catégories |
| Maximums disponibilité / résilience | tous les articles, partout | articles et catégories renseignés dans le cercle |
| Parts | `somme ÷ nombre d'entretiens`, arrondie à 0,1 % | sur les répondants, sans arrondi |
| IN.3 | aucune colonne trouvée (`ends_with`) : 0 partout | `contains` ; pilier sur 7 si la question n'est pas posée |
| Entretiens | tous | avec consentement seulement |
