# Bandes alternées

Extension QGIS et application R pour dessiner des **cartes en bandes alternées** : chaque zone est couverte de bandes répétées, dont la largeur est proportionnelle à des pourcentages (utilisation du sol, population, cultures, etc.).

![Exemple de carte en bandes alternées](images/carte_exemple.png)

*Exemple avec des contours fictifs.*

## Ce que fait l'outil

- Choix des variables, des textes de légende, des couleurs et de l'ordre des bandes
- Choix de l'échelle, avec un message si elle ne convient pas
- Base réglée sur l'échelle (1, 2 ou 4 cm = 100 %)
- Carte de A4 à A0 avec légende, échelle, nord géographique et coordonnées
- Export en PDF, PNG et GeoPackage

## Extension QGIS

Demande QGIS 3.22 ou plus récent (version 3). Testée avec QGIS 3.34.

1. Téléchargez `bandes_alternees.zip` dans la partie **Releases** de cette page, sans le décompresser.
2. Dans QGIS : *Extensions > Installer/Gérer les extensions > Installer depuis un ZIP*.
3. Ouvrez l'outil : *Extensions > Bandes alternées > Carte en bandes alternées…*

Pour un essai, chargez `exemple/Regions_exemple.gpkg`.

![Fenêtre de l'extension](images/fenetre_qgis.png)

Sans installer l'extension, `scripts/carte_bandes.py` ouvre la même fenêtre depuis la console Python de QGIS.

## Application R

```r
install.packages(c("sf", "ggplot2", "ggspatial", "shiny"))
source("scripts/bandes_alternees_app.R")
```

![Interface R](images/interface_r.png)

## Préparer ses données

Une couche de polygones avec une colonne de nombres par variable :

| Region | Terre_lab | Verger | Foret | Jachere |
| --- | --- | --- | --- | --- |
| A | 45 | 25 | 18 | 12 |
| B | 50 | 15 | 30 | 5 |
| C | 30 | 45 | 10 | 15 |

Une case vide compte pour 0, et chaque total est ramené à 100 %.

## Bien lire ces cartes

- Les bandes montrent des **proportions**, pas l'emplacement réel des éléments.
- C'est la **largeur** des bandes qui est proportionnelle. Dans une zone irrégulière, la surface colorée peut s'écarter du pourcentage.
- Imprimez à 100 % (« taille réelle ») pour que l'échelle et les centimètres soient exacts.

## Contenu du dépôt

| Dossier ou fichier | Contenu |
| --- | --- |
| `extension/bandes_alternees/` | Code de l'extension QGIS |
| `scripts/` | Script pour la console QGIS et application R |
| `exemple/` | Couche d'essai (contours fictifs) |
| `construire_zip.py` | Crée le ZIP à installer dans QGIS |

## Source de la méthode

Règle de la base (1, 2 ou 4 cm) d'après le cours « Eléments de cartographie » de J. P. ASSI KAUDJHIS.

## Licence

GNU GPL, version 2 ou ultérieure. Voir [LICENSE](LICENSE).
