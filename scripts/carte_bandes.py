# -*- coding: utf-8 -*-
"""
Bandes alternées et carte dans QGIS : version PyQGIS de carte_bandes.R.

Utilisation : Extensions > Console Python > Afficher l'éditeur > ouvrir ce
fichier > Exécuter. Une fenêtre s'ouvre ; il n'y a rien à modifier dans le code.
"""
import math
import os
from datetime import date as _date

from qgis.core import (
    Qgis, QgsCategorizedSymbolRenderer, QgsCoordinateReferenceSystem, QgsCoordinateTransform,
    QgsFeature, QgsFillSymbol, QgsGeometry, QgsLayoutExporter, QgsLayoutItemLabel,
    QgsLayoutItemLegend, QgsLayoutItemMap, QgsLayoutItemMapGrid, QgsLayoutItemPicture,
    QgsLayoutItemScaleBar, QgsLayoutItemShape, QgsLayoutMeasurement, QgsLayoutPoint,
    QgsLayoutSize, QgsLegendRenderer, QgsLegendStyle, QgsLineSymbol, QgsPalLayerSettings,
    QgsPrintLayout, QgsProject, QgsProviderRegistry, QgsProviderSublayerDetails, QgsRectangle, QgsRendererCategory, QgsSingleSymbolRenderer,
    QgsTextBufferSettings, QgsTextFormat, QgsUnitTypes, QgsVectorFileWriter, QgsVectorLayer,
    QgsVectorLayerSimpleLabeling, QgsWkbTypes,
)
from qgis.gui import QgsColorButton, QgsFieldComboBox, QgsFileWidget, QgsMapLayerComboBox
from qgis.PyQt.QtCore import QEvent, Qt
from qgis.PyQt.QtGui import QColor, QFont
from qgis.PyQt.QtWidgets import (
    QAbstractItemView, QApplication, QCheckBox, QComboBox, QDialog, QDialogButtonBox, QFileDialog,
    QFormLayout, QGroupBox, QHBoxLayout, QHeaderView, QInputDialog, QLabel, QLineEdit,
    QMessageBox, QPushButton, QScrollArea, QSpinBox, QTableWidget, QTableWidgetItem, QVBoxLayout,
    QWidget,
)
from qgis.utils import iface

MARQUE = "carte_bandes"          # repère les couches créées par ce script
NOM_MEP = "Carte des bandes"     # nom de la mise en page
PALETTE = ["#D9A03F", "#9CC25B", "#2F6B3C", "#E9DFC9",
           "#6FA8C9", "#C0675C", "#8E7BB0", "#8C8C8C"]
PAPIERS = {"A4": (297, 210), "A3": (420, 297), "A2": (594, 420),
           "A1": (841, 594), "A0": (1189, 841)}      # mm, paysage
BANDE_MIN_MM = 0.5               # largeur minimale lisible d'une bande sur la carte


# ==============================================================================
# 1. CALCUL DES BANDES
# ==============================================================================
def _nombre(valeur):
    """Valeur numérique ; une case vide (NULL) ou négative compte pour 0."""
    try:
        v = float(str(valeur).replace(",", "."))
    except ValueError:
        return 0.0
    return v if math.isfinite(v) and v > 0 else 0.0


def fr(x, d=1):
    """Nombre à la française : 1 200 000 ; 0,84"""
    t = f"{x:,.{d}f}"
    if "." in t:
        t = t.rstrip("0").rstrip(".")
    return t.replace(",", "\u00a0").replace(".", ",")


def preparer(couche, crs_proj=None):
    """Géométries valides et en mètres : (scr, [(entité, géométrie), …])."""
    if couche.geometryType() != QgsWkbTypes.PolygonGeometry:
        raise Exception("La couche doit contenir des polygones.")
    scr, transfo = couche.crs(), None
    if not scr.isValid():
        raise Exception("La couche n'a pas de système de coordonnées.")
    if scr.isGeographic():
        if crs_proj is None:                        # zone UTM du centre de la couche
            c = QgsCoordinateTransform(scr, QgsCoordinateReferenceSystem("EPSG:4326"),
                                       QgsProject.instance()).transform(couche.extent().center())
            crs_proj = f"EPSG:{(32600 if c.y() >= 0 else 32700) + int((c.x() + 180) // 6) + 1}"
        scr = QgsCoordinateReferenceSystem(crs_proj)
        transfo = QgsCoordinateTransform(couche.crs(), scr, QgsProject.instance())
    if scr.mapUnits() != QgsUnitTypes.DistanceMeters:
        raise Exception("La couche doit être dans un système de coordonnées en mètres.")
    zones = []
    for entite in couche.getFeatures():
        geom = QgsGeometry(entite.geometry())
        if geom.isEmpty():
            continue
        if transfo:
            geom.transform(transfo)
        if not geom.isGeosValid():
            geom = geom.makeValid()
            geom.convertGeometryCollectionToSubclass(QgsWkbTypes.PolygonGeometry)
        geom.convertToMultiType()
        zones.append((entite, geom))
    if not zones:
        raise Exception("La couche ne contient aucun polygone.")
    return scr, zones


def mesurer(zones, champs, champ_nom=None, vertical=True):
    """Ce qu'il faut pour juger une échelle : zone la plus étroite, plus petite part, étendue."""
    etroite, part_min, emprise = None, 1.0, QgsRectangle()
    for n, (entite, geom) in enumerate(zones, start=1):
        b = geom.boundingBox()
        emprise = QgsRectangle(b) if n == 1 else emprise
        emprise.combineExtentWith(b)
        valeurs = [v for v in (_nombre(entite[c]) for c in champs) if v > 0]
        if not valeurs:
            continue
        part_min = min(part_min, min(valeurs) / sum(valeurs))
        largeur = b.width() if vertical else b.height()
        if etroite is None or largeur < etroite[0]:
            etroite = (largeur, str(entite[champ_nom]) if champ_nom else f"n° {n}")
    if etroite is None:
        raise Exception("Aucune zone n'a de valeur à représenter.")
    return {"largeur": etroite[0], "nom": etroite[1], "part_min": part_min, "emprise": emprise}


def place_papier(papier="A4", portrait=False, n_classes=4):
    """Dimensions en mm : page, cadre de la carte, place disponible pour les zones."""
    if papier not in PAPIERS:
        raise Exception(f"Papier inconnu : {papier}. Choix : {', '.join(PAPIERS)}")
    l, h = PAPIERS[papier]
    if portrait:
        l, h = h, l
    cadre = (l - 34, h - 62 - 7 * (math.ceil(n_classes / 4) - 1))
    return {"page": (l, h), "cadre": cadre, "zones": (cadre[0] - 10, cadre[1] - 30)}


def base_du_cours(m, echelle):
    """Longueur du cycle de 100 % sur la carte, en cm."""
    cm = m["largeur"] / echelle * 100
    return 1 if cm <= 2 else 2 if cm <= 4 else 4


def probleme_echelle(m, echelle, place, n_cycles=None):
    """Raison pour laquelle l'échelle ne convient pas, ou None."""
    larg, haut = (v / echelle * 1000 for v in (m["emprise"].width(), m["emprise"].height()))
    if larg > place["zones"][0] * (1 + 1e-9) or haut > place["zones"][1] * (1 + 1e-9):
        return (f"la carte mesurerait {fr(larg / 10)} x {fr(haut / 10)} cm, pour "
                f"{fr(place['zones'][0] / 10)} x {fr(place['zones'][1] / 10)} cm "
                "disponibles sur la feuille.")
    cm = m["largeur"] / echelle * 100
    base = cm / n_cycles if n_cycles else base_du_cours(m, echelle)
    if not n_cycles and cm <= base * (1 + 1e-9):
        return (f"la zone la plus étroite ({m['nom']}) mesure {fr(cm, 2)} cm sur la carte pour "
                f"un cycle de {base} cm : les bandes ne peuvent pas s'y répéter.")
    fine = m["part_min"] * base * 10
    if fine < BANDE_MIN_MM * (1 - 1e-9):
        return (f"la bande la plus fine mesurerait {fr(fine, 2)} mm "
                f"(minimum : {fr(BANDE_MIN_MM, 2)} mm).")
    return None


def echelles_possibles(m, place, n_cycles=None):
    """Échelles « rondes » qui conviennent, de la plus grande carte à la plus petite."""
    rondes = sorted(round(k * 10 ** p) for p in range(2, 8)
                    for k in (1, 1.25, 1.5, 2, 2.5, 3, 4, 5, 6, 7.5, 8))
    return [e for e in rondes if probleme_echelle(m, e, place, n_cycles) is None]


def verifier_echelle(m, echelle, place, n_cycles=None):
    probleme = probleme_echelle(m, echelle, place, n_cycles)
    if probleme:
        possibles = echelles_possibles(m, place, n_cycles)
        conseil = ("Échelle convenable la plus proche : 1/"
                   + fr(min(possibles, key=lambda e: abs(math.log(e / echelle))), 0) + "."
                   if possibles else
                   "Aucune échelle ne convient sur cette feuille : prenez un papier plus grand"
                   + (" ou moins de répétitions." if n_cycles else "."))
        raise Exception(f"Échelle 1/{fr(echelle, 0)} non appropriée : {probleme}\n{conseil}")


def creer_bandes_alternees(couche, champs_vars, champ_nom=None, base_m=None, n_cycles=None,
                           vertical=True, prepare=None):
    """
    Renvoie deux couches en mémoire : (bandes, contours).
    base_m   : longueur d'un cycle sur le terrain, en mètres ; ou bien
    n_cycles : nombre entier de cycles dans chaque zone
    """
    if not base_m and (not isinstance(n_cycles, int) or n_cycles < 1):
        raise Exception("Le nombre de répétitions doit être un entier : 1, 2, 3…")
    scr, zones = prepare or preparer(couche)

    bandes = QgsVectorLayer(
        "MultiPolygon?field=id_zone:integer&field=zone:string(80)&field=cycle:integer"
        "&field=classe:string(80)&field=valeur:double&field=pourcent:double",
        "bandes", "memory")
    contours = QgsVectorLayer("MultiPolygon", "contours", "memory")
    bandes.setCrs(scr)
    contours.setCrs(scr)
    contours.dataProvider().addAttributes(
        [f for f in couche.fields() if f.name().lower() != "fid"])
    contours.updateFields()

    ent_bandes, ent_contours = [], []
    for i, (entite, geom) in enumerate(zones, start=1):
        contour = QgsFeature(contours.fields())
        contour.setGeometry(geom)
        contour.setAttributes([entite[f.name()] for f in contours.fields()])
        ent_contours.append(contour)

        valeurs = {c: _nombre(entite[c]) for c in champs_vars}
        total = sum(valeurs.values())
        if total <= 0:
            continue
        b = geom.boundingBox()
        debut, fin = ((b.xMinimum(), b.xMaximum()) if vertical
                      else (b.yMinimum(), b.yMaximum()))
        pas = base_m or (fin - debut) / n_cycles
        for cycle in range(math.ceil((fin - debut) / pas - 1e-9)):
            cumul = 0.0
            for champ, libelle in champs_vars.items():
                if valeurs[champ] <= 0:
                    continue
                p1 = debut + (cycle + cumul / total) * pas
                cumul += valeurs[champ]
                p2 = min(debut + (cycle + cumul / total) * pas, fin)
                if p2 - p1 <= pas * 1e-9:           # au-delà de la zone
                    continue
                rect = (QgsRectangle(p1, b.yMinimum() - 1, p2, b.yMaximum() + 1) if vertical
                        else QgsRectangle(b.xMinimum() - 1, p1, b.xMaximum() + 1, p2))
                morceau = geom.intersection(QgsGeometry.fromRect(rect))
                # ne garder que les surfaces
                morceau.convertGeometryCollectionToSubclass(QgsWkbTypes.PolygonGeometry)
                if morceau.isEmpty() or morceau.area() <= 0:
                    continue
                morceau.convertToMultiType()
                bande = QgsFeature(bandes.fields())
                bande.setGeometry(morceau)
                bande.setAttributes([
                    i, str(entite[champ_nom]) if champ_nom else str(i), cycle + 1, libelle,
                    valeurs[champ], round(valeurs[champ] / total * 100, 2)])
                ent_bandes.append(bande)

    if not ent_bandes:
        raise Exception("Aucune zone n'a de valeur à représenter.")
    bandes.dataProvider().addFeatures(ent_bandes)
    contours.dataProvider().addFeatures(ent_contours)
    bandes.updateExtents()
    contours.updateExtents()
    return bandes, contours


# ==============================================================================
# 2. CARTE
# ==============================================================================
def _format(taille, gras=False, couleur="black"):
    f = QgsTextFormat()
    f.setFont(QFont("Arial", int(taille), QFont.Weight.Bold if gras else QFont.Weight.Normal))
    f.setSize(taille)
    f.setColor(QColor(couleur))
    return f


def _styler(bandes, contours, libelles, couleurs, champ_nom):
    bandes.setRenderer(QgsCategorizedSymbolRenderer("classe", [
        QgsRendererCategory(lib, QgsFillSymbol.createSimple(
            {"color": coul, "outline_color": "#595959", "outline_width": "0.1"}), lib)
        for lib, coul in zip(libelles, couleurs)]))
    contours.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple(
        {"style": "no", "outline_color": "black", "outline_width": "0.6"})))
    if champ_nom:
        halo = QgsTextBufferSettings()
        halo.setEnabled(True)
        halo.setSize(1.3)
        halo.setColor(QColor("white"))
        texte = _format(13, gras=True)
        texte.setBuffer(halo)
        reglages = QgsPalLayerSettings()
        reglages.fieldName = champ_nom
        reglages.setFormat(texte)
        contours.setLabeling(QgsVectorLayerSimpleLabeling(reglages))
        contours.setLabelsEnabled(True)


def _ecrire_gpkg(couche, chemin):
    """Écrit la couche et son style dans le GeoPackage, puis la recharge depuis ce fichier."""
    options = QgsVectorFileWriter.SaveVectorOptions()
    options.driverName = "GPKG"
    options.layerName = couche.name()
    options.actionOnExistingFile = (
        QgsVectorFileWriter.CreateOrOverwriteLayer if os.path.exists(chemin)
        else QgsVectorFileWriter.CreateOrOverwriteFile)
    resultat = QgsVectorFileWriter.writeAsVectorFormatV3(
        couche, chemin, QgsProject.instance().transformContext(), options)
    if resultat[0] != QgsVectorFileWriter.NoError:
        raise Exception(f"Écriture impossible dans {chemin} : {resultat[1]}")
    return QgsVectorLayer(f"{chemin}|layername={couche.name()}", couche.name(), "ogr")


def _intervalle(etendue_degres):
    """Pas « rond » du quadrillage, pour 4 à 8 lignes environ."""
    brut = etendue_degres / 6
    p = 10 ** math.floor(math.log10(brut))
    return min((m * p for m in (1, 2, 5, 10)), key=lambda v: abs(v - brut))


def _mise_en_page(projet, bandes, contours, libelles, titre, sous_titre, titre_legende, pied,
                  echelle, place):
    gestionnaire = projet.layoutManager()
    ancienne = gestionnaire.layoutByName(NOM_MEP)
    if ancienne:
        # Fermer d'abord les fenêtres ouvertes sur cette mise en page : QGIS peut
        # planter si elles survivent à sa suppression
        if iface:
            for fenetre in iface.openLayoutDesigners():
                if fenetre.layout() == ancienne:
                    fenetre.close()
            QApplication.sendPostedEvents(None, QEvent.Type.DeferredDelete)
        gestionnaire.removeLayout(ancienne)
    mep = QgsPrintLayout(projet)
    mep.initializeDefaults()                       # A4 paysage
    mep.setName(NOM_MEP)
    mm = QgsUnitTypes.LayoutMillimeters
    page_l, page_h = place["page"]
    mep.pageCollection().page(0).setPageSize(QgsLayoutSize(page_l, page_h, mm))

    def placer(objet, x, y, l=None, h=None):
        mep.addLayoutItem(objet)
        objet.attemptMove(QgsLayoutPoint(x, y, mm))
        if l:
            objet.attemptResize(QgsLayoutSize(l, h, mm))
        return objet

    def texte(contenu, x, y, l, h, fmt):
        e = QgsLayoutItemLabel(mep)
        e.setText(contenu)
        e.setTextFormat(fmt)
        e.setHAlign(Qt.AlignmentFlag.AlignRight)
        placer(e, x, y, l, h)

    # Cadre extérieur, plus épais que le cadre intérieur
    cadre = QgsLayoutItemShape(mep)
    cadre.setShapeType(QgsLayoutItemShape.Rectangle)
    cadre.setSymbol(QgsFillSymbol.createSimple(
        {"style": "no", "outline_color": "black", "outline_width": "0.8"}))
    placer(cadre, 6, 6, page_l - 12, page_h - 12)
    texte(titre, 20, 9, page_l - 32, 10, _format(18, gras=True))
    texte(sous_titre, 20, 19, page_l - 32, 6, _format(10, couleur="#404040"))

    # Carte à l'échelle exacte ; 2 cm de plus en bas pour l'échelle et le nord
    larg, haut = place["cadre"]
    unite = echelle / 1000                          # mètres par mm de carte
    c = contours.extent().center()
    cx, cy = c.x(), c.y() - 10 * unite
    emprise = QgsRectangle(cx - unite * larg / 2, cy - unite * haut / 2,
                           cx + unite * larg / 2, cy + unite * haut / 2)
    bas = 27 + haut
    carte = QgsLayoutItemMap(mep)
    placer(carte, 22, 27, larg, haut)
    carte.setCrs(bandes.crs())
    carte.setLayers([contours, bandes])
    carte.setKeepLayerSet(True)
    carte.setExtent(emprise)
    carte.setFrameEnabled(True)
    carte.setFrameStrokeWidth(QgsLayoutMeasurement(0.3, mm))

    # Longitudes et latitudes en degrés, à la française (O pour ouest)
    wgs84 = QgsCoordinateReferenceSystem("EPSG:4326")
    deg = QgsCoordinateTransform(bandes.crs(), wgs84, projet).transformBoundingBox(emprise)
    grille = QgsLayoutItemMapGrid("Coordonnées", carte)
    grille.setCrs(wgs84)
    pas = _intervalle(deg.width())
    grille.setIntervalX(pas)
    grille.setIntervalY(pas)
    grille.setLineSymbol(QgsLineSymbol.createSimple(
        {"line_color": "150,150,150,90", "line_width": "0.1"}))
    grille.setAnnotationEnabled(True)
    grille.setAnnotationFormat(QgsLayoutItemMapGrid.CustomFormat)
    grille.setAnnotationExpression(
        "replace(to_string(round(abs(@grid_number), 4)), '.', ',') || '°' || "
        "if(@grid_axis = 'x', if(@grid_number < 0, 'O', 'E'), if(@grid_number < 0, 'S', 'N'))")
    grille.setAnnotationTextFormat(_format(7, couleur="#666666"))
    for cote in (QgsLayoutItemMapGrid.Top, QgsLayoutItemMapGrid.Right):
        grille.setAnnotationDisplay(QgsLayoutItemMapGrid.HideAll, cote)
    for cote, axe in ((QgsLayoutItemMapGrid.Left, QgsLayoutItemMapGrid.LatitudeOnly),
                      (QgsLayoutItemMapGrid.Bottom, QgsLayoutItemMapGrid.LongitudeOnly)):
        grille.setAnnotationDisplay(axe, cote)
    carte.grids().addGrid(grille)

    # Nord géographique (et non celui du quadrillage UTM)
    nord = QgsLayoutItemPicture(mep)
    nord.setPicturePath(":/images/north_arrows/layout_default_north_arrow.svg")
    nord.setLinkedMap(carte)
    nord.setNorthMode(QgsLayoutItemPicture.TrueNorth)
    placer(nord, page_l - 28, bas - 18, 12, 15)
    lettre = QgsLayoutItemLabel(mep)
    lettre.setText("N")
    lettre.setTextFormat(_format(12, gras=True))
    lettre.setHAlign(Qt.AlignmentFlag.AlignHCenter)
    placer(lettre, page_l - 28, bas - 24, 12, 6)

    # Échelle graphique : environ un quart de la largeur, en 4 segments
    km = unite * larg >= 4000
    cible = unite * larg / 16 / (1000 if km else 1)
    p = 10 ** math.floor(math.log10(cible))
    segment = max(m * p for m in (1, 2, 2.5, 5) if m * p <= cible)
    barre = QgsLayoutItemScaleBar(mep)
    barre.setStyle("Single Box")
    barre.setLinkedMap(carte)
    barre.setUnits(QgsUnitTypes.DistanceKilometers if km else QgsUnitTypes.DistanceMeters)
    barre.setUnitLabel("km" if km else "m")
    barre.setNumberOfSegmentsLeft(0)
    barre.setNumberOfSegments(4)
    barre.setUnitsPerSegment(segment)
    barre.setTextFormat(_format(9))
    placer(barre, 25, bas - 15)

    legende = QgsLayoutItemLegend(mep)
    legende.setTitle(titre_legende)
    legende.setAutoUpdateModel(False)
    racine = legende.model().rootGroup()
    racine.clear()
    noeud = racine.addLayer(bandes)
    QgsLegendRenderer.setNodeLegendStyle(noeud, QgsLegendStyle.Hidden)
    for quoi, taille, gras in ((QgsLegendStyle.Title, 12, True),
                               (QgsLegendStyle.SymbolLabel, 10, False)):
        st = legende.style(quoi)
        if hasattr(st, "setTextFormat"):            # QGIS 3.30 et plus
            st.setTextFormat(_format(taille, gras))
        else:
            st.setFont(_format(taille, gras).font())
        legende.setStyle(quoi, st)
    legende.setColumnCount(min(len(libelles), 4))
    legende.setSplitLayer(True)
    legende.setSymbolWidth(8)
    legende.setSymbolHeight(5)
    legende.setLinkedMap(carte)
    placer(legende, 20, bas + 6)

    texte(pied, 20, page_h - 13, page_l - 32, 6, _format(9, couleur="#4d4d4d"))
    gestionnaire.addLayout(mep)
    return mep


def _exporter(mep, fichier):
    exporteur = QgsLayoutExporter(mep)
    if fichier.lower().endswith(".pdf"):
        code = exporteur.exportToPdf(fichier, QgsLayoutExporter.PdfExportSettings())
    else:
        reglages = QgsLayoutExporter.ImageExportSettings()
        reglages.dpi = 300
        code = exporteur.exportToImage(fichier, reglages)
    if code != QgsLayoutExporter.Success:
        raise Exception(f"Export impossible : {fichier} (fichier déjà ouvert ?)")
    print(f"Carte enregistrée : {fichier}")


def carte_bandes(zones, champs_vars, champ_nom=None, echelle=None, n_cycles=None,
                 titre="Utilisation du sol", titre_legende="Légende",
                 source=None, auteur=None, date=None,
                 couleurs=None, papier="A4", portrait=False, vertical=True,
                 fichier=None, gpkg=None, crs_proj=None):
    """
    zones       : couche, nom d'une couche du projet, ou chemin d'un fichier
    champs_vars : {"Champ": "Libellé de légende", …}, dans l'ordre des bandes
    champ_nom   : champ du nom des zones, écrit sur la carte (None = aucun)
    echelle     : 750000 pour 1/750 000 (None = la plus grande qui tient sur la feuille)
    n_cycles    : None = règle du cours (1, 2 ou 4 cm = 100 %, selon l'échelle) ;
                  sinon, nombre fixe de répétitions du motif dans chaque zone
    papier      : "A4", "A3", "A2", "A1" ou "A0" ; portrait : True ou False
    vertical    : True = bandes verticales, False = bandes horizontales
    couleurs    : une couleur par variable (None = palette automatique)
    fichier     : carte à enregistrer, .png ou .pdf (None = non)
    gpkg        : couches à enregistrer, .gpkg (None = couches temporaires)
    crs_proj    : système en mètres si la couche est en degrés (None = zone UTM automatique)
    """
    projet = QgsProject.instance()
    trouvees = [] if isinstance(zones, QgsVectorLayer) else [
        c for c in projet.mapLayersByName(zones) if not c.customProperty(MARQUE)]
    if isinstance(zones, QgsVectorLayer):
        couche = zones
    elif trouvees:
        couche = trouvees[0]
    elif os.path.exists(zones):
        couche = QgsVectorLayer(zones, "zones", "ogr")
    else:
        raise Exception(f"« {zones} » n'est ni une couche du projet, ni un fichier existant.")
    if not couche.isValid():
        raise Exception(f"Couche illisible : {zones}")

    libelles = list(champs_vars.values())
    if len(set(libelles)) != len(libelles):
        raise Exception("Deux variables ont le même libellé de légende.")
    if couleurs is None:
        if len(libelles) > len(PALETTE):
            raise Exception(f"Donnez vous-même les couleurs au-delà de {len(PALETTE)} variables.")
        couleurs = PALETTE[:len(libelles)]
    if len(couleurs) != len(libelles):
        raise Exception(f"Il faut {len(libelles)} couleurs, une par variable.")
    if fichier and not fichier.lower().endswith((".png", ".pdf")):
        raise Exception("'fichier' doit finir par .png ou .pdf")
    for chemin in (fichier, gpkg):
        if chemin and not os.path.isdir(os.path.dirname(chemin)):
            raise Exception(f"Dossier introuvable pour « {chemin} » : "
                            "donnez le chemin complet d'un dossier existant.")
    if gpkg:
        if not gpkg.lower().endswith(".gpkg"):
            raise Exception("'gpkg' doit finir par .gpkg")
        origine = couche.source().split("|")[0]
        if os.path.realpath(gpkg) == os.path.realpath(origine):
            raise Exception("Choisissez un autre nom que celui du fichier source, "
                            "pour ne pas le modifier.")

    noms = couche.fields().names()
    manquants = [c for c in list(champs_vars) + ([champ_nom] if champ_nom else [])
                 if c not in noms]
    if manquants:
        raise Exception(f"Champ(s) introuvable(s) : {', '.join(manquants)}. "
                        f"Champs disponibles : {', '.join(noms)}")

    # Échelle et base
    prepare = preparer(couche, crs_proj)
    mesures = mesurer(prepare[1], champs_vars, champ_nom, vertical)
    place = place_papier(papier, portrait, len(libelles))
    if echelle is None:
        possibles = echelles_possibles(mesures, place, n_cycles)
        if not possibles:
            raise Exception("Aucune échelle ne convient sur cette feuille : "
                            "prenez un papier plus grand.")
        echelle = possibles[0]
    verifier_echelle(mesures, echelle, place, n_cycles)
    sous_titre = f"Échelle : 1/{fr(echelle, 0)}"
    if n_cycles:
        base_m = None
    else:
        base_cm = base_du_cours(mesures, echelle)
        base_m = base_cm * echelle / 100
        sous_titre += f"   |   Base : {base_cm} cm = 100 %"
    bandes, contours = creer_bandes_alternees(couche, champs_vars, champ_nom, base_m,
                                              n_cycles, vertical, prepare)

    # Retirer les couches d'une exécution précédente
    for c in list(projet.mapLayers().values()):
        if c.customProperty(MARQUE):
            projet.removeMapLayer(c.id())

    if gpkg:
        bandes, contours = _ecrire_gpkg(bandes, gpkg), _ecrire_gpkg(contours, gpkg)
        print(f"Couches enregistrées : {gpkg}")
    _styler(bandes, contours, libelles, couleurs, champ_nom)
    if gpkg:
        # Enregistrer les styles, puis rouvrir les couches sur le fichier terminé
        for c in (bandes, contours):
            c.saveStyleToDatabase(c.name(), "Bandes alternées", True, "")
        del bandes, contours, c
        bandes, contours = (QgsVectorLayer(f"{gpkg}|layername={n}", n, "ogr")
                            for n in ("bandes", "contours"))
        _styler(bandes, contours, libelles, couleurs, champ_nom)
    for c in (bandes, contours):                    # contours au-dessus
        c.setCustomProperty(MARQUE, True)
        projet.addMapLayer(c)

    pied = [f"Source : {source}"] if source else []
    pied.append(f"Date : {date or _date.today().strftime('%d/%m/%Y')}")
    if auteur:
        pied.append(f"Auteur : {auteur}")
    mep = _mise_en_page(projet, bandes, contours, libelles, titre, sous_titre,
                        titre_legende, "   |   ".join(pied), echelle, place)
    if fichier:
        _exporter(mep, fichier)
    print(f"{sous_titre}. {bandes.featureCount()} bandes créées. "
          f"Carte : menu Projet > Mises en page > {NOM_MEP}")
    return bandes, contours, mep


# ==============================================================================
# 3. INTERFACE
# ==============================================================================
class FenetreBandes(QDialog):
    def __init__(self, parent=None):
        super().__init__(parent)
        self.setWindowTitle("Bandes alternées")
        ecran = QApplication.primaryScreen().availableGeometry().height()
        self.resize(660, min(925, ecran - 60))
        self.lignes = []            # une entrée par champ : champ, actif, libelle, couleur
        self.id_couche = ""         # couche affichée dans le tableau
        self.prepare = None         # géométries de la couche choisie, gardées en mémoire
        exterieur = QVBoxLayout(self)
        defilement = QScrollArea()  # pour les petits écrans
        defilement.setWidgetResizable(True)
        defilement.setFrameShape(defilement.Shape.NoFrame)
        contenu = QWidget()
        defilement.setWidget(contenu)
        exterieur.addWidget(defilement, 1)
        principal = QVBoxLayout(contenu)
        principal.setContentsMargins(0, 0, 0, 0)

        # --- Couche
        boite = QGroupBox("1. Couche de polygones")
        ligne = QHBoxLayout(boite)
        self.choix_couche = QgsMapLayerComboBox()
        self.choix_couche.setFilters(Qgis.LayerFilter.PolygonLayer
                                     if hasattr(Qgis, "LayerFilter") else _filtre_polygones())
        bouton = QPushButton("Charger un fichier…")
        bouton.clicked.connect(self.parcourir)
        ligne.addWidget(self.choix_couche, 1)
        ligne.addWidget(bouton)
        principal.addWidget(boite)

        # --- Variables
        boite = QGroupBox("2. Variables à représenter (cochez, renommez, choisissez la couleur)")
        colonne = QVBoxLayout(boite)
        self.table = QTableWidget(0, 3)
        self.table.setHorizontalHeaderLabels(["Champ", "Texte de la légende", "Couleur"])
        self.table.verticalHeader().hide()
        self.table.setSelectionBehavior(QAbstractItemView.SelectionBehavior.SelectRows)
        self.table.setSelectionMode(QAbstractItemView.SelectionMode.SingleSelection)
        self.table.horizontalHeader().setSectionResizeMode(1, QHeaderView.ResizeMode.Stretch)
        self.table.setColumnWidth(0, 170)
        self.table.setFixedHeight(156)
        colonne.addWidget(self.table)
        ligne = QHBoxLayout()
        ligne.addWidget(QLabel("Les bandes suivent l'ordre du tableau."), 1)
        for texte, sens in (("Monter", -1), ("Descendre", 1)):
            b = QPushButton(texte)
            b.clicked.connect(lambda _=False, d=sens: self.deplacer(d))
            ligne.addWidget(b)
        colonne.addLayout(ligne)
        principal.addWidget(boite)

        # --- Échelle
        boite = QGroupBox("3. Échelle de la représentation")
        form = QFormLayout(boite)
        self.echelle = QSpinBox()
        self.echelle.setRange(2, 100000000)
        self.echelle.setSingleStep(50000)
        self.echelle.setPrefix("1/")
        self.echelle.setGroupSeparatorShown(True)
        self.echelle.setKeyboardTracking(False)
        self.conseil = QPushButton("Échelle conseillée")
        self.conseil.clicked.connect(self.conseiller)
        ligne = QHBoxLayout()
        ligne.addWidget(self.echelle, 1)
        ligne.addWidget(self.conseil)
        form.addRow("Échelle", ligne)
        self.papier = QComboBox()
        self.papier.addItems(list(PAPIERS))
        self.page = QComboBox()
        self.page.addItems(["Paysage", "Portrait"])
        self.sens = QComboBox()
        self.sens.addItems(["Verticales", "Horizontales"])
        ligne = QHBoxLayout()
        ligne.addWidget(self.papier, 1)
        ligne.addWidget(self.page, 1)
        ligne.addWidget(QLabel("Bandes"))
        ligne.addWidget(self.sens, 1)
        form.addRow("Feuille", ligne)
        self.regle = QComboBox()
        self.regle.addItems(["Règle du cours (1, 2 ou 4 cm = 100 %)",
                             "Nombre fixe de répétitions"])
        self.cycles = QSpinBox()
        self.cycles.setRange(1, 50)
        self.cycles.setValue(2)
        self.cycles.setEnabled(False)
        ligne = QHBoxLayout()
        ligne.addWidget(self.regle, 1)
        ligne.addWidget(self.cycles)
        form.addRow("Largeur des bandes", ligne)
        self.info = QLabel()
        self.info.setWordWrap(True)
        self.info.setMinimumHeight(52)
        self.info.setAlignment(Qt.AlignmentFlag.AlignTop | Qt.AlignmentFlag.AlignLeft)
        form.addRow(self.info)
        principal.addWidget(boite)

        # --- Carte
        boite = QGroupBox("4. Carte")
        form = QFormLayout(boite)
        self.nom = QgsFieldComboBox()
        self.nom.setAllowEmptyFieldName(True)
        self.titre = QLineEdit("Utilisation du sol")
        self.source = QLineEdit()
        self.auteur = QLineEdit()
        form.addRow("Nom des zones", self.nom)
        form.addRow("Titre", self.titre)
        ligne = QHBoxLayout()
        ligne.addWidget(self.source, 1)
        ligne.addWidget(QLabel("Auteur"))
        ligne.addWidget(self.auteur, 1)
        form.addRow("Source", ligne)
        principal.addWidget(boite)

        # --- Résultat
        boite = QGroupBox("5. Résultat (ajouté au projet dans tous les cas)")
        form = QFormLayout(boite)
        self.gpkg = self._sortie("GeoPackage (*.gpkg)")
        self.fichier = self._sortie("Image PNG (*.png);;PDF (*.pdf)")
        self.ouvrir = QCheckBox("Ouvrir la mise en page à la fin")
        self.ouvrir.setChecked(True)
        form.addRow("Enregistrer les couches", self.gpkg)
        form.addRow("Enregistrer la carte", self.fichier)
        form.addRow("", self.ouvrir)
        principal.addWidget(boite)

        boutons = QDialogButtonBox()
        self.lancer = boutons.addButton("Créer la carte", QDialogButtonBox.ButtonRole.ActionRole)
        self.lancer.setDefault(True)
        self.lancer.clicked.connect(self.executer)
        fermer = boutons.addButton("Fermer", QDialogButtonBox.ButtonRole.RejectRole)
        fermer.clicked.connect(self.close)
        exterieur.addWidget(boutons)

        self._masquer_resultats()
        self.regle.currentIndexChanged.connect(lambda i: self.cycles.setEnabled(i == 1))
        for signal in (self.echelle.valueChanged, self.cycles.valueChanged,
                       self.papier.currentIndexChanged, self.page.currentIndexChanged,
                       self.sens.currentIndexChanged, self.regle.currentIndexChanged,
                       self.nom.fieldChanged):
            signal.connect(lambda *_: self.juger())
        self.table.itemChanged.connect(lambda *_: self.juger())
        self.choix_couche.layerChanged.connect(self.changer_couche)
        if iface and iface.activeLayer():
            self.choix_couche.setLayer(iface.activeLayer())
        self.changer_couche(self.choix_couche.currentLayer())

    def _sortie(self, filtre):
        w = QgsFileWidget()
        w.setStorageMode(QgsFileWidget.StorageMode.SaveFile)
        w.setFilter(filtre)
        w.lineEdit().setPlaceholderText("facultatif")
        return w

    def _masquer_resultats(self):
        """Les couches produites par ce script ne sont pas proposées en entrée."""
        self.choix_couche.setExceptedLayerList(
            [c for c in QgsProject.instance().mapLayers().values() if c.customProperty(MARQUE)])

    # --- Chargement d'un fichier
    def parcourir(self):
        chemin, _ = QFileDialog.getOpenFileName(
            self, "Charger une couche de polygones", "",
            "Couches vectorielles (*.gpkg *.shp *.geojson *.json *.kml *.sqlite);;Tous (*)")
        if chemin:
            self.charger(chemin)

    def charger(self, chemin):
        projet = QgsProject.instance()
        sous = [d for d in QgsProviderRegistry.instance().querySublayers(chemin)
                if QgsWkbTypes.geometryType(d.wkbType()) == QgsWkbTypes.PolygonGeometry]
        if not sous:
            QMessageBox.warning(self, "Bandes alternées",
                                "Ce fichier ne contient aucune couche de polygones.")
            return
        choix = sous[0]
        if len(sous) > 1:
            noms = [d.name() for d in sous]
            nom, ok = QInputDialog.getItem(self, "Plusieurs couches",
                                           "Couche à charger :", noms, 0, False)
            if not ok:
                return
            choix = sous[noms.index(nom)]
        couche = choix.toLayer(QgsProviderSublayerDetails.LayerOptions(projet.transformContext()))
        if not couche or not couche.isValid():
            QMessageBox.warning(self, "Bandes alternées", "Couche illisible.")
            return
        projet.addMapLayer(couche)
        self.choix_couche.setLayer(couche)

    # --- Tableau des variables
    def changer_couche(self, couche):
        # La liste se rafraîchit aussi quand le projet change : garder alors les réglages
        identifiant = couche.id() if couche else None
        if identifiant == self.id_couche:
            return
        self.id_couche = identifiant
        self.nom.setLayer(couche)
        self.lignes = []
        if couche:
            champs = [f for f in couche.fields() if f.isNumeric()
                      and f.name().lower() not in ("fid", "id", "ogc_fid", "objectid", "gid")]
            for n, f in enumerate(champs):
                self.lignes.append({
                    "champ": f.name(), "actif": len(champs) <= len(PALETTE),
                    "libelle": f.alias() or f.name().replace("_", " "),
                    "couleur": QColor(PALETTE[n % len(PALETTE)])})
            textes = [f.name() for f in couche.fields() if not f.isNumeric()]
            self.nom.setField(textes[0] if textes else "")
        self.prepare = None
        self._remplir()
        self.conseiller()

    def _remplir(self, selection=-1):
        self.table.blockSignals(True)
        self.table.setRowCount(len(self.lignes))
        for i, l in enumerate(self.lignes):
            case = QTableWidgetItem(l["champ"])
            case.setFlags(Qt.ItemFlag.ItemIsUserCheckable | Qt.ItemFlag.ItemIsEnabled
                          | Qt.ItemFlag.ItemIsSelectable)
            case.setCheckState(Qt.CheckState.Checked if l["actif"] else Qt.CheckState.Unchecked)
            self.table.setItem(i, 0, case)
            self.table.setItem(i, 1, QTableWidgetItem(l["libelle"]))
            couleur = QgsColorButton()
            couleur.setColor(l["couleur"])
            self.table.setCellWidget(i, 2, couleur)
        self.table.blockSignals(False)
        if selection >= 0:
            self.table.selectRow(selection)

    # --- Échelle
    def _n_cycles(self):
        return self.cycles.value() if self.regle.currentIndex() == 1 else None

    def _situation(self):
        """Mesures de la couche et place sur la feuille, avec les réglages actuels."""
        couche = self.choix_couche.currentLayer()
        champs = [self.lignes[i]["champ"] for i in range(self.table.rowCount())
                  if self.table.item(i, 0).checkState() == Qt.CheckState.Checked]
        if not couche or not champs:
            return None
        if self.prepare is None:
            self.prepare = preparer(couche)
        return (mesurer(self.prepare[1], champs, self.nom.currentField() or None,
                        self.sens.currentIndex() == 0),
                place_papier(self.papier.currentText(), self.page.currentIndex() == 1,
                             len(champs)))

    def conseiller(self):
        try:
            situation = self._situation()
            possibles = echelles_possibles(*situation, self._n_cycles()) if situation else []
        except Exception:
            possibles = []                          # le message est donné par juger()
        if possibles:
            self.echelle.setValue(possibles[0])
        self.juger()

    def juger(self):
        """Dit tout de suite si l'échelle convient."""
        couleur, texte = "#a02c22", ""
        try:
            situation = self._situation()
            if situation:
                possibles = echelles_possibles(*situation, self._n_cycles())
                verifier_echelle(situation[0], self.echelle.value(), situation[1],
                                 self._n_cycles())
                couleur = "#2F6B3C"
                if self._n_cycles():
                    texte = "Cette échelle convient."
                else:
                    base = base_du_cours(situation[0], self.echelle.value())
                    texte = (f"Cette échelle convient : {base} cm = 100 %, soit "
                             f"{fr(base * self.echelle.value() / 1e5, 2)} km sur le terrain.")
                if possibles:
                    texte += (f"\nÉchelles possibles : du 1/{fr(possibles[0], 0)} "
                              f"au 1/{fr(possibles[-1], 0)}.")
        except Exception as e:
            texte = str(e)
        self.info.setStyleSheet(f"color: {couleur};")
        self.info.setText(texte)

    def _lire(self):
        for i, l in enumerate(self.lignes):
            l["actif"] = self.table.item(i, 0).checkState() == Qt.CheckState.Checked
            l["libelle"] = self.table.item(i, 1).text().strip() or l["champ"]
            l["couleur"] = self.table.cellWidget(i, 2).color()

    def deplacer(self, sens):
        i = self.table.currentRow()
        j = i + sens
        if i < 0 or not 0 <= j < len(self.lignes):
            return
        self._lire()
        self.lignes[i], self.lignes[j] = self.lignes[j], self.lignes[i]
        self._remplir(j)

    # --- Exécution
    def executer(self):
        self._lire()
        self.echelle.interpretText()
        actifs = [l for l in self.lignes if l["actif"]]
        couche = self.choix_couche.currentLayer()
        if not couche:
            QMessageBox.warning(self, "Bandes alternées", "Choisissez ou chargez une couche.")
            return
        if not actifs:
            QMessageBox.warning(self, "Bandes alternées", "Cochez au moins une variable.")
            return

        def chemin(widget, *extensions):
            t = widget.filePath().strip()
            return t + extensions[0] if t and not t.lower().endswith(extensions) else t or None

        QApplication.setOverrideCursor(Qt.CursorShape.WaitCursor)
        self.choix_couche.blockSignals(True)
        erreur = None
        try:
            bandes, _contours, mep = carte_bandes(
                couche, {l["champ"]: l["libelle"] for l in actifs},
                champ_nom=self.nom.currentField() or None, echelle=self.echelle.value(),
                n_cycles=self._n_cycles(), papier=self.papier.currentText(),
                portrait=self.page.currentIndex() == 1, vertical=self.sens.currentIndex() == 0,
                titre=self.titre.text(), source=self.source.text().strip() or None,
                auteur=self.auteur.text().strip() or None,
                couleurs=[l["couleur"].name() for l in actifs],
                fichier=chemin(self.fichier, ".png", ".pdf"), gpkg=chemin(self.gpkg, ".gpkg"))
        except Exception as e:
            erreur = str(e)
        finally:
            QApplication.restoreOverrideCursor()
        self._masquer_resultats()
        self.choix_couche.setLayer(couche)
        self.choix_couche.blockSignals(False)
        self.prepare = None                         # relire la couche si elle a été modifiée
        self.juger()
        if erreur:
            QMessageBox.critical(self, "Bandes alternées", erreur)
            return
        if iface:
            iface.messageBar().pushSuccess(
                "Bandes alternées", f"{bandes.featureCount()} bandes ajoutées au projet.")
            iface.setActiveLayer(bandes)
            iface.zoomToActiveLayer()
            if self.ouvrir.isChecked():
                iface.openLayoutDesigner(mep)


def _filtre_polygones():
    """Filtre des versions de QGIS antérieures à Qgis.LayerFilter."""
    from qgis.core import QgsMapLayerProxyModel
    return QgsMapLayerProxyModel.PolygonLayer


# Ouvrir la fenêtre (la variable la garde ouverte)
fenetre_bandes = FenetreBandes(iface.mainWindow() if iface else None)
fenetre_bandes.show()
