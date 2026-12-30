# -*- coding: utf-8 -*-
"""Bouton et menu de l'extension « Bandes alternées »."""
import os

from qgis.PyQt.QtGui import QIcon
from qgis.PyQt.QtWidgets import QAction

MENU = "Bandes alternées"


class ExtensionBandes:
    def __init__(self, iface):
        self.iface = iface
        self.action = None
        self.fenetre = None

    def initGui(self):
        icone = QIcon(os.path.join(os.path.dirname(__file__), "icon.svg"))
        self.action = QAction(icone, "Carte en bandes alternées…", self.iface.mainWindow())
        self.action.setObjectName("bandesAlternees")
        self.action.triggered.connect(self.ouvrir)
        self.iface.addToolBarIcon(self.action)
        self.iface.addPluginToMenu(MENU, self.action)

    def unload(self):
        if self.fenetre:
            self.fenetre.close()
            self.fenetre.deleteLater()
            self.fenetre = None
        if self.action:
            self.iface.removePluginMenu(MENU, self.action)
            self.iface.removeToolBarIcon(self.action)
            self.action.deleteLater()
            self.action = None

    def ouvrir(self):
        if self.fenetre is None:
            from .bandes import FenetreBandes
            self.fenetre = FenetreBandes(self.iface.mainWindow())
        self.fenetre.show()
        self.fenetre.raise_()
        self.fenetre.activateWindow()
