"""Construit bandes_alternees.zip, le fichier à installer dans QGIS.

Utilisation, depuis le dossier du dépôt : python construire_zip.py
"""
import zipfile
from pathlib import Path

racine = Path(__file__).resolve().parent
source = racine / "extension" / "bandes_alternees"
sortie = racine / "bandes_alternees.zip"

with zipfile.ZipFile(sortie, "w", zipfile.ZIP_DEFLATED) as archive:
    for fichier in sorted(source.rglob("*")):
        if fichier.is_file() and "__pycache__" not in fichier.parts:
            archive.write(fichier, fichier.relative_to(source.parent))
print(f"Créé : {sortie}")
