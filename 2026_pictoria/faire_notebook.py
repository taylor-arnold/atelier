"""Fait deux notebooks à partir de atelier.qmd.

    python faire_notebook.py

atelier.ipynb     pour JupyterLab, en local : sans la cellule d'installation
nb/atelier.ipynb  pour Colab : avec la cellule d'installation

Les cellules marquées « code-fold: false » dans le .qmd gardent leur code
visible. Le code des autres est replié (un clic sur la barre l'ouvre).
"""
import re
from pathlib import Path

import nbformat
from nbformat.v4 import new_code_cell, new_markdown_cell, new_notebook

source = Path("atelier.qmd").read_text()
_, entete, corps = source.split("---\n", 2)
titre = re.search(r'^title: "(.*)"', entete, re.M).group(1)
sous_titre = re.search(r'^subtitle: "(.*)"', entete, re.M).group(1)


def cellules(colab):
    yield new_markdown_cell(f"# {titre}\n\n{sous_titre}")
    for i, bloc in enumerate(re.split(r"```\{python\}\n(.*?)\n```", corps, flags=re.S)):
        if i % 2 == 0:
            # une cellule par paragraphe, pour avancer pas à pas
            for texte in re.split(r"\n\s*\n", re.sub(r" \{#.*?\}", "", bloc)):
                if texte.strip():
                    yield new_markdown_cell(texte.strip())
            continue
        installation = "Installation" in bloc
        if installation and not colab:
            continue
        visible = "code-fold: false" in bloc or installation
        code = "\n".join(x for x in bloc.split("\n") if not x.startswith("#|")).strip()
        yield new_code_cell(code, metadata={} if visible else {
            "jupyter": {"source_hidden": True}, "cellView": "form"})


Path("nb").mkdir(exist_ok=True)
for chemin, colab in [("atelier.ipynb", False), ("nb/atelier.ipynb", True)]:
    nb = new_notebook(cells=list(cellules(colab)), metadata={
        "kernelspec": {"display_name": "Python 3", "language": "python", "name": "python3"},
        **({"accelerator": "GPU", "colab": {"gpuType": "T4"}} if colab else {})})
    nbformat.write(nb, chemin)
    print(chemin, len(nb.cells), "cellules")
