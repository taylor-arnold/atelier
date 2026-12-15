"""Fonctions d'affichage pour le notebook de l'atelier."""
import io
import math

import matplotlib.pyplot as plt
import polars as pl
from PIL import Image

AFFICHES = "data/mp_med/"


def montrer(chemins, ncol=6, titres=None, hauteur=3.4):
    """Affiche une grille d'affiches."""
    chemins = list(chemins)
    nrow = math.ceil(len(chemins) / ncol)
    fig, axes = plt.subplots(nrow, ncol, figsize=(ncol * 2.3, nrow * hauteur), squeeze=False)
    for ax in axes.flat:
        ax.axis("off")
    for i, (ax, p) in enumerate(zip(axes.flat, chemins)):
        ax.imshow(Image.open(AFFICHES + p).convert("RGB"))
        if titres is not None:
            ax.set_title(titres[i], fontsize=10)
    fig.tight_layout()
    plt.show()


def montrer_boites(table, chemins, contours=False):
    """Affiche les affiches avec les boîtes, et les contours si demandé."""
    fig, axes = plt.subplots(1, len(chemins), figsize=(4.4 * len(chemins), 6.4), squeeze=False)
    for ax, p in zip(axes.flat, chemins):
        ax.imshow(Image.open(AFFICHES + p).convert("RGB"))
        ax.axis("off")
        for r in table.filter(pl.col("path") == p).iter_rows(named=True):
            x, y = r["top_left_x"], r["top_left_y"]
            w, h = r["bottom_right_x"] - x, r["bottom_right_y"] - y
            if contours:
                masque = Image.open(io.BytesIO(r["mask"])).convert("L")
                ax.contour(masque, levels=[127], colors="yellow", linewidths=2)
            ax.add_patch(plt.Rectangle((x, y), w, h, fill=False, color="red", linewidth=2))
            ax.text(max(x, 0) + 2, max(y, 0) + 2, f"{r['label']} {r['score']:.2f}", color="white",
                    backgroundcolor="red", fontsize=10, va="top")
    fig.tight_layout()
    plt.show()
