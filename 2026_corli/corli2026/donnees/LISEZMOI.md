# Données de la formation

| Fichier | Bloc | Source | Licence |
|---|---|---|---|
| `bloc2_questions.csv` | 2 | Rédigé pour la formation (4 sujets × 3 langues) | — |
| `bloc2_reponses.csv` | 2 | Réponses pré-calculées (`preparation/bloc2_precalcul.R`) : 2 modèles × raisonnement oui/non | — |
| `bloc1_variabilite.csv` | 1 | Même question, 5 graines, températures 0 et 1 | — |
| `wwi-draft-cards/` | 1 | Quatre fiches de conscription américaines de 1917-1918 (Louis Armstrong, Fred Astaire, Charlie Chaplin, Robert Frost), au format JPEG | à préciser |
| `bloc3_consignes.json` | 3 | Consignes copiées de `run_inference.py` dans le dépôt des auteurs | voir le dépôt |
| `bloc3_article_tableau3.csv` | 3 | Tableau 3 de Ma et Miyao (arXiv:2601.09373v3), recopié depuis la version HTML | — |
| `bloc3_reponses.csv.bz2` | 3 | Réponses pré-calculées (`preparation/bloc3_precalcul.R`) : 400 items, 3 modèles × 3 consignes, plus pour `qwen3:8b` en zero-shot trois tirages à température 1 et une série avec raisonnement | — |
| `imperfectiveNLI.json` | 3 | <https://github.com/boleima/ImperfectiveParadox> (`data/imperfectiveNLI.json`) | voir le dépôt |
| `compoundpiece_wiktionary_train.csv`, `compoundpiece_wiktionary_valid.csv` | 4 | <https://huggingface.co/datasets/benjamin/compoundpiece> (sous-ensemble `wiktionary`) | MIT |
| `bloc4_echantillon.csv` | 4 | 400 mots tirés de CompoundPiece (fr et de, 100 composés et 100 non composés par langue), avec leur découpage en tokens Qwen3 (`preparation/bloc4_precalcul.R`) | MIT |
| `bloc4_consignes.json` | 4 | Rédigé pour la formation | — |
| `bloc4_reponses.csv` | 4 | Réponses pré-calculées : 2 modèles × 2 consignes | — |
| `tokeniseur/qwen3_tokenizer.json` | 4 | <https://huggingface.co/Qwen/Qwen3-8B> (`tokenizer.json`) | Apache 2.0 |
| `bloc5_partition.csv` | 5 | Identifiant court et partie (calibration 200, test 400, réserve) pour chaque texte de CELVA.SP (`preparation/bloc5_precalcul.R`) | — |
| `bloc5_consignes.json` | 5 | Six consignes (plan 2 × 3 inspiré de Corsi et al., 2026), rédigées pour la formation ; les descripteurs de niveau sont une version condensée maison, pas le texte officiel du CECRL | — |
| `bloc5_reponses.csv` | 5 | Réponses pré-calculées sur les 400 textes de test : 2 modèles × 6 consignes, plus trois tirages à température 1 | — |
| `bloc5_criteres.csv` | 5 | Réponses pré-calculées sur les mêmes 400 textes, en sortie structurée : un niveau par critère (vocabulaire, grammaire, cohérence) puis le niveau global, pour 2 modèles (`preparation/bloc5_precalcul.R`) | — |
| `celvasp_2018_2023.csv` | 5 | CELVA.SP 2018-2023, Thomas Gaillat et al., <https://www.nakala.fr/10.34847/nkl.98cb790l> | CC BY-NC-SA 4.0 |

Les fichiers téléchargés (ImperfectiveNLI, CompoundPiece, CELVA.SP,
tokeniseur) datent du 26 novembre 2026 et ne sont pas modifiés.

Les réponses pré-calculées ont été produites sur un Mac (Apple M5 Max) avec
Ollama 0.40.18, température 0 et graine 1 sauf mention contraire. La colonne
`duree` du bloc 3 n'est pas fiable pour comparer des modèles : plusieurs
séries ont tourné en même temps. Utilisez `output_tokens`.
