<div align="center">
  <img src="assets/banner.svg" alt="Advent of Code 2026" width="100%" />

  <br/>

  ![Année](https://img.shields.io/badge/Advent_of_Code-2026-b82535?style=for-the-badge)
  ![Langages](https://img.shields.io/badge/Langages-OCaml_%7C_Python_%7C_Rust-165b33?style=for-the-badge)
  ![Objectif](https://img.shields.io/badge/Objectif-50_%E2%98%85-c99a2e?style=for-the-badge)
</div>

---

## Comment participer ?

Ce dépôt regroupe nos solutions pour l'Advent of Code 2026. Chaque participant travaille librement dans le langage de son choix sans gêner les autres.

### 1. Créer son espace personnel
À la racine du dépôt, **créez un dossier à votre prénom ou pseudo** (en minuscules, ex. `alice/`) et placez-y tout votre code, vos fichiers de build (`dune-project`, `Cargo.toml`, `requirements.txt`…) et vos utilitaires partagés.

```text
aoc-2026/
├── assets/         # Visuels du README
├── notes/          # Fiches de correction communes (complexité, approches)
├── alice/          # Espace d'Alice (OCaml / Dune)
├── bob/            # Espace de Bob (Python)
└── charlie/        # Espace de Charlie (Rust / Cargo)
```

### 2. Ajouter sa solution au tableau
Une fois votre solution poussée dans votre dossier, ajoutez un lien relatif vers votre fichier dans le tableau ci-dessous :
- `★` : Partie 1 validée
- `★★` : Parties 1 et 2 validées

> [!IMPORTANT]
> **Règles du dépôt**
> - Ne modifiez que votre propre dossier (et votre colonne dans ce `README.md`).
> - Ne committez pas les fichiers d'entrée (`inputs/`) : ils sont normalement ignorés automatiquement par `.gitignore`.
> - Préfixez vos commits par votre prénom et le jour si possible (ex. `alice: day 01`).

---

## Participants

| Participant | Dossier | Langage | Commande d'exécution (ex. Jour 1) |
| :--- | :--- | :--- | :--- |
| **Alice** | [`alice/`](alice/) | ![OCaml](https://img.shields.io/badge/OCaml-EC6813?style=flat-square&logo=ocaml&logoColor=white) | `cd alice && dune exec bin/day01.exe` |
| **Bob** | [`bob/`](bob/) | ![Python](https://img.shields.io/badge/Python-3776AB?style=flat-square&logo=python&logoColor=white) | `python3 bob/day01.py` |
| **Charlie** | [`charlie/`](charlie/) | ![Rust](https://img.shields.io/badge/Rust-1b1f23?style=flat-square&logo=rust&logoColor=white) | `cd charlie && cargo run --bin day01` |

---

## Calendrier des solutions

| Jour | Alice | Bob | Charlie | Notes |
| :---: | :---: | :---: | :---: | :---: |
| **Jour 01** | [★★ day01.ml](alice/bin/day01.ml) | [★★ day01.py](bob/day01.py) | [★ day01.rs](charlie/src/bin/day01.rs) | [Fiche](notes/day01.pdf) |
| **Jour 02** | - | - | - | - |
| **Jour 03** | - | - | - | - |

> [!TIP]
> Pour récupérer les solutions des autres avant de pousser les vôtres sans créer de commits de fusion inutiles :
> ```bash
> git pull --rebase origin main
> git push origin main
> ```
