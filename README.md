<div align="center">
  <img src="assets/banner.svg" alt="Advent of Code 2026" width="100%" />

  <br/>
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

| Participant | Dossier | Langage |
| :--- | :--- | :--- |
| **Alice** | [`antoine/`](antoine/) | <img src="https://cdn.simpleicons.org/ocaml/EC6813" width="16" height="16" align="absmiddle" />&nbsp;OCaml |
| **Bob** | [`bob/`](bob/) | <img src="https://cdn.simpleicons.org/python/3776AB" width="16" height="16" align="absmiddle" />&nbsp;Python |
| **Charlie** | [`charlie/`](charlie/) | <img src="https://cdn.simpleicons.org/rust/DEA584" width="16" height="16" align="absmiddle" />&nbsp;Rust |
---

## Calendrier des solutions

| Jour | Antoine | Bob | Charlie | Notes |
| :---: | :---: | :---: | :---: | :---: |
| **Jour 01** | [★★ day01.ml](antoine/bin/day01.ml) | [★★ day01.py](bob/day01.py) | [★ day01.rs](charlie/src/bin/day01.rs) | [Fiche](notes/day01.pdf) |
| **Jour 02** | - | - | - | - |
| **Jour 03** | - | - | - | - |

> [!TIP]
> Pour récupérer les solutions des autres avant de pousser les vôtres sans créer de commits de fusion inutiles :
> ```bash
> git pull --rebase origin main
> git push origin main
> ```
