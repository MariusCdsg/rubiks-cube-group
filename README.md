# Rubik's Cube Group – TIPE

Mon TIPE porte sur le groupe du Rubik's Cube.
L'objectif est d'analyser la structure du groupe, les ordres des éléments, et de les simuler afin d'étudier leurs propriétés statistiques.

---

## Résultat principal

Pour le cube 3×3×3, l'ordre maximal est **1260**.
L'ordre maximal dans le groupe du nxnxn stagne pour n plus grand que 6.

---

## Organisation du projet

- `src/` : code OCaml principal
- `analyse/` : scripts Python pour l'analyse des résultats, comparaison avec la théorie, et génération de graphes
- `exports/` : exemples de résultats de simulations
- `docs/` : rapport et présentation du TIPE

---

## Utiliser le code

Le programme ne produit pas d'affichage interactif : il manipule des permutations en mémoire, calcule des ordres, et écrit les résultats statistiques dans `exports/` pour analyse en Python.

### Calculer l'ordre d'un algorithme connu

```ocaml
(* l'un des algorithmes atteignant l'ordre maximal *)
let algo = cube_decoder "R U2 D' B D'" in
cube_order algo  (* = 1260 *)
```

### Lancer une simulation en masse

```ocaml
(* génère 10 000 cubes 5x5x5 aléatoires valides et exporte leur ordre
   dans exports/resultatsn5.txt *)
calculer_exporter 5

```

---

## Compilation (OCaml)

Depuis la racine du projet :

```bash
make
./prog_test
./prog_main
```

## Analyse (Python)

```bash
pip install -r requirements.txt
python analyse/comparaison.py
```
