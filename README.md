# Transpileur COBOL vers langage algorithmique en OCaml

## Objectif

Générer un algorithme en langage algorithmique (anglais) à partir de code COBOL.

## Roadmap
### Étape 1 — Comprendre la grammaire COBOL
Périmètre :
- Divisions : IDENTIFICATION, DATA, PROCEDURE (priorité à la dernière)
- Instructions cibles : MOVE, IF/ELSE, PERFORM, COMPUTE, DISPLAY, STOP RUN, EVALUATE
- Format fixe uniquement au début (colonnes 7-72), le format libre c'est pour plus tard

---

### Étape 2 — Modéliser l'AST

---

### Étape 3 — Écrire le Lexer

Avec **ocamllex**, définir les tokens dans un fichier `.mll` :
- Mots-clés COBOL (`MOVE`, `IF`, `PERFORM`...)
- Identifiants, littéraux numériques et strings
- Gestion des colonnes fixes (ignorer colonnes 1-6 et 73+)
- Commentaires (ligne qui commence par `*` en colonne 7)

---

### Étape 4 — Écrire le Parser

Avec **Menhir**, fichier `.mly`. Traductions de la grammaire en règles BNF :

---

### Étape 5 — Écrire le Pretty-Printer (algo en anglais)

Un module Pprint qui traverse l'AST par pattern matching et produit du texte :

---

### Étape 6 — Gestion d'un fichier complet

Assembler le pipeline bout en bout :
```
fichier .cbl → Lexer → token list → Parser → AST → Pprint → texte
```

---

### Étape 7 — Support projet multi-fichiers + Copybooks

Résolution des `COPY "fichier.cpy"` : lire le copybook, insérer l'AST au bon endroit.
Puis traiter plusieurs `.cbl` en ordre de dépendances (graphe simple, tri topologique).

---

### Étape 8 — Enrichissement sémantique

- Détecter les patterns métier (`PERFORM UNTIL` → "Repeat until...")
- Nommer les procédures de façon lisible
- Inférer des blocs logiques depuis la structure des données

---

### Ordre des dépendances
```
0 → 1 → 2 → 3 → 4 → 5 → 6 → 7 → 8
                ↑
           (itératif, on revient sur l'AST à chaque nouvelle construction supportée)
```
Les étapes 2, 3, 4 forment une boucle : chaque nouvelle construction COBOL à supporter fait modifier l'AST, étendre le lexer, et ajouter une règle au parser.
