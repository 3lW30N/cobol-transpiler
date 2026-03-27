# Transpileur COBOL vers pseudo-algorithme (OCaml)

## Objectif

Transformer un fichier COBOL en texte algorithmique lisible en anglais.

Pipeline actuel :

```text
fichier .cbl -> Lexer -> token list -> Parser -> AST -> Pprint -> texte
```

## Etat actuel

Le projet contient deja :

- un `Lexer` manuel (`lib/lexer.ml`),
- un `Parser` manuel (`lib/parser.ml`),
- un AST (`lib/ast.ml`),
- un pretty-printer (`lib/pprint.ml`),
- des tests (`test/test_cobol_transpiler.ml`).

### Sous-ensemble COBOL supporte

Parsing structurel actuellement implemente :

- `MOVE <expr> TO <expr>`
- `DISPLAY ...`
- `IF <expr> <op> <expr> ... ELSE ... END-IF`
- `STOP RUN`

Le parseur demarre a partir de `PROCEDURE DIVISION`.

### Lexer (format fixe)

Regles principales actuellement gerees :

- colonnes `1-6` ignorees,
- contenu apres la colonne `72` ignore,
- commentaires `*>` (ligne entiere et inline),
- identifiants COBOL, nombres, chaines, operateurs et ponctuation.

## Executer

Executer le transpileur sur `test/example.cbl` :

```bash
dune exec cobol-transpiler
```

Executer sur un autre fichier :

```bash
dune exec cobol-transpiler -- path/to/program.cbl
```

## Tester

```bash
dune test
```

## Exemple de sortie (style Pprint)

Pour des instructions COBOL simples :

```text
MOVE "Alice" TO WS-PRENOM
DISPLAY "Hello" WS-PRENOM
STOP RUN.
```

Le pretty-printer produit :

```text
Set WS-PRENOM to "Alice".
Print "Hello" WS-PRENOM.
Stop.
```

## Limites actuelles

- Pas encore de support structurel pour `PERFORM`, `COMPUTE`, `EVALUATE`, `STRING`, `INSPECT`.
- Gestion des erreurs encore simple (messages textuels sans positions precises).
- Format libre COBOL non gere pour l'instant.

## Prochaines etapes

1. Etendre l'AST et le parser (`PERFORM`, `COMPUTE`, `EVALUATE`).
2. Ajouter des erreurs parseur avec ligne/colonne.
3. Raffiner le `Pprint` (blocs plus riches, formatage configurable).
4. Ajouter le support copybooks/multi-fichiers.
