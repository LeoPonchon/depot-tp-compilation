# Compilateur Lisp avec Machine Virtuelle

## Architecture

Le système est composé de trois éléments principaux :

**vm.lisp**
- Instructions arithmétiques : LOAD, ADD, SUB, MUL, DIV
- Instructions de contrôle : JMP, JZ, JNZ, CALL, RET, LABEL
- Gestion des variables locales : ARG, LOCAL-GET, LOCAL-SET
- Manipulation de listes : CONS, CAR, CDR, ATOM, CONSP, NULL, SYMBOLP, NUMBERP

**compiler.lisp**
- `compile-expr` : compile une expression Lisp en bytecode
- `compile-defun` : compile une définition de fonction
- `compile-program` : compile un programme complet
- Gestion d'environnement lexical pour les variables locales (hash table)
- Support des structures : LET, IF, COND, LOOP, CASE, AND, OR, PROGN, SETF

**loader.lisp**
- `make-machine` : crée une nouvelle VM
- `test-run` : compile et exécute une expression
- `run-express` : compile des définitions puis exécute une expression
- `load-compile-run` : charge un fichier Lisp et l'exécute

## Fonctionnement

Le flux d'exécution standard :

1. Le code source Lisp est lu par le loader
2. Le compilateur transforme chaque expression en bytecode
3. Le bytecode est chargé dans la VM
4. La VM exécute le bytecode instruction par instruction
5. Le résultat est récupéré depuis la pile

### Exemple

```lisp
;; Code source : (+ 3 4)
;; Bytecode généré : ((LOAD 3) (LOAD 4) (ADD))
;; Exécution VM :
;;   - LOAD 3   → pile: [3]
;;   - LOAD 4   → pile: [3, 4]
;;   - ADD      → pile: [7]
;; Résultat : 7
```

## Exécution

```bash
clisp run-all-tests.lisp
```

## Bootstrapping

Le fichier `bootstrap.lisp` contient un mini-compilateur écrit en Lisp qui est lui-même exécuté dans la VM, permettant de démontrer qu'on peut en écrire un (de compilateur) s'exécutant dans sa propre VM. Ce mini-compilateur ne gère que les expressions simples (+, -, *, <, if).

## Implémentation partielle à terminer

**LABELS** : On évalue via l'interpréteur Common Lisp et on insère le résultat comme constante. Ce n'est pas parfait mais ça fonctionne pour l'instant.

**Closures** : On évalue via Common Lisp, pas d'implémentation de fermetures avec capture de variables.