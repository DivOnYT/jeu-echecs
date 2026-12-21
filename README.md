# Jeu d’échecs en OCaml

Petit projet d’apprentissage qui expérimente la représentation d’un échiquier et le déplacement de pièces en OCaml. Il contient un début de jeu en terminal, mais **ce prototype n’est pas jouable en l’état** : le fichier principal a des erreurs de code et plusieurs règles essentielles ne sont pas encore implémentées. Voir [État actuel et limites](#état-actuel-et-limites) avant d’essayer de le lancer.

## Contenu du dépôt

| Fichier | Rôle |
| --- | --- |
| `jeu-echecs.ml` | Prototype principal : types des pièces, initialisation d’un plateau, affichage, saisie de coordonnées et boucle de jeu. |
| `prof.ml` | Ancienne expérimentation autour des propriétés et des déplacements. Ce fichier affiche un plateau de test au chargement ; ce n’est pas le jeu principal. |

Le projet n’a actuellement ni dépendance OCaml externe, ni fichier de configuration de build, ni tests automatisés.

## Prérequis et installation d’OCaml

Le code utilise seulement la bibliothèque standard d’OCaml. Il faut OCaml installé pour le charger dans l’interpréteur ou le compiler. Un gestionnaire de paquets OCaml comme `opam` est facultatif pour ce projet.

### Ubuntu ou Debian

```sh
sudo apt update
sudo apt install ocaml
ocaml -version
```

### macOS avec Homebrew

```sh
brew install ocaml
ocaml -version
```

### Windows

La voie la plus simple est d’utiliser [WSL](https://learn.microsoft.com/windows/wsl/) avec Ubuntu, puis de suivre les instructions Ubuntu ci-dessus. Il n’y a pas de configuration Windows native fournie par le projet.

## Récupérer le projet

Depuis un terminal avec Git installé :

```sh
git clone <URL_DU_DEPOT>
cd jeu-echecs
```

Remplacez `<URL_DU_DEPOT>` par l’adresse de ce dépôt. Si vous avez déjà les fichiers, placez-vous simplement dans le dossier qui contient `jeu-echecs.ml`.

## Lancer le jeu

**Il n’existe pas encore de commande permettant de démarrer une partie fonctionnelle.** Le point d’entrée prévu est la fonction `lancer_jeu ()` de `jeu-echecs.ml`, mais elle n’est pas appelée automatiquement et le fichier contient actuellement une erreur de compilation (détails ci-dessous).

Une fois les erreurs de compilation corrigées, le prototype pourra être chargé dans l’interpréteur OCaml depuis la racine du dépôt :

```sh
ocaml
```

Puis, dans l’invite `#` de l’interpréteur :

```ocaml
#use "jeu-echecs.ml";;
lancer_jeu ();;
```

Cette procédure est une indication du mode de lancement envisagé, **pas une garantie que le programme fonctionne actuellement**. Lancer `ocaml jeu-echecs.ml` ne suffit pas à commencer une partie : le fichier définit `lancer_jeu`, mais ne l’appelle pas.

## Utilisation envisagée

Quand la boucle principale fonctionne, elle doit afficher le plateau, indiquer le joueur actif et demander les coordonnées de départ puis d’arrivée. La saisie se fait avec des nombres entiers lus séparément. Le code indexe le plateau comme un tableau de 8 × 8 et les indices valides vont de `0` à `7`.

La représentation et les messages de saisie sont actuellement ambigus : le programme demande des positions « y puis x », mais lit des valeurs dans des variables `x` puis `y`, et l’affichage ne dessine pas de coordonnées. N’interprétez donc pas ces indications comme une notation d’échecs fiable. Les colonnes `a`–`h`, les rangées `1`–`8` et la notation des coups ne sont pas prises en charge.

## Ce que le prototype contient

- Un type `player` pour distinguer `Player1` et `Player2`.
- Un type de pièce avec pion, cavalier, reine, roi, tour, fou et case vide.
- Une structure de plateau comportant une grille, les pièces de chaque joueur et des listes de pièces capturées.
- Une initialisation qui place les pièces sur un tableau de 8 × 8.
- Un affichage rudimentaire dans le terminal avec des symboles Unicode.
- Des fonctions de vérification de déplacements et des ébauches de détection d’échec et de mat.
- Une lecture interactive de coordonnées et une boucle alternant les joueurs, prévue dans `jeu-echecs.ml`.

Ces éléments sont des ébauches, pas une implémentation complète ni validée des échecs.

## État actuel et limites

### Bloqueurs d’exécution

- Dans `jeu-echecs.ml`, des motifs écrivent `Vide _`, alors que `Vide` est défini sans argument. OCaml rejette ces motifs ; le fichier principal ne peut donc pas être chargé tel quel.
- Les fonctions de chemin diagonal et de chemin de dame réutilisent la position de départ à la place de la position d’arrivée. La vérification du trajet est donc incorrecte, même après correction de l’erreur de motif.
- La fonction qui déplace une pièce intercepte certaines erreurs d’entrée en affichant un message et en retournant le plateau inchangé. La boucle principale peut alors prendre ce retour pour un déplacement réussi et passer le tour.
- Le point d’entrée n’est jamais appelé automatiquement.

### Règles d’échecs absentes ou incorrectes

- Les déplacements ne sont pas validés de manière cohérente : par exemple, le contrôle du roi ne vérifie qu’une différence sur un axe, et plusieurs pièces ne vérifient pas correctement leur trajet ni les cases occupées.
- Les prises, la propriété des pièces et le respect du joueur dont c’est le tour ne sont pas correctement contrôlés pour toutes les pièces.
- Le déplacement des pions, leurs captures et l’orientation des coordonnées sont incohérents avec leur position initiale.
- Le roi peut être laissé en échec ; la détection d’échec et de mat est incomplète et ne simule pas les réponses légales à l’échec.
- Le roque, la prise en passant, la promotion, le pat, les répétitions, la règle des cinquante coups et les nuls ne sont pas gérés.
- Il n’y a ni sauvegarde, ni chargement, ni interface graphique, ni mode réseau, ni adversaire informatique.

### Autres limites

- `prof.ml` est un fichier expérimental séparé. Il contient une initialisation de test et exécute `showGrid init_test` lorsqu’il est chargé ; son affichage ne représente pas une partie complète.
- Les glyphes Unicode peuvent s’afficher différemment selon la police et le terminal.
- Aucune suite de tests n’est fournie. Le dépôt ne contient pas non plus de documentation de règles ou de fichier de build.

## Développement et vérification

Pour vérifier si OCaml peut analyser le fichier principal, depuis la racine :

```sh
ocamlc -c jeu-echecs.ml
```

Cette commande devrait échouer tant que les motifs `Vide _` et les autres erreurs de compilation n’ont pas été corrigés. Elle ne lance pas le jeu. Le fichier `prof.ml` peut être chargé séparément dans l’interpréteur, mais il s’agit d’un prototype indépendant et son affichage au chargement est attendu.

## Contributions

Les améliorations prioritaires sont de rendre le projet compilable, fixer une convention de coordonnées, centraliser la validation des coups, vérifier toutes les règles avant de muter le plateau, puis ajouter des tests pour chaque pièce et les situations d’échec. En l’état, toute contribution doit traiter le code comme un prototype incomplet plutôt que comme un jeu d’échecs conforme.
