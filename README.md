# AbaloneOcaml 

Ce projet est une implémentation en OCaml du jeu de société Abalone. Deux joueurs s'affrontent sur un plateau hexagonal, chacun disposant de billes. L'objectif est de pousser les billes adverses hors du plateau pour remporter la partie.

<div align="center">
  <img src="https://upload.wikimedia.org/wikipedia/commons/5/57/Abalone_standard.svg" alt="Abalone" width="400"/>
</div>


## Règle du jeu
Page Wikipedia : https://fr.wikipedia.org/wiki/Abalone_(jeu)

Chaque joueur dispose de 14 billes, réparties de part et d'autre du plateau. À tour de rôle, les joueurs peuvent déplacer leurs billes en choisissant parmi deux types de mouvements :

**Poussée** (_push_) : un joueur peut pousser une de ses billes, pouvant ainsi déplacer jusqu'à deux de ses propres billes et au maximum deux billes adverses.

<div align="center">
    <img src="https://upload.wikimedia.org/wikipedia/commons/2/28/Abalone_inline.svg" alt="Abalone" width="150"/>
</div>

**Déplacement groupé** (_pull_) : un joueur peut sélectionner jusqu'à trois de ses propres billes et les déplacer ensemble dans une direction commune.

<div align="center">
    <img src="https://upload.wikimedia.org/wikipedia/commons/4/48/Abalone_broadside.svg" alt="Abalone" width="150"/>
</div>


## Comment jouer ?

Lorsque vous lancerez une partie, toutes les actions seront guidés dans le terminal.
Chaques actions consisteent à séléctionner une bille en precisant sa position puis de préciser la direction voulue.


**Plateau du jeu avec les positions:**
```ruby
 A           A1   A2   A3   A4   A5 

 B         B1   B2   B3   B4   B5   B6 

 C       C1   C2   C3   C4   C5   C6   C7  

 D     D1   D2   D3   D4   D5   D6   D7   D8  

 E   E1   E2   E3   E4   E5   E6   E7   E8   E9  

 F     F1   F2   F3   F4   F5   F6   F7   F8  

 G       G1   G2   G3   G4   G5   G6   G7  

 H         H1   H2   H3   H4   H5   H6 

 I           I1   I2   I3   I4   I5  

```

Dans le cas du déplacment groupé il faut préciser la bille de base qu'on selectionne, le nombre total,
la direction du nombre de billes et la direction de leur déplacement.

**Exemple:**
Pour déplacer les billes C3 C4 C5 en bas a droite :
```ruby
Quel action souhaitez vous faires ?
(1) Push (2) Pull : 2

Choisissez des coordonnées (En commençant par la ligne et ensuite par la colonne) : C3

Combien de pion souhaitez-vous pull ? (minimum 1 et maximum 3) : 3

Choisissez la direction : 
 (1) Up Left
 (2) Up Right
 (3) Left
 (4) Right
 (5) Down Left
 (6) Down Right
 (9) Retour au menu
Direction des alliés : 4

Direction voulue : 6

```

Commencer par C5 et en séléctionnant par la gauche aurait fonctionné.



## Comment lancer le jeu ?
Il faut d'abord intaller la dépendant `ounit2` avant de pouvoir exécuter notre jeu :
```ruby
opam install ounit2
```
Placez vous dans le repertoire abalone (le 2ème) puis exécutez :
```ruby
dune exec abalone
```