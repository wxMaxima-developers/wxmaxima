# Le manuel de l'utilisateur de wxMaxma

WxMaxima est une interface utilisateur graphique (GUI) pour le système de
calcul formel (CAS) _Maxima_. wxMaxima permet d’utiliser toutes les
fonctions de _Maxima_. De plus, il propose des assistants pratiques pour
accéder aux fonctionnalités les plus couramment utilisées. Ce manuel décrit
certaines des fonctionnalités qui font de wxMaxima l’une des interfaces
graphiques les plus populaires pour _Maxima_.

![wxMaxima logo](./wxMaximaLogo.png){ id=img_wxMaximaLogo }

______________________________________________________________________

# Introduction à wxMaxima

## _Maxima_ et wxMaxima

Dans le domaine de l’open source, les grands systèmes sont normalement
divisés en projets plus petits, plus faciles à gérer pour de petits groupes
de développeurs. Par exemple, un programme de gravure de CD se compose d’un
outil en ligne de commande qui grave réellement le CD et d’une interface
utilisateur graphique qui permet aux utilisateurs de l’utiliser sans avoir à
apprendre toutes les options de la ligne de commande, voire sans utiliser la
ligne de commande du tout. L’un des avantages de cette approche est que le
travail de développement investi dans le programme en ligne de commande peut
être partagé par de nombreux programmes : le même programme de gravure de CD
en ligne de commande peut être utilisé comme plug-in « envoyer vers le CD »
pour un gestionnaire de fichiers, pour la fonction « graver sur CD » d’un
lecteur de musique et comme graveur de CD pour un outil de sauvegarde sur
DVD. Un autre avantage est que la division d’une tâche importante en parties
plus petites permet aux développeurs de fournir plusieurs interfaces
utilisateur pour le même programme.

Un système de calcul formel (CAS) comme _Maxima_ s'intègre dans ce cadre. Un
CAS peut fournir la logique derrière une application de type calculatrice à
précision arbitraire ou effectuer des transformations automatiques de
formules en arrière-plan d'un système plus large (par exemple,
[Sage](https://www.sagemath.org/)). Alternativement, il peut être utilisé
directement comme un logiciel autonome. _Maxima_ peut être accessible via
une ligne de commande. Cependant, une interface comme _wxMaxima_ s'avère
souvent un moyen plus efficace d'accéder au logiciel, surtout pour les
nouveaux utilisateurs.

### _Maxima_

_Maxima_ est un système complet de calcul formel (CAS). Un CAS est un
programme capable de résoudre des problèmes mathématiques en manipulant des
formules et en retournant des expressions algébriques qui résolvent le
problème, plutôt que de simplement fournir une valeur numérique du
résultat. Autrement dit, _Maxima_ peut fonctionner comme une calculatrice
qui donne  des valeurs numériques des variables, mais il peut aussi fournir
des solutions analytiques formelles. De plus, il propose une gamme de
méthodes numériques pour analyser des équations ou des systèmes d’équations
qui ne peuvent pas être résolus de manière formelle.

![Copie d'écran Maxima, ligne de commande](./maxima_screenshot.png){
id=img_maxima_screenshot }

Une documentation détaillée pour _Maxima_ est [disponible sur Internet](https://maxima.sourceforge.io/documentation.html). Une partie de cette documentation est également accessible dans le menu d’aide de wxMaxima. Appuyer sur la touche d’aide (sur la plupart des systèmes, la touche <kbd>F1</kbd>) fait en sorte que la fonction d’aide contextuelle de _wxMaxima_ ouvre automatiquement la page du manuel de _Maxima_ correspondant à la commande située au niveau du curseur.

### WxMaxima

_WxMaxima_ est une interface utilisateur graphique qui offre toutes les
fonctionnalités et toute la flexibilité de _Maxima_. WxMaxima offre aux
utilisateurs un affichage graphique et de nombreuses fonctionnalités qui
facilitent le travail avec _Maxima_. Par exemple, _wxMaxima_ permet
d’exporter le contenu de n’importe quelle cellule (ou, si nécessaire,
n’importe quelle partie d’une formule également) sous forme de texte, de
LaTeX ou de spécification MathML en un simple clic droit. En effet, un
classeur entier peut être exporté, soit sous forme de fichier HTML, soit
sous forme de fichier LaTeX, soit sous forme de fichier Typst. La
documentation de _wxMaxima_, y compris des classeurs illustrant certains
aspects de son utilisation, est disponible en ligne sur le [site d’aide de
_wxMaxima_](https://wxMaxima-developers.github.io/wxmaxima/help.html), ainsi
que via le menu d’aide.

![fenêtre de wxMaxima](./wxMaximaWindow.png){ id=img_wxMaximaWindow }

Les calculs saisis dans _wxMaxima_ sont exécutés en arrière-plan par l'outil
en ligne de commande _Maxima_.

## Notions de base sur les classeurs

Une grande partie de _wxMaxima_ est explicite d’elle-même, mais certains
détails demandent attention. [Ce
site](https://wxMaxima-developers.github.io/wxmaxima/help.html) contient un
certain nombre de classeurs qui abordent divers aspects de
_wxMaxima_. Parcourir certains d’entre eux (en particulier le « tutoriel
_(wx)Maxima_ en 10 minutes ») permettra de se familiariser davantage à la
fois avec le contenu de _Maxima_ et avec l’utilisation de _wxMaxima_ pour
interagir avec _Maxima_. Ce manuel se concentre sur la description des
aspects de _wxMaxima_ qui ne sont pas susceptibles d’être évidents
d’eux-mêmes et qui pourraient ne pas être abordés dans la documentation en
ligne.

### Initiation aux feuilles de travail

L’une des très rares choses qui ne sont pas standard dans _wxMaxima_ est
qu’il organise les données destinées à _Maxima_ en cellules qui ne sont
évaluées (c’est-à-dire envoyées à _Maxima_) que lorsque l’utilisateur le
demande. Lorsqu’une cellule est évaluée, toutes les commandes de cette
cellule, et uniquement cette cellule, sont évaluées en lot. (L’affirmation
précédente n’est pas tout à fait exacte : on peut sélectionner un ensemble
de cellules adjacentes et les évaluer ensemble. De plus, on peut demander à
_Maxima_ d’évaluer toutes les cellules d’un classeur en une seule passe.)
L’approche de _WxMaxima_ pour soumettre des commandes à l’exécution peut
sembler inhabituelle au premier abord. Elle facilite toutefois
considérablement le travail sur de grands documents (où l’utilisateur ne
souhaite pas que chaque modification déclenche automatiquement une
réévaluation complète de tout le document). Cette approche est également
très pratique pour le débogage.

Si du texte est saisi dans _wxMaxima_, une nouvelle cellule est
automatiquement créée dans le notebook. Le type de cette cellule peut être
sélectionné dans la barre d'outils. Si une cellule de code est créée, elle
peut être envoyée à _Maxima_, ce qui affiche le résultat du calcul en
dessous du code. Une paire de ce type de commandes est présentée ci-dessous.

![Cellules entrée/sortie cell](./InputCell.png){ id=img_InputCell }

Lors de l’évaluation du contenu d’une cellule d’entrée, _Maxima_ attribue à
l’entrée une étiquette (affichée par défaut en rouge et reconnaissable au
préfixe `%i`) à laquelle on peut se référer ultérieurement dans la session
_wxMaxima_. La sortie générée par _Maxima_ reçoit également une étiquette
commençant par `%o` et, par défaut, elle est masquée, sauf si l’utilisateur
attribue un nom à la sortie. Dans ce cas, l’étiquette définie par
l’utilisateur est affichée par défaut. L’étiquette de type `%o` générée
automatiquement par _Maxima_ reste toutefois accessible.

Outre les cellules d’entrée, _wxMaxima_ permet d’insérer des cellules de
texte pour la documentation, des cellules d’image, des cellules de titre, de
chapitre et de section. Chaque cellule dispose de son propre historique
d’annulation, ce qui facilite le débogage en modifiant les valeurs de
plusieurs cellules puis en annulant progressivement les changements
inutiles. De plus, le notebook en lui-même possède un historique
d’annulation global qui permet d’annuler les modifications, ajouts et
suppressions de cellules.

La figure ci-dessous montre différents types de cellules (cellules de titre,
cellules de section, cellules de sous-section, cellules de texte, cellules
d’entrée/sortie et cellules d’image).

![Exemple de cellules différentes de wxMaxima](./cell-example.png){
id=img_cell-example }

### Cellules

Le notebook est organisé en cellules. WxMaxima distingue les types de
cellules suivants  :

- Cellules mathématiques, contenant une ou plusieurs lignes de saisie
  _Maxima_.
- Sortie de, ou une question de, _Maxima_.
- Cellules image.
- Cellules de texte, qui peuvent par exemple être utilisées pour la
  documentation.
- Un titre, une section ou une sous-section. 6 niveaux de titres différents
  sont possibles.
- Sauts de page.

Par défaut, _wxMaxima_ crée automatiquement une cellule de calcul lorsque du
texte est saisi. Pour créer des cellules d’un autre type, utilisez le menu
Cellule, les raccourcis clavier indiqués dans ce menu ou la liste déroulante
de la barre d’outils. Une fois qu’une cellule non mathématique est créée,
tout ce qui y est saisi est interprété comme du texte.

Un [commentaire (style
C)](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#Comments)
peut être inséré dans une cellule de calcul comme suit : `/* Ce commentaire
sera ignoré par Maxima */`

"`/*`" indique le début du commentaire, "`*/`" la fin.

### Curseurs horizontal et vertical

Si l’utilisateur tente de sélectionner une phrase complète, un traitement de
texte étendra automatiquement la sélection pour qu’elle commence et se
termine aux limites d’un mot. De même, si plusieurs cellules sont
sélectionnées, _wxMaxima_ étendra la sélection aux cellules entières.

Ce qui n’est pas standard, c’est que _wxMaxima_ offre une facilité pour le
glisser-déposer en définissant deux types de curseurs. _WxMaxima_ bascule
automatiquement de l’un à l’autre lorsque cela est nécessaire :

- Le curseur est dessiné horizontalement s’il est déplacé dans l’espace
  entre deux cellules ou en cliquant à cet endroit.
- Un curseur vertical qui fonctionne à l’intérieur d’une cellule. Ce curseur
  est activé en déplaçant le curseur à l’intérieur d’une cellule à l’aide du
  pointeur de la souris ou des touches de direction, et fonctionne de
  manière similaire à celui d’un éditeur de texte.

Lorsque vous démarrez wxMaxima, vous ne voyez que le curseur horizontal clignotant. Si vous commencez à taper, une cellule mathématique est automatiquement créée et le curseur devient un curseur vertical classique (vous verrez une flèche vers la droite comme « invite » ; une fois la cellule mathématique évaluée (<kbd>CTRL</kbd>+<kbd>ENTRÉE</kbd>), vous verrez les étiquettes, par exemple `(%i1)`, `(%o1)`).

![curseur horizontal (clignotant) après le démarrage de
wxMaxima](./horizontal-cursor-only.png){ id=img_horizontal_cursor_only }

Vous pourrez peut-être vouloir créer un type de cellule différent (via le
menu "Cellule"), comme une cellule de titre ou une cellule de texte, pour
décrire ce que vous allez faire lorsque vous commencerez à créer votre
notebook.

La cellule dans laquelle se trouve le curseur peut être transformée en un autre type au clavier : <kbd>CTRL</kbd>+<kbd>MAJ</kbd>+<kbd>1</kbd> en fait une cellule de texte, <kbd>2</kbd> à <kbd>7</kbd> en font un titre, une section, une sous-section, une sous-sous-section, un titre de niveau 5 ou un titre de niveau 6 (les mêmes chiffres qui insèrent ces cellules avec <kbd>CTRL</kbd> seul), et <kbd>CTRL</kbd>+<kbd>MAJ</kbd>+<kbd>ÉCHAP</kbd> en fait une cellule de code.

Si vous naviguez entre les différentes cellules, vous verrez également le
curseur horizontal (clignotant), indiquant l'endroit où vous pouvez insérer
une nouvelle cellule dans votre notebook (soit une cellule mathématique, en
commençant simplement à saisir votre formule, soit un autre type de cellule
en utilisant le menu).

![curseur horizontal (clignotant) entre deux
cellules](./horizontal-cursor-between-cells.png){
id=img_horizontal_cursor_between_cells }

### Envoi des cellules à Maxima

La commande d’une cellule de code est exécutée une fois en appuyant sur <kbd>CTRL</kbd>+<kbd>ENTRÉE</kbd>, <kbd>MAJ</kbd>+<kbd>ENTRÉE</kbd> ou la touche <kbd>ENTRÉE</kbd> du pavé numérique. Par défaut, _wxMaxima_ exécute les commandes lorsque l’on appuie sur <kbd>CTRL</kbd>+<kbd>ENTRÉE</kbd> ou <kbd>MAJ</kbd>+<kbd>ENTRÉE</kbd>, mais _wxMaxima_ peut être configuré pour exécuter les commandes en réponse à la touche <kbd>ENTRÉE</kbd>.

![Saisie d’une commande dans une nouvelle cellule et envoi à Maxima avec
MAJ+ENTRÉE](./EvaluateCell.png){ id=img_EvaluateCell }

### Complétion automatique des commandes

_WxMaxima_ contient une fonction de complétion automatique qui est déclenchée via le menu (Cellule/Compléter le mot) ou, alternativement, en appuyant sur la combinaison de touches <kbd>CTRL</kbd>+<kbd>ESPACE</kbd>. La complétion automatique est sensible au contexte. Par exemple, si elle est activée dans une spécification d’unité pour ezUnits, elle proposera une liste des unités applicables.

![ezUnits](./ezUnits.png){ id=img_ezUnits }

En plus de compléter un nom de fichier, un nom d’unité ou le nom de la commande ou de la variable en cours, la complétion automatique est capable d’afficher un modèle pour la plupart des commandes, indiquant le type (et la signification) des paramètres attendus par ce programme. Pour activer cette fonction, appuyez sur <kbd>MAJ</kbd>+<kbd>CTRL</kbd>+<kbd>ESPACE</kbd> ou sélectionnez l’élément de menu correspondant (Cellule/Afficher le modèle).

#### Caractères grecs

Traditionnellement, les ordinateurs stockaient les caractères sur 8 bits, ce
qui permet un maximum de 256 caractères différents. Toutes les lettres,
chiffres et symboles de contrôle (fin de transmission, fin de chaîne, lignes
et bordures pour dessiner des rectangles autour des menus, etc.) de presque
n'importe quelle langue pouvaient tenir avec cette limite.

Pour la plupart des pays, la page de codes de 256 caractères choisie
n'inclut cependant pas des éléments comme les lettres grecques, pourtant
fréquemment utilisées en mathématiques. Pour surmonter ce type de
limitation, [Unicode](https://home.unicode.org/) a été inventé : il s'agit
d'un encodage qui permet aux textes en anglais de s'afficher normalement,
tout en utilisant bien plus que 256 caractères.

_Maxima_ prend en charge Unicode s’il a été compilé avec un compilateur Lisp
qui prend en charge Unicode ou qui ne se soucie pas de l’encodage des
polices. Comme au moins l’une de ces deux conditions est probablement
remplie, _WxMaxima_ offre une méthode de saisie des caractères grecs au
clavier :

- Une lettre grecque peut être saisie en appuyant sur la touche
  <kbd>ÉCHAP</kbd> puis en commençant à taper le nom du caractère grec.
- - Une lettre grecque peut être saisie en appuyant sur la touche
  <kbd>ÉCHAP</kbd>, puis en commençant à taper le nom du caractère grec.
  - Elle peut aussi être saisie en appuyant sur <kbd>ÉCHAP</kbd>, une lettre
  (ou deux pour la lettre grecque omicron), puis à nouveau sur
  <kbd>ÉCHAP</kbd>. Dans ce cas, les lettres suivantes sont prises en charge
  :

| touche | Lettre grecque | touche | Lettre grecque | touche | Lettre grecque |
| :-: | :----------: | :-: | :----------: | :-: | :----------: |
|  a  |    alpha     |  i  |     iota     |  r  |     rho      |
|  b  |     beta     |  k  |    kappa     |  s  |    sigma     |
|  g  |    gamma     |  l  |    lambda    |  t  |     tau      |
|  d  |    delta     |  m  |      mu      |  u  |   upsilon    |
|  e  |   epsilon    |  n  |      nu      |  f  |     phi      |
|  z  |     zeta     |  x  |      xi      |  c  |     chi      |
|  h  |     eta      | om  |   omicron    |  y  |     psi      |
|  q  |    theta     |  p  |      pi      |  o  |    omega     |
|  A  |    Alpha     |  I  |     Iota     |  R  |     Rho      |
|  B  |     Beta     |  K  |    Kappa     |  S  |    Sigma     |
|  G  |    Gamma     |  L  |    Lambda    |  T  |     Tau      |
|  D  |    Delta     |  M  |      Mu      |  U  |   Upsilon    |
|  E  |   Epsilon    |  N  |      Nu      |  P  |     Phi      |
|  Z  |     Zeta     |  X  |      Xi      |  C  |     Chi      |
|  H  |     Eta      | Om  |   Omicron    |  Y  |     Psi      |
|  T  |    Theta     |  P  |      Pi      |  O  |    Omega     |

Vous pouvez également utiliser la barre latérale « Lettres grecques » pour
insérer les lettres grecques.

##### Attention : caractères ressemblants

Plusieurs lettres latines ressemblent aux lettres grecques, par exemple la
lettre latine "A" et la lettre grecque "Alpha". Bien qu'elles aient la même
apparence, ce sont deux caractères Unicode distincts, représentés par des
codages Unicode (nombres) différents.

Cela peut poser problème si vous attribuez une valeur à la variable A et que
vous utilisez ensuite la lettre grecque Alpha pour faire quelque chose avec
cette variable, notamment sur les impressions. Pour la lettre grecque mu
(utilisée aussi comme préfixe pour micro), il existe également deux codages
Unicode différents.

La barre latérale « Lettres grecques » offre donc l’option de désactiver les
caractères similaires (ce paramètre peut être modifié via un menu accessible
par un clic droit).

Le même mécanisme permet également de saisir divers symboles mathématiques :

Touches à saisir | symbole mathématique                                            |
|---------------|-----------------------------------------------------------------|
| hbar           | Constante de Planck : un h avec une barre horizontale au-dessus |
| Hbar           | un H avec une barre horizontale au-dessus                       |
| 2              | au carré                                                        |
| 3              | à la puissance trois                                            |
| /2             | 1/2                                                             |
| partial        | symbole de dérivation partielle (le d de dx/dt)                 |
| integral       | symbole intégrale                                               |
| sq             | racine carrée                                                   |
| ii             | imaginaire                                                      |
| ee             | appartient à                                                    |
| in             | dans                                                            |
| impl implies   | implique                                                        |
| inf            | infini                                                          |
| empty          | ensemble vide                                                   |
| TB             | grand triangle vers la droite                                   |
| tb             | petit triangle vers la droite                                   |
| and            | et                                                              |
| or             | ou                                                              |
| xor            | ou exclusif                                                     |
| nand           | et non                                                          |
| nor            | ni                                                              |
| equiv          | équivalent à                                                    |
| not            | non                                                             |
| union          | union                                                           |
| inter          | intersection                                                    |
| subseteq       | sous-ensemble ou égal                                           |
| subset         | sous-ensemble                                                   |
| notsubseteq    | n'est pas un  sous-ensemble ou égal                             |
| notsubset      | n'est pas un sous-ensemble                                      |
| approx         | approximativement                                               |
| propto         | proportionnel à                                                 |
| neq != /= ou # | différent de                                                    |
| +/- ou pm      | signe plus/moins                                                |
| \<= ou leq     | inférieur ou égal à                                             |
| >= ou geq      | supérieur ou égal à                                             |
| \<\< ou ll     | beaucoup plus petit que                                         |
| >> ou gg       | beaucoup plus grand que                                         |
| qed            | fin de preuve                                                   |
| nabla          | opérateur nabla                                                 |
| sum            | symbole somme                                                   |
| prod           | symbole produit                                                 |
| exists         | il existe                                                       |
| nexists        | il n'existe pas                                                 |
| parallel       | symbole parallèle                                               |
| perp           | symbole perpendiculaire                                         |
| leadsto        | symbole mène à                                                  |
| ->             | flèche vers la droite                                           |
| -->            | longue flèche vers la droite                                    |

Vous pouvez aussi utiliser la barre latérale « Symboles » pour saisir ces
symboles mathématiques.

Si un symbole spécial ne figure pas dans la liste, il est possible de saisir n’importe quel caractère Unicode en appuyant sur <kbd>ÉCHAP</kbd> [numéro du caractère (hexadécimal)] <kbd>ÉCHAP</kbd>. De plus, la barre latérale « symboles » dispose d’un menu contextuel accessible par clic droit qui permet d’afficher une liste de tous les symboles Unicode disponibles que l’on peut ajouter à cette barre d’outils ou à la feuille de travail.

<kbd>ESC</kbd><kbd>6</kbd><kbd>1</kbd><kbd>ESC</kbd> donne donc un `a`. Pendant que vous saisissez le nombre, la liste des symboles affiche le caractère qu’il représente et son nom Unicode.

Si le nombre est aussi le début du nom d’un symbole (`be` pourrait être le début de `beta`, ou le caractère ¾ avec le nombre `be`), c’est le nom qui l’emporte. Un `0` initial ou `u+` en fait un nombre : <kbd>ESC</kbd>`u+be`<kbd>ESC</kbd> et <kbd>ESC</kbd>`00be`<kbd>ESC</kbd> donnent tous deux un `¾`.

Une lettre accentuée pour laquelle Unicode n’a pas de caractère propre, comme un t surmonté d’une barre, est une lettre suivie d’un accent « combinant » : <kbd>t</kbd><kbd>ESC</kbd><kbd>3</kbd><kbd>0</kbd><kbd>4</kbd><kbd>ESC</kbd> donne `t̄`, que _Maxima_ traite comme un nom de variable ordinaire.

Les symboles dont on a souvent besoin peuvent être ajoutés à la barre latérale « Symboles » dans l’onglet « Options » de la boîte de dialogue de configuration (Édition -> Configurer), où l’on peut aussi leur attribuer un raccourci clavier. Une lettre accentuée y compte pour un seul symbole et obtient un seul bouton. Les lettres grecques et les symboles que les barres latérales affichent de toute façon peuvent aussi y recevoir un raccourci clavier, ou par un clic droit sur leur bouton dans la barre latérale. Un raccourci doit contenir <kbd>Ctrl</kbd> ou <kbd>Alt</kbd>, ou être une touche de fonction, et saisit son symbole lorsque la feuille de travail a le focus du clavier. La boîte de dialogue de configuration avertit si une entrée de menu utilise déjà les mêmes touches.

Veuillez noter que la plupart de ces symboles (les exceptions notables étant
les symboles logiques) n’ont pas de signification particulière dans _Maxima_
et seront donc interprétés comme des caractères ordinaires. Si _Maxima_ est
compilé avec un Lisp qui ne prend pas en charge les caractères Unicode, ils
peuvent provoquer un message d’erreur.

Il peut arriver que des caractères grecs ou des symboles mathématiques ne soient pas inclus dans la police sélectionnée ; ils ne peuvent alors pas être affichés. Pour résoudre ce problème, sélectionnez d’autres polices (via : Édition -> Configurer -> Style).

### Remplacement de caractères unicodes

wxMaxima remplacera plusieurs caractères Unicode par leurs expressions Maxima respectives, par exemple `²` par `^2`, `³` par `^3`, `≠` par `#` ou `≤` par `<=`.

Les caractères Unicode qui représentent un nom Maxima sont plutôt définis
comme alias _Maxima_ de ce nom au démarrage de _Maxima_ par wxMaxima : `π`
pour `%pi`, `ⅈ` pour `%i`, `ⅇ` pour `%e`, `∞` pour `inf`, le signe Sigma
(mathématique) (qui n’est pas le même caractère Unicode que la lettre
grecque correspondante) pour `sum`, `∏` pour `product`, `∫` pour
`integrate`, le signe racine carrée pour `sqrt` et `⋀`, `⋁`, `⊻`, `⊼`, `⊽`,
`⇒`, `⇔` et `¬` pour `and`, `or`, `xor`, `nand`, `nor`, `implies`, `equiv`
et `not`. Ils fonctionnent donc aussi dans les fichiers chargés par
`batch()` ou `load()`, et `aliases` liste les noms qu’ils
représentent. Comme _Maxima_ lit ces caractères comme des lettres, il faut
les séparer des noms voisins par des espaces dans un tel fichier : `a⋀b` est
un nom de variable, `a ⋀ b` signifie `a and b`. Dans une cellule de saisie,
wxMaxima ajoute ces espaces automatiquement. Il met aussi des parenthèses
autour d’un nombre ou d’une variable qui suit directement le signe racine
carrée, de sorte que `√2` signifie `sqrt(2)`.

Unicode comporte plusieurs fractions « courantes » encodées comme un seul
point de code Unicode : `¼, ½, ¾, ⅐, ⅑, ⅒, ⅓, ⅔, ⅕, ⅖, ⅗, ⅘, ⅙, ⅚, ⅛, ⅜, ⅝,
⅞`

wxMaxima les remplacera par leurs représentations Maxima, par exemple
`(1/4)`, avant que la saisie ne soit envoyée à Maxima. Il existe également
`⅟`, qui sera remplacé par `1/`, et `↉` (utilisé au baseball), qui sera
remplacé par `(0/3)`.

Il est recommandé d’utiliser le **code Maxima** (et non ces points de code
Unicode) dans les cellules de saisie. Raisons : (a) il se peut que la police
utilisée pour la saisie mathématique ne les contienne pas ;  (b) si vous
enregistrez le document au format `wxm`, celui-ci est généralement lisible
par Maxima en ligne de commande, mais ces substitutions ne fonctionneront
évidemment pas dans Maxima en ligne de commande. Toutefois, ces caractères
peuvent apparaître si vous copiez-collez une formule depuis un autre
document.

### Panneaux latéraux

Les raccourcis vers les commandes les plus importantes de _Maxima_, comme
une table des matières, des fenêtres avec des messages de débogage ou un
historique des dernières commandes exécutées, peuvent être accessibles via
les panneaux latéraux. Ceux-ci peuvent être activés depuis le menu
« Affichage ». Ils peuvent tous être déplacés vers d’autres emplacements, à
l’intérieur ou à l’extérieur de la fenêtre de _wxMaxima_. Un autre volet
utile est celui qui permet de saisir des lettres grecques avec la souris.

![Illustration de différents volets latéraux](./SidePanes.png){
id=img_SidePanes }

Dans le volet latéral « table des matières », vous pouvez augmenter ou
diminuer le niveau d’un titre en cliquant simplement dessus avec le bouton
droit de la souris et en sélectionnant le niveau de titre supérieur ou
inférieur.

![Augmenter ou diminuer le niveau de titres dans le panneau latéral Table
des Matières](./Sidepane-TOC-convert-headings.png){
id=Sidepane-TOC-convert-headings }

### Sortie en MathML

Plusieurs traitements de texte et programmes similaires reconnaissent les
entrées [MathML](https://www.w3.org/Math/) et les insèrent automatiquement
sous forme d’équation 2D modifiable — ou, comme LibreOffice, disposent d’un
éditeur d’équations offrant une fonction « importer MathML depuis le
presse-papiers ». D’autres prennent en charge les mathématiques en
RTF. _WxMaxima_ propose donc plusieurs entrées dans le menu contextuel.

### Coller des formules LaTeX ou MathML

**Édition → Coller du LaTeX/MathML comme code Maxima** (aussi dans le menu contextuel) convertit une formule du presse-papiers en commande _Maxima_, par exemple une formule copiée depuis un article, une page web ou un éditeur d’équations. Le LaTeX peut être accompagné ou non de `$…$`, `\(…\)` ou `\[…\]`, de sorte que `\int_0^1 \frac{\sin x}{x}\,dx` devient `integrate(sin(x)/x,x,0,1)`. La commande est placée à l’endroit du curseur, ou dans une nouvelle cellule de code. Le MathML collé dans une cellule de code avec le **Coller** ordinaire est converti de la même façon, puisque personne ne veut du XML dans une cellule de code. Si du MathML copié avec **Copier en MathML** est recollé, le résultat est la commande d’origine : _wxMaxima_ l’ajoute au MathML sous forme d’annotation.

LaTeX and MathML describe what a formula looks like, not what it means, so
the conversion has to interpret it. Fractions, roots, powers, subscripts
(`x_1` becomes the name `x_1`, `a_{n+1}` the array element `a[n+1]`),
functions with or without parentheses (`\sin 2x`), `\frac{d}{dx}`, `f'(x)`,
integrals ending in `dx`, sums and products with limits, `\lim_{x\to 0}`,
`|x|` and matrices are understood. An `e` is Euler’s number, but an `i` is
only the imaginary unit when set upright (`\mathrm{i}`), as it more often is
an index. A product of a name and parentheses, like `x(y+1)`, is taken as a
product unless the name is `f`, `g`, `h`, `\phi`, `\psi`, `\zeta`, `\Gamma`
or longer than one letter. Anything without a single meaning, like `\pm`,
`\dots` or text, isn’t guessed at: _wxMaxima_ says what it couldn’t convert
instead. Check the command before evaluating it.

### Using Maxima from TeXstudio

For writing in LaTeX, Michel Gosse has written [macros for the TeXstudio
editor](https://maxima-french-doc.fr/wp-content/uploads/2026/12/doc-macros-maxima-v2-en.pdf)
that let _Maxima_ do the calculations without leaving the `.tex` file:
select a _Maxima_ command and it is replaced by, or followed by, its result
as LaTeX; select a plot command and it becomes a PNG image with the matching
`\includegraphics`; select a LaTeX formula and it is calculated. Formulas
are read by a port of the converter described in the previous section. The
macros need TeXstudio and an installed _Maxima_, but not _wxMaxima_.

### Support Markdown

_WxMaxima_ offre un ensemble de conventions
[Markdown](https://fr.wikipedia.org/wiki/Markdown) standard qui n’entrent
pas en conflit avec la notation mathématique. L’un de ces éléments est les
listes à puces.

```text
Texte ordinaire  
 * Un élément, niveau d’indentation 1  
 * Un autre élément au niveau d’indentation 1  
   * Un élément au deuxième niveau d’indentation  
   * Un deuxième élément au deuxième niveau d’indentation  
 * Un troisième élément au premier niveau d’indentation  
Texte ordinaire
```

_WxMaxima_ reconnaîtra le texte commençant par des caractères `>` comme des citations en bloc :

```text
Texte ordinaire  
> citation citation citation citation  
> citation citation citation citation  
> citation citation citation citation  
Texte ordinaire
```

La sortie TeX et HTML de _WxMaxima_ reconnaîtra également `=>` et le remplacera par le signe Unicode correspondant :

```text
cogito ⇒ somme.
```

Les autres symboles que l’exportation HTML et TeX reconnaîtra sont `<=` et `>=` pour les comparaisons, une double flèche à double pointe (`<=>`), des flèches à une seule pointe (`<->`, `->` et `<-`) et `+/-` comme signe correspondant. Pour la sortie TeX, `<<` et `>>` sont également reconnus.

### Liens dans les cellules de texte

Une adresse web dans une cellule de texte qui commence par `http://`, `https://` ou `mailto:` est affichée comme un lien. Comme un clic dans une cellule de texte y place le curseur, on suit un lien par <kbd>CTRL</kbd>+clic (<kbd>CMD</kbd>+clic sous macOS), ou par un clic droit puis « Ouvrir le lien » ; le survol indique où il mène. L’export HTML en fait un lien, l’export TeX un `\url{}`. Les liens sont toujours reconnus à partir du texte lui-même, donc rien à leur sujet n’est enregistré dans le fichier.

Les liens dans les commentaires d’une cellule de code (`/* ... */`)
fonctionnent de la même façon. Ailleurs dans le code, par exemple dans une
chaîne, une adresse est de la syntaxe Maxima et n’est pas un lien.

Il en va de même pour les adresses web dans la sortie de _Maxima_, par exemple dans une chaîne affichée par `print("See https://wxmaxima-developers.github.io/wxmaxima/")` : <kbd>CTRL</kbd>+clic sur l’adresse ou le choix de « Ouvrir le lien » dans son menu contextuel l’ouvre, tandis qu’un simple clic sélectionne toujours la sortie.

### Texte en gras, italique, souligné et barré

Le texte d’une cellule de texte, d’un titre ou d’un titre de section peut
être mis en gras, en italique, souligné ou barré. Sélectionnez le texte et
appuyez sur le bouton correspondant de la barre d’outils ; appuyer de
nouveau sur le bouton retire cette mise en forme de la sélection. Sans
sélection, le bouton active ou désactive la mise en forme pour ce qui sera
saisi ensuite. Les boutons se masquent par un clic droit sur la barre
d’outils et en décochant « Boutons de mise en forme du texte ». Les cellules
de code ne peuvent pas être mises en forme : leurs couleurs montrent déjà la
syntaxe du code.

Les boutons exposant et indice fonctionnent de la même façon : ils rendent
le texte plus petit et le relèvent au-dessus de la ligne ou l’abaissent en
dessous, comme dans E = mc² ou H₂O. Un caractère ne peut pas être les deux à
la fois : activer l’un désactive donc l’autre. Une ligne qui contient un
exposant, un indice ou un caractère plus haut que ceux que la police
contient habituellement, par exemple un émoji, reçoit autant d’espace
supplémentaire qu’il lui en faut.

The "Text color" button colors text the same way. Its arrow opens a menu of
colors, "Other color..." for any color, and "Automatic", which gives the
text the color of the cell's style back; the button itself then applies the
color chosen last. Text in "Automatic" follows the switch between light and
dark mode, while a chosen color stays as it is, so a dark color can be hard
to read on a dark background. Older versions of wxMaxima show colored text
in its normal color.

La mise en forme est enregistrée dans les fichiers `.wxmx`. Les anciennes
versions de _wxMaxima_ ouvrent un tel fichier sans la mise en forme mais
conservent tout le texte. Les fichiers `.wxm`, les exports et le
presse-papiers contiennent le texte sans sa mise en forme.

### Fichiers joints

**Cellule → Joindre un fichier...** joint un fichier de n’importe quel type -- un PDF, un tableur, des données de mesure -- à la feuille de travail, sous la forme d’une cellule à part après le curseur. Le fichier est enregistré dans le fichier `.wxmx`, il voyage donc avec la feuille de travail. Un double-clic sur la pièce jointe l’ouvre avec le programme que votre système utilise pour ce type de fichier ; un clic droit propose « Ouvrir la pièce jointe » et « Enregistrer la pièce jointe sous... ». Les fichiers qui pourraient être des programmes ou des scripts (`.exe`, `.sh`, `.js`, fichiers Office avec macros, images disque, fichiers sans extension, ...) ne sont pas ouverts, seulement enregistrés, car une feuille de travail peut provenir de n’importe qui. Sous Windows, un fichier ouvert ou enregistré depuis une feuille de travail téléchargée garde la marque indiquant qu’il provient d’Internet ; Office, par exemple, l’ouvre donc toujours en mode protégé. Le texte saisi dans la ligne sous la pièce jointe en est la légende.

Dropping a file onto the worksheet attaches it, too, at the place it was dropped. Worksheets (`.wxm`, `.wxmx`, `.mac`) dropped there are opened instead, and images (`.png`, `.jpg`, `.gif`, `.svg`, ...) become image cells. An animated GIF or animated PNG (APNG) becomes an animation. An animation plays all its frames at one speed, so an APNG frame that is meant to show longer than the others is repeated. Holding <kbd>Ctrl</kbd> (<kbd>Cmd</kbd> on macOS) while dropping attaches every file, those included; holding <kbd>Shift</kbd> inserts the file's name as text, which is also what dropping a `.txt` file does.

Faire glisser des fichiers avec le bouton droit de la souris affiche à la
place un menu lors du dépôt, qui demande s’il faut les joindre, insérer
leurs noms ou -- si ce sont tous des feuilles de travail ou toutes des
images -- les ouvrir ou les insérer comme images. Cela dépend du programme
depuis lequel les fichiers sont glissés et du système : l’Explorateur de
Windows glisse avec le bouton droit, mais sous macOS et Wayland ce sont les
touches ci-dessus qui permettent de choisir.

The sidebar _View → Sidebars → Attachments and Plots_ lists every file
attached to the worksheet, with its size, and below that thumbnails of all
its plots and images, folded-away ones included. Clicking an entry selects
it in the worksheet and scrolls there, unfolding its section if it was
folded. Double-clicking an attached file opens it; double-clicking a
thumbnail shows the plot enlarged. Right-clicking an entry offers "Open
Attachment" and "Save Attachment As..." for a file, "Copy", "Save Image...",
"Show Enlarged" (and "Copy Animation" for an animation) for a plot, and for
both "Copy File Name" if the file name is known, "Copy File Path" if the
full path of an image's file is known and the worksheet is set to save it,
and "Copy position (UUID)". A section without entries is hidden. The sidebar
only does any work while it is open.

Les anciennes versions de _wxMaxima_ (26.12 et antérieures) ouvrent une
telle feuille de travail et affichent à la place de la pièce jointe une
cellule de texte qui nomme le fichier et indique qu’il ne peut pas y être
ouvert. Si une telle version enregistre la feuille de travail, le fichier
est perdu et seul ce texte reste ; pour avertir de cela, elles indiquent à
l’ouverture que la feuille de travail « a été enregistrée avec une version
plus récente de wxMaxima ». Les fichiers `.wxm` et `.mac` ne peuvent pas du
tout contenir le fichier : ils reçoivent le même texte, sous forme de
commentaire. L’export HTML contient le fichier sous forme de lien qui le
télécharge ; les autres exports se contentent de le nommer.

### Raccourcis clavier

La plupart des raccourcis clavier peuvent être trouvés dans le texte des
menus associés. Comme ils sont effectivement tirés du texte des menus, ils
peuvent ainsi être personnalisés par les traductions de _wxMaxima_ pour
correspondre aux besoins des utilisateurs des claviers locaux, nous ne les
documentons pas ici. Cependant, quelques raccourcis clavier ou alias de
raccourcis ne sont pas documentés dans les menus :

- <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>DELETE</kbd> supprime complètement
  une cellule.
- <kbd>CTRL</kbd>+<kbd>TAB</kbd> or
  <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>TAB</kbd> déclenche le mécanisme de
  saisie automatique.
- <kbd>SHIFT</kbd>+<kbd>SPACE</kbd> insère un espace insécable.

Any menu entry can be given a keyboard shortcut of your own, or have its shortcut taken away, in the "Keyboard shortcuts" tab of the configuration dialog (Edit -> Configure): double-click the entry and press the keys. A shortcut has to contain <kbd>Ctrl</kbd> or <kbd>Alt</kbd> or be a function key. Your shortcut wins over one another menu entry had by default, which then loses it, and the menus show it.

### Explorer la sortie au clavier

La sortie d’une cellule peut être sélectionnée et explorée partie par
partie, sans souris :

- <kbd>BAS</kbd> à la fin de la saisie d’une cellule sélectionne le premier
  résultat de sa sortie. D’autres appuis sur <kbd>BAS</kbd> et
  <kbd>HAUT</kbd> parcourent les résultats ; après le dernier, le curseur
  quitte la cellule. Si vous préférez que <kbd>BAS</kbd> saute la sortie,
  activez « Les touches Haut/Bas passent par dessus la sortie » dans
  l’onglet Feuille de travail de la boîte de dialogue de configuration.
- <kbd>ENTRÉE</kbd> entre dans l’expression sélectionnée et sélectionne sa
  première partie : l’expression sans son étiquette, le numérateur d’une
  fraction, le nom d’une fonction, le premier élément d’une matrice, ... Si
  la sélection n’a pas de parties, <kbd>ENTRÉE</kbd> ouvre une nouvelle
  cellule de saisie qui la contient, comme il l’a toujours fait.
- <kbd>ÉCHAP</kbd> sélectionne ce dont la sélection fait partie. À partir
  d’un résultat entier, il revient dans la saisie de la cellule.
- <kbd>GAUCHE</kbd> et <kbd>DROITE</kbd> sélectionnent la partie précédente
  ou suivante du même niveau. Dans une matrice, les quatre touches fléchées
  passent d’un élément à l’autre.
- <kbd>MAJ</kbd>+<kbd>GAUCHE</kbd> et <kbd>MAJ</kbd>+<kbd>DROITE</kbd>
  agrandissent ou réduisent la sélection sur les parties voisines ; dans une
  matrice, <kbd>MAJ</kbd> et n’importe quelle touche fléchée étendent
  l’élément sélectionné en un bloc d’éléments.
- La touche de menu contextuel ou <kbd>MAJ</kbd>+<kbd>F10</kbd> ouvre le
  menu du clic droit pour la sélection, qui peut ainsi être copiée dans
  n’importe quel format.

### TeX brut dans l’exportation TeX

Si une cellule de texte commence par `TeX:`, l'export TeX inclut le texte
littéral qui suit le marqueur `TeX:`. Cette fonctionnalité permet d'insérer
du code TeX directement dans le classeur _wxMaxima_.

### Export Typst

[Typst](https://typst.app) est un système de composition dont la syntaxe des
formules ressemble à celle de LaTeX, mais en plus courte. **Fichier →
Exporter** peut écrire une feuille de travail sous forme de fichier Typst
(`.typ`), et **Édition → Copier en Typst** (aussi dans le menu contextuel)
copie la sélection : une partie d’une sortie devient une formule entre `$ …
$`, des cellules entières deviennent ce que l’export en fait. Le document
exporté définit deux petites fonctions, `wxinput` et `wxoutput`, qui placent
les invites et les étiquettes à côté de la saisie et de la sortie ; les
modifier change l’aspect de chaque cellule. Les graphiques et les images
sont écrits dans un dossier portant le nom du document, suivi de `_img` ;
une animation affiche sa première image.

Typst lit un nom de plusieurs lettres comme une seule variable ; les noms
comme `abc` sont donc exportés sous forme de chaînes (`"abc"`), que Typst
met en caractères droits, et les fonctions qu’il ne connaît pas sous la
forme `op("asinh")`.

## Formats de fichier

Le contenu développé lors d'une session _wxMaxima_ peut être enregistré pour
une utilisation ultérieure de trois manières différentes :

### .mac

Les fichiers `.mac` sont des fichiers texte ordinaires contenant des
commandes _Maxima_. Ils peuvent être lus à l’aide des commandes `batch()` ou
`load()` de _Maxima_, ou via l’entrée de menu Fichier/Charger un fichier de
commandes de _wxMaxima_.

Un exemple est présenté ci-dessous. `Quadratic.mac` définit une fonction,
puis génère un tracé avec `wxdraw2d()`. Ensuite, le contenu du fichier
`Quadratic.mac` est affiché et la fonction nouvellement définie `f()` est
évaluée.

![Chargement d'un fichier avec `batch()`](./BatchImage.png){
id=img_BatchImage }

Attention : Bien que le fichier `Quadratic.mac` ait l'extension habituelle
de _Maxima_ (`.mac`), il ne peut être lu que par _wxMaxima_, car la commande
`wxdraw2d()` est une extension de wxMaxima à _Maxima_. _Maxima_ en ligne de
commande ignorera la commande inconnue `wxdraw2d()` et l'affichera à
l'identique en sortie.

Vous pouvez utiliser des fichiers `.mac` pour écrire votre propre
bibliothèque de macros. Mais comme ils ne contiennent pas suffisamment
d’informations structurelles, ils ne peuvent pas être relus comme une
session _wxMaxima_.

### .wxm

Les fichiers `.wxm` contiennent la feuille de travail, à l’exception de la sortie de _Maxima_. Sur les versions de Maxima supérieures à 5.38, ils peuvent être lus à l’aide de la fonction `load()` de _Maxima_, tout comme les fichiers `.mac`. Enfin — pour l’essentiel. Les questions (comme `asksign(x)`) posent problème, car la réponse est écrite dans le fichier `.wxm` (afin qu’elle puisse être suggérée après le chargement), mais _Maxima_ ne peut pas l’évaluer.  
Vous pouvez empêcher _Maxima_ de poser des questions en utilisant `assume()` pour déclarer certaines propriétés que _Maxima_ souhaite connaître.

Avec ce format en texte brut, il est parfois inévitable que les feuilles de
calcul utilisant de nouvelles fonctionnalités ne soient pas rétrocompatibles
avec les anciennes versions de _wxMaxima_.

#### Format de fichier des fichiers wxm

Il s'agit simplement d'un fichier texte brut (vous pouvez l'ouvrir avec un
éditeur de texte), contenant le contenu des cellules sous forme de
commentaires spéciaux Maxima.

Cela commence par le commentaire suivant :

```maxima
/* [Fichier de commandes wxMaxima version 1] [ NE PAS MODIFIER À LA MAIN ! ]*/  
/* [ Créé avec wxMaxima version 24.02.2_DevelopmentSnapshot ] */
```

Puis les cellules suivent, encodées sous forme de commentaires Maxima, par
exemple une cellule de section :

```maxima
/* [wxMaxima : début de section ]  
Titre de la section  
   [wxMaxima : fin de section   ] */
```

ou (dans une cellule Math, l'entrée n'est bien sûr *pas* mise en commentaire
(la sortie n'est pas enregistrée dans un fichier `wxm`)) :

```maxima
/* [wxMaxima: début de l'entrée ] */
f(x):=x^2+1$
f(2);
/* [wxMaxima: fin de l'entrée   ] */
```

Les images sont [encodées en Base64](https://en.wikipedia.org/wiki/Base64)
avec l'indication du type de l'image sur la première ligne):

```maxima
/* [wxMaxima : début d’image ]  
jpg  
[séquence de caractères d’apparence très chaotique]  
   [wxMaxima : fin d’image   ] */
```

Une saut de page est simplement une ligne contenant :

```maxima
/* [wxMaxima: saut de page    ] */
```

Et les cellules repliées sont marquées par :

```maxima
/* [wxMaxima : début de pliage    ] */  
...  
/* [wxMaxima : fin de pliage   ] */
```

### .wxmx

Ce format de fichier basé sur le XML enregistre la feuille de travail
complète, y compris des éléments comme le facteur de zoom et la liste de
suivi du notebook. C'est le format de fichier recommandé.

#### Format de fichier des fichiers wxmx

Un fichier `wxmx` semble être un format binaire, mais on peut le gérer avec
des outils inclus dans votre système d'exploitation. Il s'agit d'un fichier
zip, que l'on peut décompresser avec `unzip` (peut-être faut-il le renommer
au préalable pour qu'il soit reconnu par le programme de décompression de
votre OS). Nous n'utilisons pas la fonction de compression, seulement la
possibilité de regrouper plusieurs fichiers en un seul — les images sont
déjà compressées et le reste est du texte simple (probablement bien plus
petit que les images volumineuses qu'il contient).

Il contient les fichiers suivants :

- `mimetype` : ce fichier contient le type MIME des fichiers wxMaxima :
  `text/x-wxmathml`
- `format.txt` : une brève description de wxMaxima et du format de fichier
  wxmx
- Images (par ex. png, jpeg) : graphiques intégrés produits lors de la
  session wxMaxima et images incluses.
- `attachments/` : fichiers joints à la feuille de travail (voir « Fichiers
  joints »), chacun dans son propre dossier, sous son nom d’origine.
- `content.xml` : un document XML contenant les différentes cellules de
  votre document au format XML.

Donc, si quelque chose ne va pas, vous pouvez décompresser un document
wxMaxima (peut-être en le renommant au préalable en `.zip`), éventuellement
modifier le fichier `content.xml` avec un éditeur de texte ou remplacer une
image corrompue, recompresser les fichiers, probablement renommer le `.zip`
en `.wxmx` — et vous obtiendrez un autre fichier `wxmx` modifié.

## Worksheets in version control

A `.wxmx` file is a zip archive, so version control systems like git only
see that it has changed, not what. _wxMaxima_ can show what changed in two
ways:

- **As text.** `wxmaxima --print-wxm sheet.wxmx` prints the worksheet as the
  text of a `.wxm` file: the contents of all cells, without _Maxima_'s
  output, the text formatting and attached files. `wxmaxima --textdiff
  old.wxmx new.wxmx` prints the differences between two worksheets as a
  unified diff. Neither opens a window or starts _Maxima_, so both also work
  over ssh or in a script.
- **Side by side.** `wxmxdiff old.wxmx new.wxmx`, or `wxmaxima --diff
  old.wxmx new.wxmx`, opens the diff viewer.

Those who prefer to keep the text in the repository instead can convert in
both directions: `wxmaxima --export=sheet.wxm sheet.wxmx` writes the `.wxm`
file, and `wxmaxima --export=sheet.wxmx sheet.wxm` turns a `.wxm` file back
into a `.wxmx` file, again without a window or _Maxima_. That `.wxmx` file
has no output until it is evaluated.

On Windows, use `wxmaxima-cli`, which is installed next to `wxmaxima.exe`,
for `--print-wxm` and `--textdiff`: a version control system doesn't
reliably receive what the graphical `wxmaxima.exe` prints. Give its full
path if _wxMaxima_'s folder isn't in your `PATH`.

### git

For security reasons, git never runs a program just because a repository
names one, so every user tells git once how to turn a `.wxmx` file into
text:

```
git config --global diff.wxmx.textconv "wxmaxima --print-wxm"
```

The repository then says which files that applies to, in its
`.gitattributes` file, which is committed along with the worksheets:

```
*.wxmx -text -merge diff=wxmx
```

From then on `git diff`, `git show` and `git log -p` show the cells of a
changed worksheet as text. A user who hasn't run the `git config` line still
sees "Binary files differ", as before. Such a diff is for reading only: it
can't be applied to a `.wxmx` file with `git apply`, and git can't merge two
changed `.wxmx` files, which is what `-merge` tells it.

To compare worksheets side by side instead:

```
git config --global difftool.wxmxdiff.cmd 'wxmxdiff "$LOCAL" "$REMOTE"'
git difftool -t wxmxdiff -- '*.wxmx'
```

### Mercurial

Mercurial's `extdiff` extension, which comes with it, can run both. Add to
your `~/.hgrc`:

```
[extensions]
extdiff =

[extdiff]
cmd.wxmxdiff = wxmxdiff
cmd.wxmtextdiff = wxmaxima
opts.wxmtextdiff = --textdiff
```

Then `hg wxmtextdiff --per-file` prints what changed in the worksheets as
text, and `hg wxmxdiff --per-file` shows them side by side. `--per-file` is
needed when more than one file has changed: without it, `extdiff` hands the
program two folders instead of two files.

### TortoiseSVN and TortoiseGit

On Windows, Help > Use as TortoiseSVN/Git diff tool makes _wxMaxima_ the program TortoiseSVN and TortoiseGit use for comparing `.wxmx` files.

## Options pour la configuration

Pour certaines variables courantes liées à la configuration, _wxMaxima_
propose deux méthodes de configuration :

- La boîte de dialogue de configuration ci-dessous vous permet de modifier
  leurs valeurs par défaut pour la session en cours et les suivantes.
- De plus, les valeurs de la plupart des variables de configuration peuvent
  être modifiées uniquement pour la session en cours en remplaçant leurs
  valeurs depuis la feuille de calcul, comme illustré ci-dessous.

![configuration 1 de wxMaxima](./wxMaxima_configuration_001.png){
id=img_wxMaxima_configuration_001 }

### Montrer les étiquettes

L’option **Montrer les étiquettes** de **Édition → Configurer → Feuille de
travail** contrôle les étiquettes affichées à côté des lignes d’entrée et de
sortie. Les étiquettes automatiques de Maxima ressemblent à `(%i1)` et
`(%o1)`. Si une commande commence par un nom descriptif suivi de `:`, par
exemple `expr: a*x^2+b*x+c;`, wxMaxima peut afficher ce nom comme étiquette
définie par l’utilisateur à la place.

Les choix disponibles sont :

- **Étiquettes automatiques (%i1, %o1,...) :** affiche toujours les
  étiquettes automatiques de Maxima.
- **Étiquettes définies par l’utilisateur, si disponibles :** affiche un nom
  descriptif lorsque l’entrée en fournit un, et une étiquette automatique
  sinon.
- **Seulement les étiquettes définies par l’utilisateur :** affiche des
  étiquettes dérivées des noms des variables d’entrée, et non des étiquettes
  automatiques.
- **Jamais :** masque les étiquettes d’entrée et de sortie.

Pour rétablir les invites standard de la feuille de travail Maxima après
avoir utilisé des étiquettes définies par l’utilisateur, sélectionnez
**Étiquettes automatiques (%i1, %o1,...)**.

### Fréquence d’images par défaut des animations

La fréquence des images utilisée pour les nouvelles animations est stockée
dans la variable `wxanimate_framerate`. La valeur initiale de cette variable
dans un nouveau notebook peut être modifiée via la boîte de dialogue de
configuration.

### Taille par défaut pour les graphiques pour les nouvelles sessions _Maxima_

Après le prochain démarrage, les graphiques intégrés dans la feuille de
travail seront créés avec cette taille si la valeur de `wxplot_size` n’est
pas modifiée par _Maxima_.

Pour définir la taille d’un seul graphique, on peut utiliser la notation
suivante, qui attribue une valeur à une variable pour une seule commande
uniquement :

```maxima
wxdraw2d(
   explicit(
       x^2,
       x,-5,5
   )
), wxplot_size=[480,480]$
```

### Correspondance des parenthèses dans les contrôles de texte

Cette option active deux fonctionnalités :

- Si une parenthèse ouvrante, un crochet ouvrant ou un guillemet double est
  saisi, _wxMaxima_ insère automatiquement le caractère de fermeture
  correspondant.
- Dans une cellule de code, un commentaire ouvert par `/*` est fermé par un
  `*/` inséré. Saisir `*/` devant lui déplace le curseur au-delà au lieu
  d’en ajouter un.
- Si du texte est sélectionné lorsque l’une de ces touches est enfoncée, le
  texte sélectionné est placé entre les signes correspondants appariés.

### Ne pas enregistrer automatiquement la feuille de travail

Si cette option est activée, le fichier du notebook ne sera écrasé que sur
demande de l'utilisateur. En cas de plantage, de coupure de courant ou autre
incident, une copie de sauvegarde récente reste cependant disponible dans le
dossier temporaire.

Si cette option n’est pas activée, _wxMaxima_ se comporte davantage comme
une application moderne pour téléphone portable :

- Les fichiers sont sauvegardés automatiquement lorsque l'on quitte le
  programme
- Et le fichier sera automatiquement sauvegardé toutes les 3 minutes.

### Organiser la barre d’outils

La barre d’outils est composée de sections, comme les boutons « Ouvrir » et
« Enregistrer », les boutons d’évaluation ou la liste déroulante qui définit
le type d’une cellule. L’onglet « Barre d’outils » de la boîte de dialogue
de configuration les liste dans l’ordre où la barre d’outils les affiche :
faites glisser une section vers un autre endroit, ou sélectionnez-la et
appuyez sur « Haut » ou « Bas », pour la déplacer, et décochez-la pour la
masquer. L’espace flexible repousse toutes les sections qui le suivent vers
le bord droit de la fenêtre. « Ordre par défaut » rétablit la disposition
d’origine. Les sections peuvent aussi être affichées ou masquées par un clic
droit sur la barre d’outils.

### Paramètres de page et vue de page

L’onglet « Paramètres de page » de la boîte de dialogue de configuration
définit le papier sur lequel la feuille de travail est imprimée et exportée
en PDF : sa taille et son orientation, les marges (en millimètres) et
l’échelle d’impression, qui agrandit ou réduit tout ce qui est sur
papier. Son onglet « Par défaut » est ce avec quoi chaque document est
imprimé ; son onglet « Ce document », que **Édition → Paramètres de
page...** ouvre directement, peut donner au document courant ses propres
paramètres. Ceux-ci sont enregistrés dans le fichier `.wxmx` du document, de
sorte que le document est imprimé sur le même papier où qu’il soit ouvert
(un fichier `.wxm` ne les conserve pas).

**Vue → Vue de page** montre la feuille de travail telle qu’elle sera imprimée : elle devient aussi large que la partie imprimable de la page, de sorte que les lignes se coupent là où elles se couperont sur le papier, une matrice trop grande pour la page est réduite ou divisée comme elle le sera à l’impression, les images prennent la taille qu’elles auront sur le papier, et une ligne en pointillés marque la fin de chaque page. La vue de page peut être activée et désactivée à tout moment ; elle reste activée pour la prochaine fenêtre ouverte.

### Où est enregistrée la configuration ?

Si vous utilisez Unix/Linux, les informations de configuration seront enregistrées dans un fichier `.wxMaxima` dans votre répertoire personnel (si vous utilisez wxWidgets < 3.1.1), ou `.config/wxMaxima.conf` (norme XDG) si wxWidgets >= 3.1.1 est utilisé. Vous pouvez obtenir la version de wxWidgets à partir de la commande `wxbuild_info();` ou en utilisant l’option de menu Aide->À propos. [wxWidgets](https://www.wxwidgets.org/) est la bibliothèque d’interface graphique multiplateforme sur laquelle repose _wxMaxima_ (d’où le `wx` dans son nom).  
(Comme le nom du fichier commence par un point, `.wxMaxima` ou `.config` sera masqué).

Si vous utilisez Windows, la configuration est stockée dans le
registre. Vous trouverez les entrées pour _wxMaxima_ à l'emplacement suivant
du registre : `HKEY_CURRENT_USER\Software\wxMaxima`

______________________________________________________________________

# Extensions pour _Maxima_

_WxMaxima_ est principalement une interface utilisateur graphique pour
_Maxima_. À ce titre, son objectif principal est de transmettre des
commandes à _Maxima_ et de rapporter les résultats de l’exécution de ces
commandes. Dans certains cas, toutefois, _wxMaxima_ ajoute des
fonctionnalités à _Maxima_. La capacité de _WxMaxima_ à générer des rapports
en exportant le contenu d’un classeur vers des fichiers HTML et LaTeX a déjà
été mentionnée. Cette section examine certaines façons dont _wxMaxima_
améliore l’inclusion de graphiques dans une session.

## Variables en indice

<div id="wxsubscripts"></div>

`wxsubscripts` définit si (et comment) _wxMaxima appliquera automatiquement
des indices aux noms de variables :

Si sa valeur est `false`, cette fonctionnalité est désactivée : wxMaxima ne
transformera pas automatiquement en indices les parties des noms de
variables suivant un tiret bas.

Si elle est définie sur `'all`, tout ce qui suit un tiret bas sera converti
en indice.

Si elle est définie sur `true`, les noms de variables au format `x_y`
s'affichent avec un indice uniquement si

- Soit `x` soit `y` est une lettre unique ou
- `y` est un entier (peut inclure plus d'un caractère).

![Comment les variables sont automatiquement mises en indices en utilisant
wxsubscripts](./wxsubscripts.png){ id=img_wxsubscripts }

<div id="wxdeclare_subscripted"></div>

Une variable que les règles ci-dessus ne couvrent pas peut tout de même être
déclarée « à mettre en indice » à l’aide de la commande
`wxdeclare_subscripted(nom_de_variable);` ou
`wxdeclare_subscripted([nom_de_variable1,nom_de_variable2,...]);`. La
déclaration d’une variable comme étant mise en indice peut être annulée à
l’aide de la commande suivante :
`wxdeclare_subscripted(nom_de_variable,false);`, qui empêche aussi qu’une
variable que les règles ci-dessus couvrent soit mise en indice.

<div id="wxdeclare_subscript"></div>

`wxdeclare_subscript(extrait_de_texte);` ou
`wxdeclare_subscript([extrait1,extrait2,...]);` déclare à la place un
extrait de texte : toute variable dont le nom se termine par un tiret bas
suivi de cet extrait est mise en indice, quelle que soit la longueur des
deux parties.

Vous pouvez utiliser le menu "Affichage->Mise en indice automatique" pour définir ces valeurs.

## ## Message utilisateur dans la barre d'état

<div id="wxstatusbar"></div>

Les commandes persistantes peuvent fournir un retour d’information à
l’utilisateur dans la barre d’état. Ce retour d’information est remplacé par
tout nouveau message placé à cet endroit (ce qui permet de l’utiliser comme
indicateur de progression) et est supprimé dès que la commande actuellement
envoyée à _Maxima_ est terminée. Il est possible d’utiliser `wxstatusbar()`
en toute sécurité, même dans des bibliothèques qui pourraient être utilisées
avec _Maxima_ seul (par opposition à _wxMaxima_) : si _wxMaxima_ n’est pas
présent, la commande `wxstatusbar()` restera simplement non évaluée.

```maxima
for i:1 thru 10 do (
    /* Informe l'utilisateur de l'avancement. */
    wxstatusbar(concat("Pass ",i)),
    /* (sleep n) est une fonction Lisp, qui peut être utilisée */
    /* avec le caractère "?" avant. Cela retarde */
    /* l'exécution du programme (dans ce cas : pour 3 secondes) */
    ?sleep(3)
)$
```

## Exporter la feuille de travail depuis Maxima

<div id="wxworksheettohtml"></div>

La commande `wxworksheettohtml()` exporte la feuille de travail actuelle
vers un fichier HTML depuis une session _Maxima_ en cours d’exécution, ce
qui est pratique pour un export par script ou par lot. Comme
`wxstatusbar()`, elle peut être utilisée en toute sécurité dans du code qui
pourrait également s’exécuter dans _Maxima_ (console) seul : si _wxMaxima_
n’est pas présent, la commande est simplement laissée non évaluée.

```maxima
wxworksheettohtml("report.html")$
wxworksheettohtml("report.html", flavor="svg", wxmx=true)$
```

Un nom de fichier relatif est interprété par rapport au répertoire de
travail de _Maxima_. Les options de mot-clé facultatives sont :

| option   | valeurs                                          | signification                                        |
| -------- | ----------------------------------------------- | --------------------------------------------------- |
| `flavor` | `mathml` (par défaut), `mathjax`, `svg`, `bitmap` | manière dont les équations sont rendues dans la page exportée |
| `wxmx`   | `false` (par défaut), `true`                     | intégrer une copie téléchargeable `.wxmx` de la session |

The images and the `.wxmx` copy are written into a folder named after the
HTML file, with `_htmlimg` appended. If "Embed images into the .html file"
is checked in the Export tab of the configuration dialog, they are embedded
into the HTML file instead, so it can be mailed as a single file. Animations
are written as animated PNGs, which every current web browser plays.

Les valeurs de `flavor` correspondent aux formats d’équations proposés par
la boîte de dialogue graphique **Fichier → Exporter** : `mathml` produit une
page autonome qui ne nécessite aucune connexion Internet, `mathjax` ajoute
une solution de repli MathJax pour les navigateurs ne prenant toujours pas
en charge MathML, et `svg`/`bitmap` convertissent chaque équation en image.

<div id="wxworksheettotex"></div>

La commande complémentaire `wxworksheettotex()` exporte de la même manière
vers un fichier LaTeX (`.tex`) :

```maxima
wxworksheettotex("report.tex")$
wxworksheettotex("report.tex", documentclass="report", documentclassoptions="12pt,a4paper")$
```

| option                 | signification                                                        |
| ---------------------- | -------------------------------------------------------------------- |
| `documentclass`        | remplace la classe LaTeX `\documentclass` (par exemple `"article"`, `"report"`) |
| `documentclassoptions` | remplace ses options (par exemple `"12pt,a4paper"`)                  |

<div id="wxworksheettopdf"></div>

`wxworksheettopdf()` exporte la feuille de travail dans un fichier PDF,
comme le fait **Fichier → Exporter** lorsqu’un fichier `.pdf` est choisi :

```maxima
wxworksheettopdf("report.pdf")$
wxworksheettopdf("report.pdf", language="de", paper="letter", landscape=true)$
```

| option      | signification                                                                                  |
| ----------- | ---------------------------------------------------------------------------------------- |
| `title`     | le titre du document affiché par les lecteurs PDF (par défaut : la cellule de titre de la feuille de travail, ou le nom du fichier) |
| `language`  | la langue du document, par exemple `"en"` or `"de-AT"` (par défaut : la langue des menus de _wxMaxima_) |
| `paper`     | `a4`, `a3`, `a5`, `letter` or `legal` (par défaut : le papier des paramètres de page)          |
| `landscape` | `false`, `true` (par défaut : l’orientation des paramètres de page)                          |

Le PDF ressemble à une impression, sur le papier, avec les marges et
l’échelle d’impression, des paramètres de page du document (voir «
Paramètres de page et vue de page »). Contrairement à une impression vers
une imprimante PDF, il conserve le texte sous forme de texte, dans les
polices de la feuille de travail, qui sont toutes incorporées au fichier ;
les caractères qui manquent aux polices de la feuille de travail, lettres
grecques et symboles mathématiques par exemple, sont pris dans une autre
police installée qui les contient. Le PDF est aussi *balisé* : les lecteurs
d’écran et autres technologies d’assistance peuvent distinguer les titres,
le texte, le code et les formules et les lire dans le bon ordre. Chaque
formule porte la notation linéaire de _Maxima_ comme description parlée et
son MathML, que les lecteurs d’écran qui comprennent le MathML présentent
comme une formule, et chaque graphique la commande qui l’a créé. Les
lecteurs d’écran ont besoin de connaître la langue du document pour le
prononcer, ce à quoi sert l’option `language`.

<div id="wxoutputtofile"></div>

`wxoutputtofile()` writes the output of the cell it runs in into a file, as
**Edit → Save Selection to Image** does with a selection. It is how to make
a picture of a formula or a plot from within the worksheet, for a paper or a
presentation, in a format _Maxima_ itself can't produce:

```maxima
integrate(1/(1+x^3), x);
wxoutputtofile("integral.svg")$
```

```maxima
wxdraw2d(explicit(sin(x), x, 0, 2*%pi))$
wxoutputtofile("sine.pdf")$
```

The file holds everything the cell has output before the command ran, labels
included: a result that ends in `$` isn't shown and so isn't written,
either. The file name's extension decides the format: `.png`, `.jpg`, `.bmp`
and `.xpm` are bitmaps, `.svg` and, on Windows, `.emf` are scalable vector
graphics, and `.pdf` is a PDF with a page as big as the output, whose fonts
are embedded. A relative file name is interpreted relative to _Maxima_'s
working directory, and a file that already exists is overwritten. The output
is drawn in the light colours whatever the worksheet looks like, as when
copying it. The optional `scale` option makes a bitmap or SVG bigger or
smaller:

```maxima
wxoutputtofile("integral.png", scale=3)$
```

Without it, bitmaps get the bitmap scale set in the Export tab of the
configuration dialog.

`showlabels=false` leaves out the labels such as `(%o1)`, so that the file
shows only the results, each still starting a line of its own:

```maxima
wxoutputtofile("integral.svg", showlabels=false)$
```

`width` gives the width in pixels instead of a scale, which is easier when a
web page or a document has room for a picture of a particular size. The
height follows from the output. A bitmap is laid out for the size and then
resampled by the last few pixels, so that it is exactly that wide; an SVG
declares that width (at 96 pixels per inch, as web browsers count them) and
stays scalable. EMF and PDF files ignore `width` and `scale`: a PDF is as
big as the output on paper.

```maxima
wxoutputtofile("integral.png", width=800)$
```

The other formats the **Copy as** entries of the right-click menu offer can
be written, too, as what that entry would copy:

- `.tex`: LaTeX, each result an equation of its own between `\[` and `\]`,
  ready for `\input{}`;
- `.typ`: Typst;
- `.txt`: plain text, as _Maxima_ would read it back;
- `.m`: Octave or Matlab code;
- `.csv`: the values of a matrix, for a spreadsheet. The output has to
  contain exactly one matrix, and its labels don't go into the file;
- `.mml`: MathML;
- `.rtf`: RTF, which word processors open with the maths as equations;
- `.html` or `.htm`: a web page that contains its pictures, so it works on
  its own;
- `.gif`: an animated GIF of an animation, made for example with
  `with_slider_draw()`. The output has to contain exactly one animation.

Text files are written as UTF-8.

```maxima
matrix([1,2],[3,4]);
wxoutputtofile("matrix.csv")$
```

## Graphiques

La création de courbes (qui repose fondamentalement sur des éléments
graphiques) est un domaine où une interface utilisateur graphique devra
apporter certaines extensions au programme d'origine.

### Intégrer un graphique dans le notebook

<div id="wxplot2d"></div>
<div id="wxplot3d"></div>
<div id="wximplicit_plot"></div>
<div id="wxcontour_plot"></div>

Normalement, _Maxima_ demande au programme externe _Gnuplot_ d’ouvrir une
fenêtre distincte pour chaque diagramme qu’il crée. Comme il est souvent
pratique d’intégrer les graphiques directement dans la feuille de travail,
_wxMaxima_ fournit son propre jeu de fonctions de tracé, qui ne diffèrent
des fonctions _Maxima_ correspondantes que par leur nom : elles sont toutes
préfixées par « wx ».

Les fonctions graphiques suivantes ont leurs équivalents préfixés par « wx »
:

| fonction de tracé de wxMaxima |fonction de tracé de Maxima                                                                          |
| ------------------------ | ----------------------------------------------------------------------------------------------- |
| `wxplot2d()`             | [plot2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#plot2d)               |
| `wxplot3d()`             | [plot3d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#plot3d)               |
| `wxdraw2d()`             | [draw2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw2d)               |
| `wxdraw3d()`             | [draw2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw3d)               |
| `wxdraw()`               | [draw](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw)                   |
| `wximplicit_plot()`      | [implicit_plot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#implicit_plot) |
| `wxhistogram()`          | [histogram](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#histogram)         |
| `wxscatterplot()`        | [scatterplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#scatterplot)     |
| `wxbarsplot()`           | [barsplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#barsplot)           |
| `wxpiechart()`           | [piechart](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#piechart)           |
| `wxboxplot()`            | [boxplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#boxplot)             |

Si un fichier `.wxm` est lu par _Maxima_ (en mode console), ces fonctions
sont ignorées (et affichées à l'identique en sortie, comme toute autre
fonction inconnue dans _Maxima_).

Si vous rencontrez des problèmes avec l'une de ces fonctions, veuillez
vérifier si le problème existe également pour la fonction Maxima
correspondante (par exemple, si vous obtenez une erreur avec `wxplot2d()`,
testez le même graphique avec la commande Maxima `plot2d()` (qui ouvre le
graphique dans une fenêtre séparée)). Si le problème persiste, il s'agit
probablement d'un problème de Maxima qui devrait être signalé dans le [suivi
des bogues de Maxima](https://sourceforge.net/p/maxima/bugs/). Ou peut-être
un problème de Gnuplot.

### Agrandir ou diminuer les graphiques intégrés

<div id="wxplot_size"></div>

Comme indiqué précédemment, la boîte de dialogue de configuration permet de
modifier la taille par défaut des graphiques créés, en définissant la valeur
initiale de `wxplot_size`. Les routines graphiques de _wxMaxima_ tiennent
compte de cette variable, qui spécifie la taille d'un graphique en
pixels. Il est toujours possible d'interroger ou de définir cette variable
pour ajuster la taille des graphiques suivants :

```maxima
wxplot_size:[1200,800]$
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
)$
```

Si la dimension d'un seul graphique doit être modifiée, _Maxima_ offre une
méthode standard pour changer l'attribut de taille uniquement pour la
cellule actuelle. Dans ce cas, la spécification `wxplot_size = [valeur1,
valeur2]` est ajoutée à la commande `wxdraw2d()`, sans faire partie
intégrante de cette commande.

```maxima
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
),wxplot_size=[1600,800]$
```

Le réglage de la taille des graphiques intégrés avec `wxplot_size`
fonctionne pour les graphiques en ligne utilisant par exemple les commandes
`wxplot`, `wxdraw`, `wxcontour_plot` et `wximplicit_plot`, ainsi que pour
les animations intégrées avec les commandes `with_slider_draw` et
`wxanimate`.

<div id="wxplot_scale"></div>

`wxplot_size` indique à _Gnuplot_ combien de pixels dessiner. Si un
graphique est plus large que la fenêtre, _wxMaxima_ le réduit jusqu’à ce
qu’il tienne. Si un graphique précis doit être affiché plus grand, même s’il
ne tient alors plus à l’écran, ou plus petit, la variable `wxplot_scale`
(par défaut : `1`) indique à _wxMaxima_ de l’afficher autant de fois plus
grand qu’il le serait autrement :

```maxima
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
),wxplot_scale=2$
```

Contrairement à un `wxplot_size` plus grand, qui rend le texte et les lignes
d’un graphique plus petits par rapport au graphique, `wxplot_scale` agrandit
tout, texte compris. Le facteur est enregistré dans la feuille de travail
avec le graphique, de sorte qu’il survit à l’enregistrement et à la
réouverture du fichier. Il est respecté par les mêmes commandes que
`wxplot_size`. Si _wxMaxima_ affiche les graphiques sous forme de graphiques
vectoriels (voir « Créer des graphiques redimensionnables » dans la boîte de
dialogue de configuration), ils restent nets à n’importe quelle échelle ; un
graphique bitmap devient flou s’il est très agrandi.

Un graphique qui doit être large mais pas haut, par exemple une forme
d’onde, se fait mieux avec `wxplot_size` : un `wxplot_size` plus large donne
plus de place aux données, à la même hauteur et avec un texte de même
taille. Comme un tel graphique serait normalement réduit pour tenir dans la
fenêtre, ce qui rend son texte minuscule à nouveau, `wxplot_scale='native`
indique à _wxMaxima_ de l’afficher exactement à la taille demandée par
`wxplot_size`, même si elle est plus large que la fenêtre :

```maxima
wxdraw2d(
    explicit(
        sin(10*x)*exp(-x/3),
        x,0,10
    )
),wxplot_size=[1600,300],wxplot_scale='native$
```

### Afficher un graphique en plein écran

Double-clicking a plot -- or any other image, or an animation -- opens it in
a window of its own that shows nothing but the plot, as large as the window
allows, without the worksheet, its sidebars or toolbars; right-clicking it
offers the same as "Show Enlarged". Resizing the window resizes the plot,
keeping its proportions. The buttons above the plot choose how it fills the
window: _Fit window_ (_F_) shows all of it, _Fit width_ (_W_) makes it as
wide as the window, to be scrolled up and down, and _Fit height_ (_H_) as
tall as the window, to be scrolled sideways -- which is what a plot much
wider than high, like a long time series, needs; there the mouse wheel
scrolls sideways, too. The status bar says how much the plot is
enlarged. Enlarging a plot cannot show more than was computed: a curve
consists of the points Maxima computed it at, which `nticks` and
`adapt_depth` (for surfaces `grid`, or `xu_grid` and `yv_grid` with `draw`)
decide, so a curve that looks jagged when enlarged needs to be plotted again
with a larger value; the status bar says so when the plot is enlarged
noticeably. _F11_ or a double-click into that window switch it to full
screen and back; _Escape_ leaves full screen, and pressed again closes the
window. If _wxMaxima_ shows plots as scalable vector graphics (see "Create
scalable plots" in the configuration dialog) the plot is drawn anew at every
size, so it stays sharp even at full screen; a bitmap plot is enlarged,
which gets blurry. The window shows a copy of the plot -- for an animation,
of the frame that was shown when it was opened --, so it is unaffected when
the plot is re-evaluated or deleted, and several such windows can be open at
once.

### Des graphiques de meilleur qualité

_Gnuplot_ ne semble pas fournir de méthode portable pour déterminer s’il
prend en charge la sortie bitmap de haute qualité offerte par la
bibliothèque Cairo. Sur les systèmes où _Gnuplot_ est compilé pour utiliser
cette bibliothèque, l’option pngCairo du menu de configuration (qui peut
être remplacée par la variable `wxplot_pngcairo`) active la prise en charge
de l’anticrénelage et de styles de ligne supplémentaires. Si
`wxplot_pngCairo` est activé alors que _Gnuplot_ ne prend pas cette
fonctionnalité en charge, cela provoquera des messages d’erreur au lieu de
graphiques.

### Ouvrir les graphiques intégrés dans les fenêtres interactives de _Gnuplot_

Si un graphique a été généré à l’aide des commandes de type `wxdraw`
(`wxplot2d` et `wxplot3d` ne sont pas prises en charge par cette
fonctionnalité) et que la taille du fichier du projet _Gnuplot_ sous-jacent
n’est pas excessivement élevée, _wxMaxima_ propose un menu contextuel
accessible par un clic droit permettant d’ouvrir le graphique dans une
fenêtre _Gnuplot_ interactive.

### Ouverture de la console de commandes de _Gnuplot_ dans les fenêtres `plot`

Sous MS Windows, il existe deux programmes Gnuplot : `gnuplot.exe` et
`wgnuplot.exe`. Vous pouvez configurer lequel utiliser via le menu de
configuration. `wgnuplot.exe` permet d'ouvrir une fenêtre de console où les
commandes _Gnuplot_ peuvent être saisies, ce que `gnuplot.exe` ne propose
pas. Malheureusement, `wgnuplot.exe` provoque un bref "décrochage" du focus
clavier à chaque génération d'un graphique.

### Intégrer des animations dans le notebook

Les diagrammes en 3D impliquent souvent que la lecture des données
quantitatives soit difficile. Une alternative intéressante consiste à
associer le 3ᵉ paramètre à la molette de la souris. La commande
`with_slider_draw` est une version de `wxdraw2d` qui génère plusieurs
graphiques et permet de basculer entre eux à l'aide d'un curseur situé en
haut de l'écran. _WxMaxima_ permet d'exporter cette animation au format GIF
animé.

Right-clicking an animation and choosing "Save Animation..." saves it either
as an animated PNG (APNG) or as an animated GIF, chosen by the file type in
the dialog. An animated PNG keeps every colour and partial transparency,
while a GIF is limited to 256 colours; every current web browser plays
both. A program that doesn't know animated PNGs shows the frame the
animation currently displays.

Les deux premiers arguments de `with_slider_draw` sont le nom du paramètre
qui varie entre les graphiques et une liste des valeurs prises par ce
paramètre. Les arguments suivants sont les arguments classiques de la
commande `wxdraw2d` :

```maxima
with_slider_draw(
    f,[1,2,3,4,5,6,7,10],
    title=concat("f=",f,"Hz"),
    explicit(
        sin(2*%pi*f*x),
        x,0,1
    ),grid=true
);
```

La même fonctionnalité pour les graphiques 3D est accessible avec
`with_slider_draw3d`, qui permet de faire tourner les graphiques 3D :

```maxima
wxanimate_autoplay:true;
wxanimate_framerate:20;
with_slider_draw3d(
    α,makelist(i,i,1,360,3),
    title=sconcat("α=",α),
    surface_hide=true,
    contour=both,
    view=[60,α],
    explicit(
        sin(x)*sin(y),
        x,-π,π,
        y,-π,π
    )
)$
```

Si c'est plutôt la forme générale du graphique qui importe, un léger
déplacement peut suffire pour rendre la visualisation 3D plus intuitive :

```maxima
wxanimate_autoplay:true;
wxanimate_framerate:20;
with_slider_draw3d(
    t,makelist(i,i,0,2*π,.05*π),
    title=sconcat("α=",α),
    surface_hide=true,
    contour=both,
    view=[60,30+5*sin(t)],
    explicit(
        sin(x)*y^2,
        x,-2*π,2*π,
        y,-2*π,2*π
    )
)$
```

`with_slider_draw` et `with_slider_draw3d` fabriquent chaque image à partir
d’une seule scène 2D ou 3D. `with_slider_draw_bare` transmet à la place les
arguments qui suivent la variable et ses valeurs à une commande `draw`
ordinaire. Chaque image peut donc se composer de plusieurs scènes `gr2d` et
`gr3d`, et les options globales de `draw` comme `columns` ou `dimensions`
peuvent aussi être utilisées :

```maxima
with_slider_draw_bare(
    f,[1,2,3,4,5],
    columns=2,
    gr2d(
        title=concat("f=",f),
        explicit(sin(f*x),x,0,2*π)
    ),
    gr3d(
        explicit(sin(f*x)*cos(y),x,0,2*π,y,0,2*π)
    )
);
```

Comme `with_slider_draw`, `with_slider_draw_bare` accepte
`file_name="name"`, qui enregistre l’animation sous le nom `name.gif` dans
le répertoire de travail de Maxima. Comme `draw` ne peut pas transformer une
image de plusieurs scènes en une seule image d’un gif, wxMaxima assemble ce
gif à partir des images qu’il affiche, et l’animation est toujours affichée
dans la feuille de travail. Le fichier gif n’est écrit que lorsque la
commande est évaluée dans wxMaxima.

<div id="with_slider"></div>
<div id="wxanimate"></div>

Pour ceux qui maîtrisent mieux la commande `plot` que `draw`, il existe un
second ensemble de fonctions :

- - `with_slider` et
- `wxanimate`.

<div id="wxanimate_framerate"></div>

Normalement, les animations sont lues ou exportées avec le taux de
rafraîchissement défini dans la configuration de _wxMaxima_. Pour régler la
vitesse de lecture d'une animation donnée, on peut utiliser la variable
`wxanimate_framerate` :

```maxima
wxanimate(a, 10,
    sin(a*x), [x,-5,5]), wxanimate_framerate=6$
```

Les fonctions d’animation utilisent la commande `makelist` de _Maxima_ et
partagent donc le même problème : la valeur de la variable du curseur n’est
substituée dans l’expression que si cette variable est directement visible
dans l’expression. Par conséquent, l’exemple suivant échouera :

```maxima
f:sin(a*x);
with_slider_draw(
    a,makelist(i/2,i,1,10),
    title=concat("a=",float(a)),
    grid=true,
    explicit(f,x,0,10)
)$
```

Si l’on demande explicitement à _Maxima_ de substituer la valeur du curseur,
le tracé fonctionne correctement :

```maxima
f:sin(a*x);
with_slider_draw(
    b,makelist(i/2,i,1,10),
    title=concat("a=",float(b)),
    grid=true,
    explicit(
        subst(a=b,f),
        x,0,10
    )
)$
```

### Ouvrir plusieurs graphiques dans des fenêtres simultanément

Cette fonctionnalité de _Maxima_ (sur les configurations qui la supportent),
bien qu'elle ne soit pas disponible via  _wxMaxima_, s'avère parfois bien
pratique. L'exemple suivant provient d'un message de Mario Rodriguez sur la
_liste de diffusion de Maxima_ :

```maxima
load(draw);

/* Parabola in window #1 */
draw2d(terminal=[wxt,1],explicit(x^2,x,-1,1));

/* Parabola in window #2 */
draw2d(terminal=[wxt,2],explicit(x^2,x,-1,1));

/* Paraboloid in window #3 */
draw3d(terminal=[wxt,3],explicit(x^2+y^2,x,-1,1,y,-1,1));
```

Il est également possible de tracer plusieurs graphiques dans une même
fenêtre (la même chose est réalisable avec la commande standard `draw()` de
Maxima en ligne de commande) :

```maxima
wxdraw(
  gr2d(
    key="sin (x)",grid=[2,2],
    explicit(sin(x),x,0,2*%pi)),
  gr2d(
    key="cos (x)",grid=[2,2],
    explicit(cos(x),x,0,2*%pi))
);
```

### Le panneau latéral "Graphiques avec draw"

Le panneau latéral "Graphiques avec draw" cache un générateur simple de code
qui permet de créer des représentations graphiques exploitant une partie des
fonctionnalités du package _draw_ intégré à _Maxima_.

#### 2D

Génère le squelette d’une commande `draw()` qui dessine une scène en
2D. Cette scène doit ensuite être remplie avec des commandes qui génèrent
son contenu, par exemple à l’aide des boutons situés dans les lignes sous le
bouton « 2D ».

Une fonctionnalité utile du bouton 2D est qu'il permet de configurer la
scène comme une animation dans laquelle un paramètre (par défaut, _t_) prend
une valeur différente à chaque image : une courbe 2D animée facilite souvent
l'interprétation des données plus qu'une représentation 3D statique des
mêmes informations.

#### 3D

Génère le squelette d'une commande `draw()` pour tracer une scène 3D. Si
aucune scène 2D ou 3D n'est définie, tous les autres boutons configurent
automatiquement une scène 2D contenant la commande générée par le bouton.

#### Expression

Ajoute un tracé standard d'une expression comme `sin(x)`, `x*sin(x)` ou
`x^2+2*x-4` à la commande `draw()` où se trouve actuellement le curseur. Si
aucune commande `draw()` n'existe, une scène 2D avec ce tracé est
générée. Chaque scène peut contenir un nombre illimité de graphiques.

#### Courbe définie de manière implicite

Tente de trouver tous les points où une expression comme `y=sin(x)`,
`y*sin(x)=3` ou `x^2+y^2=4` est vérifiée et trace la courbe résultante dans
la commande `draw()` où se trouve le curseur. Si aucune commande `draw()`
n'existe, une scène 2D avec ce tracé est générée.

#### Courbe paramétrée

Fait varier une variable entre une borne inférieure et une borne supérieure,
puis utilise deux expressions comme `t*sin(t)` et `t*cos(t)` pour générer
les coordonnées x, y (et z dans le cas des tracés 3D) d'une courbe, qui est
ensuite insérée dans la commande `draw()` actuelle.

#### Points

Trace plusieurs points, éventuellement reliés entre eux. Les coordonnées des
points peuvent provenir d'une liste de listes, d'un tableau 2D, ou d'une
liste ou d'un tableau pour chaque axe.

#### Titre du diagramme

Ajoute un titre en haut du graphique,

#### Axe

Configurer l'axe.

#### Ligne de niveau

(Uniquement pour les tracés 3D) : Ajoute des lignes de niveau similaires à
celles que l'on trouve sur une carte de montagne aux commandes du tracé qui
suivent dans la commande `draw()` actuelle et/ou au plan de base du
graphique. Alternativement, cet assistant permet de sauter entièrement le
tracé des courbes et d'afficher uniquement le tracé des lignes de niveau.

#### Nom du graphique

Ajoute une entrée à la légende du graphique, affichant le nom du prochain
tracé. Un nom vide désactive la génération d’entrées de légende pour les
tracés suivants.

#### Couleur de la ligne du tracé

Définit la couleur de ligne pour les tracés suivants contenus dans la
commande `draw()` actuelle.

#### Couleur de remplissage

Définit la couleur de remplissage pour les tracés suivants contenus dans la
commande `draw()` actuelle.

#### Grille

Ouvre un assistant permettant de configurer les lignes du quadrillage.

#### Précision

Permet de choisir un compromis adapté entre vitesse et précision, inhérent à
tout programme de tracé graphique.

### Modifier la police et la taille de police pour les graphiques

Surtout lorsque vous utilisez un affichage haute résolution, la taille de
police par défaut peut être très petite. Pour les commandes basées sur
`draw`, vous pouvez définir la police et la taille de police à l'aide
d'options comme `font=...`, `font_size=...`, par exemple :

~~~maxima
wxdraw2d(
     font="Helvetica",
     font_size=30,
     explicit(sin(x),x,1,10));
~~~

Pour les commandes de type `plot` (par exemple `wxplot2d`, `wxplot3d`), les
tailles et polices de caractères peuvent être définies à l'aide de la
commande `gnuplot_preamble`, par exemple :

~~~maxima
wxplot2d(sin(x),[x,1,10],
         [gnuplot_preamble, "set tics font \"Arial, 30\"; set xlabel font \",20\"; set ylabel font \",20\";"]);
~~~

Cela définit la police pour les nombres en Arial avec une taille de 30, et
la taille de la police des étiquettes xlabel et ylabel à 20 (avec la police
par défaut).

Consultez la documentation de Maxima et Gnuplot pour plus
d'informations. Remarque : Gnuplot semble rencontrer des problèmes avec les
polices de grande taille, voir [wxMaxima issue
1966](https://github.com/wxMaxima-developers/wxmaxima/issues/1966).

## Graphiques intégrés

Si le format de fichier `.wxmx` est utilisé, l’insertion de fichiers dans un
projet _wxMaxima_ peut se faire aussi simplement que par
glisser-déposer. Mais parfois (par exemple si le contenu d’une image est
susceptible de changer plus tard au cours de la session), il est préférable
d’indiquer au fichier de charger l’image lors de l’évaluation :

```maxima
show_image("man.png");
```

## Fichiers au démarrage

La boîte de dialogue de configuration de _wxMaxima_ permet de modifier deux
fichiers contenant des commandes exécutées au démarrage :

- Un fichier contenant des commandes exécutées au démarrage de _Maxima_ :
  `maxima-init.mac`
- un fichier d'instructions supplémentaires exécutées lorsque _wxMaxima_
  démarre _Maxima_ : `wxmaxima-init.mac`

Par exemple, si Gnuplot est installé dans `/opt` (peut-être sur macOS), vous
pouvez ajouter `gnuplot_command:"/opt/local/bin/gnuplot"$` (ou
`/opt/gnuplot/bin/gnuplot` ou tout autre chemin) à ces fichiers.

Ces fichiers se trouvent dans le répertoire utilisateur de Maxima
(généralement `%USERPROFILE%/maxima` sous Windows, ou `$HOME/.maxima`
sinon). Vous pouvez connaître leur emplacement avec la commande :
`maxima_userdir;`

## Variables spéciales wx...

<div id="wxfilename"></div>
<div id="wxdirname"></div>
<div id="wxplot_pngcairo"></div>
<div id="wxchangedir"></div>
<div id="wxanimate_autoplay"></div>
<div id="wxmaximaversion"></div>
<div id="wxwidgetsversion"></div>
<div id="wxdirs"></div>
<div id="wxplot_usesvg"></div>

- `wxsubscripts` indique à _Maxima_ s'il doit convertir les noms de
  variables contenant un tiret bas (`R_150` ou similaire) en variables avec
  indices en bas de ligne. Voir `wxdeclare_subscript` pour les détails sur
  les noms de variables automatiquement convertis.
- `wxfilename` : Cette variable contient le nom du fichier actuellement
  ouvert dans _wxMaxima_.
- `wxdirname` : Cette variable contient le nom du répertoire dans lequel se
  trouve le fichier actuellement ouvert dans _wxMaxima_.
- `wxplot_pngcairo` indique si _wxMaxima_ tente d’utiliser le terminal
  pngcairo de _Gnuplot_, qui offre davantage de styles de ligne et une
  meilleure qualité graphique générale.
- `wxplot_usesvg` tells whether new embedded plots are made as scalable
  vector graphics (SVG) instead of bitmaps. Its start value is the "Create
  scalable plots" option of the configuration dialog, which is off by
  default; _Plot/Scalable plots_ switches it for the current session. SVG
  plots stay sharp at any zoom factor, but the SVG renderer cannot draw
  every plot, and a build whose renderer cannot draw text offers neither the
  option nor the menu entry.
- `wxplot_size` définit la résolution des graphiques intégrés.
- `wxchangedir` : sur la plupart des systèmes d’exploitation, _wxMaxima_
  définit automatiquement le répertoire de travail de _Maxima_ comme étant
  le répertoire du fichier courant. Cela permet aux opérations
  d’entrée/sortie sur fichiers (par exemple avec `read_matrix`) de
  fonctionner sans avoir à préciser le chemin complet du fichier à lire ou à
  écrire. Sous Windows, cette fonctionnalité provoque parfois des messages
  d’erreur et peut donc être désactivée en définissant `wxchangedir` à
  `false` dans la boîte de dialogue de configuration.
- `wxanimate_framerate` : Le nombre d'images par seconde pour la lecture des
  animations suivantes.
- `wxanimate_autoplay` : Jouer automatiquement les animations par défaut ?
- `wxmaximaversion` : Retourne le numéro de version de _wxMaxima_.
- `wxwidgetsversion` : Retourne la version de wxWidgets utilisée par
  _wxMaxima_.
- `wxdirs` : une structure contenant les chemins que _wxMaxima_ utilise
  lui-même, car ceux-ci diffèrent selon le mainteneur, la distribution et le
  système d’exploitation :
  - `wxdirs@userconfdir` : le répertoire où est stockée la configuration de
    l’utilisateur. C’est le même répertoire que `maxima_userdir` (voir
    ci-dessus) — les deux pointent vers le même emplacement ;
    `wxdirs@userconfdir` n’est utile que s’il est plus pratique d’y accéder
    depuis un fichier `.mac` que par la variable côté Maxima.
  - `wxdirs@datadir` : le répertoire où sont installées les données propres
    à _wxMaxima_ (icônes, liste d’autocomplétion intégrée, etc.).
  - `wxdirs@helpdir` : le répertoire où est installée la copie hors ligne de
    ce manuel.
  - `wxdirs@localedir` : le répertoire où sont installés les fichiers de
    traduction de _wxMaxima_.
  - `wxdirs@maximalocation` : le chemin de l’exécutable _Maxima_ que
    _wxMaxima_ utilise pour démarrer.

## Affichage formaté en 2D

<div id="table_form"></div>

La fonction `table_form()` affiche une liste en 2D sous une forme plus
lisible que la sortie produite par la routine de sortie par défaut de
_Maxima_. L’entrée est une liste contenant une ou plusieurs listes. Comme la
commande `print`, cette commande affiche une sortie même lorsqu’elle se
termine par un signe dollar. Si elle se termine par un point-virgule, le
même tableau est affiché, accompagné d’une instruction « done ».

```maxima
table_form(
    [
        [1,2],
        [3,4]
    ]
)$
```

Comme le montre l'exemple suivant, les listes utilisées par la commande
`table_form` peuvent être créées avant son exécution.

![Un troisième exemple de tableau](./MatrixTableExample.png){
id=img_MatrixTableExample }

De même, comme une matrice est une liste de listes, elle peut être convertie
en tableau de manière similaire.

![Un autre exemple avec table_form](./SecondTableExample.png){
id=img_SecondTableExample }

<div id="wx_matrix"></div>

La fonction `wx_matrix()` est une extension de la commande `matrix()` de
Maxima qui permet une mise en forme plus flexible des matrices dans wxMaxima
:

**`wx_matrix( <matrix>, [options] )`**

- **`lines=true`** : dessine des lignes de séparation internes entre les
  cellules. Cela est nécessaire pour distinguer visuellement les en-têtes
  des données.
- **`rownames=true`** : indique à wxMaxima que la première colonne de la
  matrice contient des étiquettes.
- **`colnames=true`** : indique à wxMaxima que la première ligne de la
  matrice contient des étiquettes.
- **`parenstyle=<style>`** : définit le type de parenthèses ou de crochets à
  dessiner autour de la matrice. Les styles pris en charge sont : `round`
  `()`, `square` `[]`, `angled` `<>`, `straight` `||` ou `none`.
- **`oversized=<mode>`** : décide de la façon dont cette matrice est
  affichée si elle est trop grande pour la fenêtre, quelle que soit l’option
  _Matrices trop grandes pour la fenêtre_ (voir ci-dessous) : `full` la
  dessine en entier, `elide` omet ses lignes et colonnes du milieu, et
  `scroll` l’affiche dans une zone de la taille de la fenêtre, avec ses
  propres barres de défilement.
- **`banding=<mode>`** : décide si une ligne et une colonne sur deux de
  cette matrice sont légèrement ombrées (voir ci-dessous) : `true` les ombre
  toujours, même si la matrice tient dans la fenêtre, `false` ne les ombre
  jamais, pas même dans la fenêtre qu’ouvre un double-clic, et `auto`, la
  valeur par défaut, ne les ombre que si la matrice est trop grande pour la
  fenêtre.
- **`wrap=false`**: Keeps the strings of this matrix on one line even if the
  matrix is too wide for the window (see below).

Exemple :

```maxima
wx_matrix(matrix(["Name", "Value"], ["X", 10], ["Y", 20]),
          lines=true, rownames=true, colnames=true, parenstyle=square);
```

`wx_matrix()` n’affiche rien lui-même : il renvoie la matrice avec la mise
en forme attachée, qui est utilisée chaque fois que cette valeur est
affichée. Elle peut donc être stockée dans une variable et affichée plus
tard, mise en forme, et une matrice terminée par `$` n’est pas affichée du
tout. Une nouvelle matrice calculée à partir d’elle, par exemple en lui
ajoutant quelque chose ou en la transposant, est à nouveau affichée
normalement.

A matrix that is used as a table, with long strings (comments, descriptions)
among its entries, is first made to fit the window by wrapping those strings
onto several lines, the way a web browser lays out a table: each column gets
at least the width of its longest word, and the remaining room goes to the
columns with the most text, so short columns stay as they are. Numbers,
names and formulas are never broken. Only if the matrix doesn't fit even
then is it treated like any other matrix that is too large, as described
below. The same happens on paper, where strings are wrapped to the width of
the page before a matrix is shrunk or split. Every other row and column of
such a matrix is faintly shaded, so it is easy to see where a row
ends. Copying, saving and exporting the matrix always give the strings
unbroken, and `wx_matrix()`'s `wrap=false` option turns the wrapping off for
one matrix.

Une matrice ne peut pas être coupée en lignes comme une longue somme. Par
défaut, wxMaxima omet donc les lignes et colonnes du milieu d’une matrice
trop grande pour la fenêtre et marque l’omission par `⋯`, `⋮` et `⋱`, comme
on écrit à la main une grande matrice. Les premières et dernières lignes et
colonnes restent toujours visibles, et survoler la matrice avec la souris
indique quelles lignes et colonnes ne sont pas affichées. L’option _Matrices
trop grandes pour la fenêtre_ de l’onglet _Feuille de travail_ de la boîte
de dialogue de configuration peut à la place dessiner une telle matrice en
entier, ce qui fait défiler toute la feuille de travail latéralement, ou
l’afficher dans une zone de la taille de la fenêtre, avec ses propres barres
de défilement ; la molette de la souris y fait défiler la feuille de
travail, sauf si cette matrice ou un de ses éléments est sélectionné, et une
telle matrice est imprimée sans ses lignes et colonnes du milieu. Qu’elle
soit omise ou affichée dans une zone défilante, une ligne et une colonne sur
deux d’une telle matrice sont légèrement ombrées, afin qu’une ligne ou une
colonne soit facile à suivre ; une matrice qui tient dans la fenêtre reste
unie, sauf si l’option `banding` de `wx_matrix()` dit le contraire. Tout
cela n’affecte que ce qui est affiché à l’écran et imprimé : la copie,
l’enregistrement et l’exportation de la matrice incluent toujours tous les
éléments. L’option `oversized` de `wx_matrix()` remplace cette option pour
une seule matrice ; une matrice qu’elle demande de faire défiler est tout de
même omise sur papier, et l’exportation d’une matrice en image la montre
toujours en entier. Sur papier -- impression et export PDF --, une matrice
dessinée en entier mais trop large pour la page est réduite pour y tenir,
sans descendre sous 60 % de sa taille ; celle qui devrait être réduite
davantage est divisée en blocs de colonnes imprimés l’un sous l’autre,
chacun précédé des numéros de ses colonnes. Une matrice plus haute qu’une
page continue sur la page suivante entre deux de ses lignes. Un double-clic
sur une matrice omise ou affichée dans une zone défilante ouvre une fenêtre
propre qui la montre en entier ; la fenêtre peut être redimensionnée et
défilée, et _Échap_ la ferme. _Ctrl+F_ dans cette fenêtre recherche dans la
matrice : chaque occurrence sélectionne l’élément où elle se trouve et le
fait défiler dans la vue, et une nouvelle recherche passe à l’élément
correspondant suivant.

## Signalement de bugs

<div id="wxbuild_info"></div>
<div id="wxbug_report"></div>

_WxMaxima_ propose quelques fonctions qui collectent des informations utiles
pour signaler un bug concernant le système actuel :

- - `wxbuild_info()` : Rassemble des informations sur la version en cours
  d'exécution  de _wxMaxima_
- `wxbug_report()` indique comment et où signaler les bogues

## Ecrire le résultat de la sortie en rouge

La commande `box()` de _Maxima_ fait que _wxMaxima_ affiche son argument
avec un texte en rouge, si le second argument de la commande est le texte
`highlight`.

<div id="wxcolor"></div>

`wxcolor(expr, color)` draws `expr` in a colour of your choice, which can be
a colour name (`blue`), `"#rrggbb"` or `"rgb(r,g,b)"`; `wxcolor(expr)` uses
the colour of the "Highlight" style. Like `box()`, the coloured expression
stays in place when it is part of a bigger one, so `2*wxcolor(x+1, green) +
3` keeps `x+1` together and green. Inner colours win over outer ones.

To _Maxima_ a coloured expression is a unit of its own, as a boxed one is,
so it isn't taken apart by commands like `expand()`. Without colours,

```maxima
expand(((x_1+x_1)+1)^2+((x_2+x_2)+1)^2);
```

returns `4*x_2^2+4*x_2+4*x_1^2+4*x_1+2`. With colours,

```maxima
e: expand((wxcolor(x_1+x_1, red)+1)^2+(wxcolor(x_2+x_2, blue)+1)^2);
```

keeps the coloured parts together:
`wxcolor(2*x_2,"blue")^2+2*wxcolor(2*x_2,"blue")+wxcolor(2*x_1,"red")^2+2*wxcolor(2*x_1,"red")+2`,
with `2*x_1` drawn in red and `2*x_2` in blue. `wxremcolor(e)` returns the
result without colours again.

<div id="wxremcolor"></div>

`wxremcolor(expr)` removes all the colours `wxcolor()` added to `expr`, and
`wxremcolor(expr, color)` only the ones in that colour, in the same way as
`rembox()` removes the frames `box()` adds.

`wxcolor(expr, color, once=true)` and `wxcolor(expr, once=true)` show `expr`
in colour just once: as soon as the output of the command has been shown,
`%` and the output label hold the expression without these colours, so the
next calculation works with the plain expression, and `wxremcolor()` isn't
needed. A variable gets its value before anything is shown, though: after
`a: wxcolor(x+1, red, once=true)$`, `a` keeps the colour.

<div id="wxtooltip"></div>

`wxtooltip(expr, text)` returns `expr` unchanged and gives the output of the
command it is part of a tooltip: resting the mouse on that output shows
`text`, which can contain line breaks. The tooltip is a one-off that belongs
to this one output only: `%`, the output label and every later calculation
see the plain expression. So `a: wxtooltip(x+1, "a line")$` gives `a` the
value `x+1`, and as nothing is shown, no tooltip appears at all. Output that
`disp()` or `print()` show while the command runs doesn't get the tooltip
either. If a command calls `wxtooltip()` more than once, the last text wins.

## Rendu de la sortie.

Avec `set_display()`, on peut définir de quelle manière wxMaxima affichera
la sortie.

`set_display('xml)` est la valeur par défaut. Ici, Maxima communique avec
wxMaxima en utilisant un dialecte XML (lisible par machine) (visible dans la
barre latérale « XML brut ») et affiche les formules résultantes avec un
visuel mathématique, par exemple des matrices bien délimitées et
structurées, des signes de racine carrée, des fractions, etc.

<!--- Actuellement, cela ne fonctionne pas comme il se doit : la ligne portant l’étiquette de sortie est décalée vers la droite (problème : #2006) -->
`set_display('ascii)` fait que wxMaxima affiche les formules comme dans Maxima en ligne de commande, c’est-à-dire sous forme d’art ASCII.

`set_display('none)` produit des résultats ASCII « sur une seule ligne » —
comme le fait la commande de Maxima en ligne de commande `display2d:false;`.

# Menu d'aide

Le menu d’aide de _wxMaxima_ donne accès au manuel de Maxima et de wxMaxima,
à des astuces, à quelques feuilles de travail d’exemple ainsi qu’aux
démonstrations incluses dans Maxima en ligne de commande (la commande
`demo()`).

Veuillez noter que les exemples indiquent :

~~~text
À l’invite « _ », tapez « ; » puis appuyez sur <Entrée> pour poursuivre la démonstration.
~~~

Cela est valable pour Maxima en ligne de commande ; toutefois, dans wxMaxima, il est par défaut nécessaire de poursuivre la démonstration avec : <kbd>CTRL</kbd>+<kbd>ENTRÉE</kbd>

(Ce paramètre peut être configuré dans le menu Configurer → Feuille de travail → « Raccourcis clavier pour l’envoi de commandes à Maxima ».)

______________________________________________________________________

# Résolution des problèmes

## La boîte de dialogue de résolution des problèmes

_Aide > Résolution des problèmes_ vérifie ce qui empêche le plus souvent _wxMaxima_ de fonctionner : s’il trouve _Maxima_, si _Maxima_ démarre, se connecte à _wxMaxima_, envoie sa première invite et prouve qu’il est bien le _Maxima_ que _wxMaxima_ a lancé, s’il accepte le code Lisp de _wxMaxima_ et peut charger des paquets et `draw`, si son répertoire temporaire est utilisable pour les graphiques, si _gnuplot_ peut tracer des graphiques `png` et `pngcairo`, si _wxMaxima_ peut à nouveau arrêter _Maxima_, et si les manuels, la barre latérale d’aide, un navigateur web, les traductions, le texte dans les images SVG et la barre latérale d’IA sont disponibles. Pour cela, il lance son propre _Maxima_, de sorte que le _Maxima_ de la feuille de travail et tout ce qu’il calcule ne sont pas touchés. Les vérifications sont regroupées en pages (_Maxima_, paquets et graphiques, aide et manuels, interface utilisateur), chacune marquée du symbole de son résultat le plus important : une coche verte si tout fonctionne, une croix rouge si quelque chose ne fonctionne pas. Sélectionner une ligne indique ce qui a été trouvé et, en cas de problème, ce qu’on peut faire ; _Copier le rapport_ place le tout dans le presse-papiers, prêt à être collé dans un rapport de bogue.

## Impossible de se connecter à _Maxima_

Puisque _Maxima_ (le programme qui effectue réellement les calculs) et
_wxMaxima_ (qui fournit l’interface utilisateur facile à utiliser) sont des
programmes distincts qui communiquent au moyen d’une connexion réseau
locale, la cause la plus probable est que cette connexion ne fonctionne pas
correctement. Par exemple, un pare-feu peut être configuré de manière à ne
pas seulement empêcher les connexions non autorisées provenant d’Internet
(et éventuellement intercepter certaines connexions vers Internet), mais
aussi à bloquer la communication entre processus au sein d’un même
ordinateur. Notez que, puisque _Maxima_ est exécuté par un processeur Lisp,
le processus dont la communication est bloquée ne s’appelle pas
nécessairement « maxima ». Les noms courants du programme qui ouvre la
connexion réseau sont sbcl, gcl, ccl, lisp.exe ou des noms similaires.

Sur les ordinateurs Unix, une autre cause possible serait que le réseau de
bouclage (loopback), qui fournit les connexions réseau entre deux programmes
sur le même ordinateur, ne soit pas correctement configuré.

## Comment récupérer les données d’un fichier .wxmx corrompu

En interne, la plupart des formats modernes basés sur XML sont de simples
fichiers zip. _wxMaxima_ n’active pas la compression, de sorte que le
contenu des fichiers `.wxmx` peut être consulté dans n’importe quel éditeur
de texte.

Si la signature zip à la fin du fichier est toujours intacte après avoir
renommé un fichier `.wxmx` endommagé en `.zip`, la plupart des systèmes
d’exploitation offrent un moyen d’extraire une partie quelconque des
informations qui y sont stockées. Cela peut être utile lorsqu’il faut
récupérer les fichiers image d’origine à partir d’un document de traitement
de texte. Si la signature zip n’est pas intacte, ce n’est pas nécessairement
la fin du monde : si _wxMaxima_ a détecté lors de l’enregistrement que
quelque chose s’est mal passé, il existera un fichier `.wxmx~` dont le
contenu peut aider.

Et même s’il n’existe pas un tel fichier : le fichier `.wxmx` est un format conteneur et la partie XML y est stockée sans compression. Il est possible de renommer le fichier `.wxmx` en fichier `.txt` et d’utiliser un éditeur de texte pour récupérer la partie XML du contenu du fichier (elle commence par `<?xml version="1.0" encoding="UTF-8"?>` et se termine par `</wxMaximaDocument>`. Avant et après ce texte, vous verrez du contenu binaire illisible dans l’éditeur de texte).

Si vous enregistrez un fichier texte contenant uniquement ce contenu (par
exemple, en copiant et collant ce texte dans un nouveau fichier) avec une
extension `.xml`, _wxMaxima_ saura comment récupérer le texte du document.

## Je souhaite afficher des informations de débogage à l’écran avant que ma commande ne soit terminée

Normalement, _wxMaxima_ attend que la formule 2D soit transférée en totalité
avant de commencer la composition typographique. Cela permet d’économiser du
temps en évitant de tenter d'écrire une équation incomplète. Cependant, il
existe une commande `disp` qui affiche immédiatement des informations de
débogage, sans attendre la fin de l’exécution de la commande _Maxima_ en
cours :

```maxima
for i:1 thru 10 do (
   disp(i),
   /* (sleep n) is a Lisp function, which can be used */
   /* with the character "?" before. It delays the */
   /* program execution (here: for 3 seconds) */
   ?sleep(3)
)$
```

Sinon, on peut utiliser la commande `wxstatusbar()` mentionnée ci-dessus.

## La création du graphique n'affiche qu'un cadre vide encadrée avec un message d'erreur

Cela signifie que _wxMaxima_ n'a pas pu lire le fichier généré par _Maxima_,
qui était censé donner les instructions à _Gnuplot_ pour créer le graphique.

Les causes possibles de cette erreur sont :

- La commande de tracé fait partie d’un paquet tiers, tel que
  `implicit_plot`, mais ce paquet n’a pas été chargé par la commande
  `load()` de _Maxima_ avant de lancer la génération du graphique.
- _Maxima_ a tenté d’effectuer une opération que la version actuellement
  installée de _Gnuplot_ n’est pas en mesure de comprendre. Dans ce cas, un
  fichier se terminant par `.gnuplot`, situé dans le répertoire pointé par
  la variable `maxima_userdir` de _Maxima_, contient les instructions
  transmises par _Maxima_ à _Gnuplot_. La plupart du temps, le contenu de ce
  fichier est donc utile pour déboguer le problème.
- _Gnuplot_ a été configuré pour utiliser la bibliothèque pngCairo, qui
  fournit l’anticrénelage et des styles de ligne supplémentaires, mais il
  n’a pas été compilé pour prendre en charge cette possibilité. Solution :
  décochez la case « Utiliser le terminal Cairo pour le tracé » dans la
  boîte de dialogue de configuration et ne définissez pas `wxplot_pngcairo`
  à `true` depuis _Maxima_.
- Gnuplot n'a pas produit un fichier .png valide.

## Le tracé d’une animation génère l’erreur « error: undefined variable »

Par défaut, la valeur du paramètre pour le curseur n'est substituée dans
l'expression à tracer que si elle y est visible. L'utilisation d'une
commande `subst` qui substitue la variable du curseur dans l'équation à
tracer résout ce problème. À la fin de la section [Intégrer des animations
dans le notebook](#embedding-animations-into-the-spreadsheet), vous pouvez
voir un exemple.

## J’ai perdu le contenu d’une cellule et la fonction d’annulation ne s’en souvient pas

Il existe des fonctions Annuler distinctes pour les opérations sur les
cellules et pour les modifications à l’intérieur des cellules, donc il est
peu probable que cela arrive. Si cela se produit, plusieurs méthodes
permettent de récupérer les données :

- _WxMaxima_ dispose en fait de deux fonctions d’annulation : une mémoire
  d’annulation globale, active lorsqu’aucune cellule n’est sélectionnée, et
  une mémoire d’annulation par cellule, active lorsque le curseur se trouve
  à l’intérieur d’une cellule. Cela vaut la peine d’essayer les deux options
  d’annulation pour voir si une ancienne valeur peut encore être récupérée.
- Si vous avez encore un moyen de connaître l’étiquette que _Maxima_ a
  attribuée à la cellule, tapez simplement son étiquette et son contenu
  réapparaîtra.
- Si ce n’est pas le cas : pas de panique. Dans le menu « Affichage », il
  existe un moyen d’afficher un panneau d’historique qui montre toutes les
  commandes _Maxima_ qui ont été exécutées récemment.
- Si rien d’autre ne fonctionne, _Maxima_ contient une fonction de replay :

```maxima
playback();
```

## _WxMaxima_ démarre avec le message « Maxima process terminated. »

Une raison possible est que _Maxima_ ne peut pas être trouvé à l’emplacement
défini dans l’onglet « Maxima » de la boîte de dialogue de configuration de
_wxMaxima_ et ne peut donc pas s’exécuter du tout. Définir le chemin vers un
binaire _Maxima_ fonctionnel devrait résoudre ce problème.

## Maxima calcule indéfiniment et ne répond plus aux commandes entrées

Il est théoriquement possible que _wxMaxima_ ne se rende pas compte que
_Maxima_ a terminé son calcul et ne soit donc jamais informé qu’il peut lui
envoyer de nouvelles données. Si tel est le cas, « Déclencher l’évaluation »
peut resynchroniser les deux programmes.

## Mon _Maxima_ basé sur SBCL manque de mémoire

Le compilateur Lisp SBCL est configuré par défaut avec une limite de mémoire
qui lui permet de fonctionner même sur des ordinateurs peu
puissants. Cependant, lors de la compilation de gros packages logiciels
comme Lapack ou du traitement de listes d'équations extrêmement longues,
cette limite peut s'avérer insuffisante. Pour l'augmenter, vous pouvez
utiliser le paramètre en ligne de commande `--dynamic-space-size` lors du
lancement de SBCL, qui indique combien de mégaoctets doivent être
réservés. - Une version 32 bits de SBCL sous Windows peut réserver jusqu'à
999 Mo. - Une version 64 bits sous Windows peut aller au-delà des 1280 Mo
nécessaires pour compiler Lapack.

Une façon de fournir à _Maxima_ (et donc à SBCL) des paramètres pour sa
ligne de commande est le champ « Paramètres supplémentaires pour Maxima » de
la boîte de dialogue de configuration de _wxMaxima_.

![mémoire pour sbcl](./sbclMemory.png){ id=img_sbclMemory }

## Sous Ubuntu, la saisie est parfois lente ou certaines touches sont ignorées

L'installation du paquet 'ibus-gtk' devrait résoudre ce problème. Pour plus
de détails, voir :
[https://bugs.launchpad.net/ubuntu/+source/wxwidgets3.0/+bug/1421558](https://bugs.launchpad.net/ubuntu/+source/wxwidgets3.0/+bug/1421558).

## _WxMaxima_ se fige lorsque _Maxima_ traite des caractères grecs ou des lettres accentuées (comme les umlauts)

Si votre _Maxima_ est basé sur SBCL, ajoutez les lignes suivantes à votre
fichier `.sbclrc` :

```commonlisp
(setf sb-impl::*default-external-format* :utf-8)
```

Le dossier où ce fichier doit être placé dépend du système et de
l’installation. Cependant, toute version de _Maxima_ basée sur SBCL, ayant
déjà évalué une cellule durant la session en cours, peut gentiment indiquer
son emplacement après exécution de la commande suivante :

```maxima
:lisp (sb-impl::userinit-pathname)
```

## Remarque concernant Wayland (distributions Linux/BSD récentes)

Il semble y avoir des problèmes de compatibilité entre le serveur
d'affichage Wayland et wxWidgets. WxMaxima peut en être affecté, par exemple
avec des barres latérales qui ne peuvent pas être déplacées.

Vous pouvez soit : - désactiver Wayland et utiliser X11 à la place (de
manière globale), - ou forcer WxMaxima à utiliser le système X Window en
définissant la variable d’environnement :  `GDK_BACKEND=x11`

Par exemple, lancez WxMaxima avec la commande :

`GDK_BACKEND=x11 wxmaxima`

## La barre de menus disparaît sous KDE Plasma

Sur certaines installations de KDE Plasma, la barre de menus globale
disparaît lorsqu’on clique dessus. Comme il s’agit d’un bogue du proxy de
menu global, le seul moyen de l’éviter est d’indiquer à wxMaxima qu’il doit
utiliser sa propre barre de menus au lieu de la barre globale. Cela se fait
en définissant : `UBUNTU_MENUPROXY=0`

À partir de la version 26.05.0, wxMaxima tente de définir automatiquement
cette variable s’il détecte un système concerné (KDE, Unity, ou Ubuntu avec
des versions plus anciennes de wxWidgets).

Si la correction automatique échoue, vous pouvez démarrer wxMaxima
manuellement avec :

`UBUNTU_MENUPROXY=0 wxmaxima`

## Pourquoi le navigateur pour le manuel intégré n’est-il pas disponible sur mon PC Windows ?

Soit wxWidgets n’a pas été compilé avec la prise en charge de WebView2 de
Microsoft, soit WebView2 de Microsoft n’est pas installé.

_Aide/À propos_ liste lesquels des éléments dont le navigateur intégré a
besoin ce wxMaxima possède et lesquels lui manquent ; la fenêtre de journal
(_Vue/Basculer la fenêtre de journal_) montre la même liste.

## Pourquoi le navigateur pour le manuel externe ne fonctionne-t-il pas sur ma machine Linux ?

Le navigateur HTML est peut-être une version Snap, Flatpak ou AppImage. Ces
formats ne peuvent généralement pas accéder aux fichiers installés sur votre
système local. Une autre raison possible est que Maxima ou wxMaxima est
installé sous forme de Snap, Flatpak ou autre format qui ne donne pas au
système hôte l’accès à son contenu. Une troisième raison possible est que le
manuel HTML de Maxima n’est pas installé et que la version en ligne n’est
pas accessible.

## Puis-je faire en sorte que _wxMaxima_ génère à la fois des fichiers image et des graphiques en ligne en même temps ?

Le notebook intègre les fichiers `.png`. _WxMaxima_ permet à l'utilisateur
de spécifier où ces fichiers doivent être générés :

```maxima
wxdraw2d(
    file_name="test",  /* l'extension .png a été ajoutée automatiquement */
    explicit(sin(x),x,1,10)
);
```

Si vous souhaitez utiliser un format différent, il est plus simple de
générer les images séparément, puis de les réimporter dans le notebook :

```maxima
load("draw");
pngdraw(name,[contents]):=
(
    draw(
        append(
            [
                terminal=pngcairo,
                dimensions=wxplot_size,
                file_name=name
            ],
            contents
        )
    ),
    show_image(printf(false,"~a.png",name))
);
pngdraw2d(name,[contents]):=
    pngdraw(name,gr2d(contents));

pngdraw2d("Test",
        explicit(sin(x),x,1,10)
);
```

## Puis-je définir le ratio pour l'aspect d’un graphique intégré ?

Utilisez la variable `wxplot_size` :

```maxima
wxdraw2d(
    explicit(sin(x),x,1,10)
),wxplot_size=[1000,1000];
```

## Après la mise à niveau vers macOS 13.1, les commandes plot et/ou draw affichent des messages d'erreur du type

```text
1 HIToolbox 0x00007ff80cd91726 _ZN15MenuBarInstance22EnsureAutoShowObserverEv + 102
2 HIToolbox 0x00007ff80cd912b8 _ZN15MenuBarInstance14EnableAutoShowEv + 52
3 HIToolbox 0x00007ff80cd35908 SetMenuBarObscured + 408
...
```

Ce problème pourrait être lié au système d'exploitation. Désactiver le masquage automatique de la barre de menus (via Réglages Système => Bureau et Dock => Barre des menus) pourrait résoudre le problème. Pour plus d'informations, voir [l'issue wxMaxima #1746](https://github.com/wxMaxima-developers/wxmaxima/issues/1746).

## Sous macOS, `plot2d` ou `draw` n’ouvrent aucune fenêtre, mais affichent « Broken pipe »

Un message comme

```text
WARNING:
   Couldn't write to #<SB-SYS:FD-STREAM for "descriptor 9" {1002FC5EF3}>:
     Broken pipe
```

signifie que _Gnuplot_ s’est arrêté avant que _Maxima_ puisse lui envoyer le graphique. Sous macOS, la raison habituelle est que macOS bloque un _Gnuplot_ téléchargé depuis Internet : comme _Maxima_ lance _Gnuplot_ en arrière-plan, macOS ne peut pas demander s’il a le droit de s’exécuter. Lancer _Gnuplot_ une fois depuis un Terminal, ou l’autoriser dans Réglages Système => Confidentialité et sécurité, indique à macOS qu’il peut le faire ; `xattr -r -d com.apple.quarantine` suivi du chemin de _Gnuplot_ (par exemple `Gnuplot.app`) fait de même. Voir le [ticket n° 1461 de wxMaxima](https://github.com/wxMaxima-developers/wxmaxima/issues/1461).

_XQuartz_ n’est pas nécessaire pour les graphiques dans des fenêtres
séparées : ni _wxMaxima_ ni _Maxima_ ne choisit de terminal _Gnuplot_ pour
eux, donc _Gnuplot_ utilise le sien par défaut. C’est `qt` pour un _Gnuplot_
de Homebrew et `aqua` (AquaTerm) pour un _Gnuplot_ de MacPorts, qui
dessinent tous deux sans _XQuartz_. Seul un _Gnuplot_ qui n’offre que son
terminal `x11`, ou `GNUTERM` défini à `x11`, a besoin de _XQuartz_. Les
graphiques intégrés (`wxplot2d`, `wxdraw` et consorts) n’ouvrent jamais de
fenêtre et n’ont besoin de rien de tout cela.

## Journalisation

Les messages du journal peuvent être utiles pour déboguer des problèmes. WxMaxima peut enregistrer de nombreux événements. La plupart des entrées du journal seront utiles aux développeurs, notamment en cas de problème ou de bogue. Si vous exécutez une version « Release », 
la fenêtre du journal n’est pas affichée par défaut ; si vous exécutez une version de développement, elle est affichée par défaut comme une seconde fenêtre. Vous pouvez activer ou désactiver
 cette fenêtre via le menu « Affichage -> Basculer la fenêtre du journal ».

Les messages ne sont pas « perdus » si la fenêtre du journal n’est pas
affichée. Si vous choisissez d’afficher la fenêtre du journal plus tard,
vous verrez les anciens messages du journal (à condition de ne pas les avoir
effacés).

Ces messages peuvent être utiles lorsque vous créez des rapports de bogues
(ou que vous essayez de résoudre un bogue par vous-même).

Les messages du journal peuvent également être envoyés vers STDERR en
utilisant l’option de ligne de commande « --logtostderr ». Sous Windows, une
console texte distincte sera ouverte, car une application graphique Windows
n’a pas de flux d’entrée/sortie standard connecté.

______________________________________________________________________

# FAQ

## Comment faire tenir plus de texte sur une page LaTeX ?

Oui. Utilisez le [package LaTeX "geometry"](https://ctan.org/pkg/geometry)
pour définir la taille des marges.

Vous pouvez ajouter la ligne suivante dans le préambule LaTeX (par exemple via le champ dédié dans la fenêtre de configuration : ("Export" → "Lignes supplémentaires pour le préambule TeX") pour régler les marges à 1 cm :

```latex
\usepackage[left=1cm,right=1cm,top=1cm,bottom=1cm]{geometry}
```

## Un mode sombre existe-t-il ?

Si wxWidgets est suffisamment récent, _wxMaxima_ passera automatiquement en
mode sombre si le système d'exploitation l'est également. Par défaut, la
feuille de travail a un fond clair, mais cela peut être personnalisé. Sinon,
il existe une option 'Affichage/Inverser la luminosité de la feuille' qui
permet de basculer rapidement entre un fond clair et un fond sombre.

La plupart des images sont dessinées pour un fond blanc, et un dessin au
trait noir sur fond transparent serait invisible sur une feuille de travail
sombre. Par défaut, si le fond de la feuille de travail est sombre, les
parties transparentes des images sont donc remplies d’une couleur
d’arrière-plan. Sa couleur est le style _Arrière-plan des images
transparentes_ dans l’onglet _Style_ de la boîte de dialogue de
configuration, et l’option _Derrière les parties transparentes des images_
dans son onglet _Feuille de travail_ peut désactiver cet arrière-plan, ou le
dessiner aussi sur une feuille de travail claire.

## _WxMaxima_ se fige parfois pendant plusieurs secondes lors de la première minute d'utilisation

_WxMaxima_ délègue certaines tâches importantes, comme l’analyse du manuel de _Maxima_ de plus de 1 000 pages, à des tâches en arrière-plan, ce qui passe normalement totalement inaperçu. Toutefois, au moment où le résultat d’une telle tâche est nécessaire, il est possible que _wxMaxima_ doive attendre quelques secondes avant de pouvoir poursuivre son travail.

## En particulier lors du test de nouveaux paramètres régionaux, une boîte de message « locale ’xx_YY’ can not be set » apparaît

![Avertissement sur la langue locale](./locale-warning.png){
id=img_locale_warning}

(Le même problème peut également se produire avec d’autres applications.)
Les traductions semblent correctes après avoir cliqué sur « OK ». WxMaxima
n’utilise pas seulement ses propres traductions, mais aussi celles du
framework wxWidgets.

Ces langues locales peuvent ne pas être présentes dans le système. Sur les
systèmes Ubuntu/Debian, elles peuvent être générées avec : `dpkg-reconfigure
locales`

## Comment puis-je utiliser les symboles des nombres réels, des nombres naturels (ℝ, ℕ), etc. ?

Vous pouvez trouver ces symboles dans la barre latérale Unicode (recherchez
« double-struck capital »). Mais la police sélectionnée doit également
prendre en charge ces symboles. S’ils ne s’affichent pas correctement,
choisissez une autre police.

## Comment un script Maxima peut-il déterminer s'il s'exécute sous wxMaxima ou en ligne de commande ?

Si wxMaxima est utilisé, la variable Maxima `maxima_frontend` est définie
sur `wxmaxima`. Dans ce cas, la variable Maxima `maxima_frontend_version`
contient la version de wxMaxima.

Si aucun programme pour le frontend n'est utilisé (si vous utilisez Maxima
en ligne de commande), ces variables valent `false`.

### WxMaxima est-il assez récent pour cette feuille de travail ?

<div id="wx_version_min"></div>

`wx_version_min("26.09.0")` renvoie `true` si le _wxMaxima_ en cours
d’exécution est au moins en version 26.09.0, et `false` s’il est plus
ancien, ou si la commande s’exécute dans _Maxima_ en ligne de commande. Les
parties du numéro de version sont comparées comme des nombres, donc 26.10.0
est plus récent que 26.9.0, et une partie omise vaut 0 :
`wx_version_min("26.9")` équivaut à `wx_version_min("26.09.0")`. Une version
de développement compte comme la version dans laquelle elle sera publiée.

_wxMaxima_ 26.08.0 et les versions plus anciennes ne connaissent pas encore
`wx_version_min()`. Là, comme pour toute fonction que _Maxima_ ne connaît
pas, l’appel n’est pas une erreur : il se renvoie lui-même, non évalué, sous
la forme `wx_version_min("26.09.0")`, qui n’est ni `true` ni `false`. Un
simple `if wx_version_min("26.09.0") then ...` reste donc aussi non évalué
sur ces versions. Une feuille de travail qui doit aussi fonctionner avec
elles peut comparer le résultat à `true`, ce qui donne `false` :

```maxima
if wx_version_min("26.09.0") = true then
    wx_matrix(M, oversized=scroll)
else
    M;
```

## À l’aide ! Je ne peux pas enregistrer mon document !

Si l’enregistrement en fichier `.wxmx` ne fonctionne pas, essayez d’enregistrer le document en fichier `.wxm` (et inversement). Vous pouvez également essayer de supprimer toute la sortie (menu Cellule → Supprimer toute la sortie), puis enregistrer ce fichier ; il est possible qu’une sortie inattendue pose problème lors du processus d’enregistrement.

______________________________________________________________________

# Arguments en ligne de commande

Généralement, les programmes dotés d'une interface graphique se lancent
simplement en cliquant sur une icône ou une entrée de menu. WxMaxima,
lorsqu'il est démarré depuis la ligne de commande, accepte néanmoins
certains arguments.

- `-v` ou `--version` : affiche les informations de version
- `-h` ou `--help` : affiche un texte d'aide succinct
- `-o` ou `--open=<fichier>` : ouvre le fichier spécifié en argument de
  cette option de la ligne de commande
- `-e` ou `--eval` : évalue le fichier après l'avoir ouvert.
- `-b` or `--batch`: If the command-line opens a file all cells in this file
  are evaluated and the file is saved afterward. This is for example useful
  if the session described in the file makes _Maxima_ generate output
  files. Batch-processing will be stopped if _wxMaxima_ detects that
  _Maxima_ has output an error and will exit if _Maxima_ asks a question no
  scripted answer exists for: Mathematics is somewhat interactive by nature
  so a completely interaction-free batch processing cannot always be
  guaranteed. After an error _wxMaxima_ stays open, so that the user can
  look at it; a script that runs _wxMaxima_ unattended should therefore also
  pass `--exit-on-error`. Both the error and the question are also written
  to stderr.
- `-d` ou `--diff` : compare 2 ou 3 fichiers côte à côte avec la visionneuse
  de différences.
- `--single_process` : ouvre toutes les feuilles de travail dans le même
  processus.
- `--single_thread` : exécute toutes les tâches d’arrière-plan dans le fil
  principal.
- `--logtostderr`:                 Log all "debug messages" sidebar messages to stderr, too.
- `--pipe`:                        Pipe messages from Maxima to stderr.
- `--debug`: Enable costly debug checks.
- `--exit-on-error`:               Close the program with exit status 90 on any maxima error.
- `--language=<lang>`: Use this language for the user interface instead of the one configured in the settings, for example `de`, `pt_BR` or `zh_CN`. The setting is not saved. Useful for checking a translation, or for making screenshots for a translated manual.
- `-f` or `--ini=<str>`: Use the init file that was given as an argument to this command-line switch
- `-u`, `--use-version=<str>`:     Use maxima version `<str>`.
- `-l`, `--lisp=<str>`:              Use a Maxima compiled with Lisp compiler `<str>`.
- `-X`, `--extra-args=<str>`:        Allows to specify extra Maxima arguments
- `-m` or `--maxima=<str>`:    allows specifying the location of the _maxima_ binary
- `--enableipc`: Lets Maxima control wxMaxima via interprocess communications. Use this option with care.
- `--screenshot=<file>`: Evaluate the file that is opened, save a screenshot as `<file>` once _Maxima_ is idle and exit. What the screenshot shows is read from the `[Screenshot]` group of the configuration file given by `--ini`. Used for making the screenshots in this manual; see `info/screenshots/README.md` in wxMaxima's source code.
- `--export=<file>`: Export the opened file to `<file>` and exit without saving it. The extension picks the format: `.html`, `.tex`, `.typ`, `.pdf`, `.mac`, `.wxm` or `.wxmx`. Can be given more than once, for example `wxmaxima --batch --export=sheet.tex --export=sheet.html sheet.wxmx`. Together with `--batch` or `--eval` the file is evaluated before it is exported; `--batch` also saves it, as always. Without them, turning a `.wxm` into a `.wxmx` (`wxmaxima --export=sheet.wxmx sheet.wxm`) or a `.wxm`, or a `.wxmx` into a `.wxm`, opens no window and starts no Maxima, so it also works without a display. A relative `<file>` is relative to the current directory, not to the folder the worksheet is in.
- `--print-wxm`: Print the worksheets named on the command line as the text of a `.wxm` file and exit, without opening a window or starting _Maxima_, so this works without a display, too. Files that are text already (`.wxm`, `.mac`) are printed as they are. See "Worksheets in version control".
- `--textdiff`: Print the differences between the `.wxm` text of the two worksheets named on the command line as a unified diff, as `diff -u` prints it, and exit, without opening a window or starting _Maxima_. Exits with status 0 if there are no differences, 1 if there are some and 2 on trouble, as `diff` does.
- `--output=<file>`: With `--print-wxm` or `--textdiff`: write to `<file>` instead of the standard output.
- `--print-skill`: Print advice for AI assistants on writing good _Maxima_ and _wxMaxima_ code and exit. The output is an agent skill file, so `wxmaxima --print-skill > ~/.claude/skills/maxima/SKILL.md` (for example) teaches an AI tool that reads skills to derive results as equations and to put the numbers in only at the end, instead of using _Maxima_ as a calculator. Needs no display. An AI connected to _wxMaxima_'s MCP server gets the same advice from it.
- `--wxmathml-lisp=<str>`:   Location of wxMathML.lisp (if not the built-in should be used, mainly for developers).

Certains systèmes d'exploitation peuvent utiliser un tiret long (—) au lieu
d'un tiret court (-) devant les options en ligne de commande.

Sous Linux et les autres systèmes de type Unix, wxMaxima installe des complétions pour bash, zsh et fish, de sorte que la touche <kbd>Tab</kbd> complète ces options et les noms des fichiers que wxMaxima peut ouvrir.

Une exécution réussie se termine avec le statut 0. Une exécution en mode
batch qui a dû s’arrêter avant la fin se termine à la place avec l’un des
statuts suivants, de sorte qu’un script qui appelle _wxMaxima_ peut savoir
pourquoi il s’est arrêté sans lire son journal :

- `90` : _Maxima_ a signalé une erreur et `--exit-on-error` a été donné.
- `91` : _Maxima_ a posé une question à laquelle aucune réponse scriptée
  n’existe.
- `92` : le fichier indiqué sur la ligne de commande n’a pas pu être ouvert.
- `93` : l’enregistrement de la feuille de travail a échoué.
- `94` : les données d’une image de la feuille de travail n’ont pas pu être
  chargées.
- `95` : une image de la feuille de travail n’a pas pu être décodée (vérifié
  seulement avec `--debug`).
- `96` : `--screenshot` n’a pas pu afficher ou enregistrer ce qui lui était
  demandé.
- `97` : `--export` n’a pas pu écrire un fichier, ou ne connaît pas le
  format que son nom demande.

______________________________________________________________________

# À propos du logiciiel et des contributions à wxMaxima

wxMaxima est principalement développé en C++ avec le framework
[wxWidgets](https://www.wxwidgets.org), et utilise
[CMake](https://www.cmake.org) comme système de build. Une petite partie est
écrite en Lisp. Si vous maîtrisez ces langages et souhaitez contribuer à ce
projet open source, vous pouvez rejoindre l’équipe sur
[GitHub](https://github.com/wxMaxima-developers/wxmaxima).

Mais les programmeurs ne sont pas les seul·es à pouvoir contribuer ! Vous
pouvez aussi aider à améliorer wxMaxima en améliorant la documentation, en
signalant (ou corrigeant) des bugs, en proposant de nouvelles
fonctionnalités, en traduisant l’interface ou le manuel dans votre langue
(consultez le fichier README.md dans le [dossier
locales](https://github.com/wxMaxima-developers/wxmaxima/tree/main/locales)
pour savoir comment procéder).

Ou répondre aux questions d'autres utilisateurs sur le forum de discussion.

Le code source de wxMaxima est documenté avec Doxygen, disponible
[ici](https://wxmaxima-developers.github.io/wxmaxima/Doxygen-documentation/).

Le programme est quasi complet : hormis les bibliothèques système (et la
bibliothèque wxWidgets), il ne nécessite aucune dépendance externe (comme
des fichiers graphiques ou le logiciel Lisp.   Les éléments comme le fichier
( `wxmathML.lisp`) sont intégrés directement dans l'exécutable.

Si vous êtes développeur et que vous souhaitez tester une version modifiée du fichier `wxmathML.lisp`  sans tout recompiler, vous pouvez utiliser l'option en ligne de commande : `--wxmathml-lisp=<chemin>` pour spécifier un autre fichier Lisp à la place de celui intégré à la version actuelle.
