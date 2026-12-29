# Användarhandbok för wxMaxima

WxMaxima är ett grafiskt användargränssnitt (GUI) för datoralgebrasystemet
(CAS) _Maxima_. WxMaxima ger tillgång till alla funktioner i _Maxima_ och
erbjuder dessutom praktiska guider för de vanligaste funktionerna. Den här
handboken beskriver några av de egenskaper som gör wxMaxima till ett av de
populäraste grafiska gränssnitten för _Maxima_.

![wxMaximas logotyp](./wxMaximaLogo.png){ id=img_wxMaximaLogo }

______________________________________________________________________

# Introduktion till wxMaxima

## _Maxima_ och wxMaxima

Inom öppen källkod delas stora system vanligen upp i mindre projekt som är
lättare för små utvecklargrupper att hantera. Ett CD-brännarprogram består
till exempel av ett kommandoradsverktyg som faktiskt bränner skivan och ett
grafiskt användargränssnitt som låter användaren göra detta utan att lära
sig alla kommandoradsalternativ, eller ens använda kommandoraden. En fördel
är att utvecklingsarbetet för kommandoradsprogrammet kan komma flera program
till nytta. Samma CD-brännarverktyg kan användas som ett tillägg för att
skicka filer till CD i en filhanterare, för en musikspelares funktion för
att bränna CD och för att skriva CD-skivor i ett verktyg för
DVD-säkerhetskopiering. En annan fördel är att uppdelningen av en stor
uppgift i mindre delar gör det möjligt att erbjuda flera användargränssnitt
till samma program.

Ett datoralgebrasystem (CAS) som _Maxima_ passar in i detta upplägg. Ett CAS
kan tillhandahålla logiken i en kalkylator med godtycklig precision eller
automatiskt omforma formler i bakgrunden i ett större system, till exempel
[Sage](https://www.sagemath.org/). Det kan också användas direkt som ett
fristående system. _Maxima_ kan användas via kommandoraden. Ofta är dock ett
gränssnitt som _wxMaxima_ ett effektivare sätt att använda programvaran,
särskilt för nybörjare.

### _Maxima_

_Maxima_ är ett fullfjädrat datoralgebrasystem (CAS). Ett CAS är ett program
som kan lösa matematiska problem genom att omforma formler och hitta en
formel som löser problemet, i stället för att bara ange ett numeriskt
resultat. _Maxima_ kan alltså fungera som en kalkylator som ger numeriska
representationer av variabler och kan även ge analytiska lösningar. Dessutom
erbjuder programmet olika numeriska analysmetoder för ekvationer och
ekvationssystem som inte kan lösas analytiskt.

![Skärmbild av Maxima på kommandoraden](./maxima_screenshot.png){
id=img_maxima_screenshot }

Omfattande dokumentation för _Maxima_ finns [på internet](https://maxima.sourceforge.io/documentation.html). En del av dokumentationen finns även i wxMaximas hjälpmeny. När du trycker på hjälptangenten, vanligen <kbd>F1</kbd>, går _wxMaxima_ automatiskt till sidan i _Maxima_-handboken för kommandot vid markören.

### WxMaxima

_WxMaxima_ is a graphical user interface that provides the full
functionality and flexibility of _Maxima_. WxMaxima offers users a graphical
display and many features that make working with _Maxima_ easier. For
example _wxMaxima_ allows one to export any cell’s contents (or, if that is
needed, any part of a formula, as well) as text, as LaTeX or as MathML
specification at a simple right-click. Indeed, an entire workbook can be
exported, either as a HTML file, as a LaTeX file or as a Typst
file. Documentation for _wxMaxima_, including workbooks to illustrate
aspects of its use, is online at the _wxMaxima_ [help
site](https://wxMaxima-developers.github.io/wxmaxima/help.html), as well as
via the help menu.

![wxMaximas fönster](./wxMaximaWindow.png){ id=img_wxMaximaWindow }

Beräkningar som anges i _wxMaxima_ utförs i bakgrunden av
kommandoradsverktyget _Maxima_.

## Grunderna i arbetsböcker

Mycket i _wxMaxima_ är självförklarande, men vissa detaljer kräver
uppmärksamhet. På [den här
webbplatsen](https://wxMaxima-developers.github.io/wxmaxima/help.html) finns
ett antal arbetsböcker som behandlar olika delar av _wxMaxima_. Genom att
arbeta igenom några av dem, särskilt "10 minute _(wx)Maxima_ tutorial", blir
du mer bekant med både _Maxima_ och hur du använder _wxMaxima_ för att
arbeta med det. Den här handboken fokuserar på sådant i _wxMaxima_ som inte
är självklart och kanske inte behandlas i materialet på nätet.

### Arbetsboksmodellen

En av få saker som inte följer vanliga konventioner i _wxMaxima_ är att data
för _Maxima_ ordnas i celler som beräknas, alltså skickas till _Maxima_,
först när användaren begär det. När en cell beräknas körs alla kommandon i
just den cellen i en följd. Detta är inte helt exakt: du kan även markera
flera intilliggande celler och beräkna dem tillsammans, eller låta _Maxima_
beräkna alla celler i en arbetsbok i ett enda steg. _WxMaximas_ sätt att
skicka kommandon för körning kan verka ovant till en början. Det förenklar
dock arbetet med stora dokument avsevärt, eftersom varje ändring då inte
behöver utlösa en fullständig omberäkning av dokumentet. Det är också mycket
praktiskt vid felsökning.

När du skriver i _wxMaxima_ skapas automatiskt en ny cell i
arbetsbladet. Celltypen kan väljas i verktygsfältet. Om du skapar en kodcell
kan den skickas till _Maxima_, varefter beräkningsresultatet visas under
koden. Två sådana kommandon visas nedan.

![Inmatnings- och utdatacell](./InputCell.png){ id=img_InputCell }

När innehållet i en inmatningscell beräknas ger _Maxima_ inmatningen en
etikett som kan användas för att referera till den senare i
_wxMaxima_-sessionen. Etiketten visas som standard i rött och känns igen på
`%i`. Utdata från _Maxima_ får också en etikett, som börjar med `%o` och som
normalt är dold om användaren inte ger resultatet ett namn. I så fall visas
som standard den användardefinierade etiketten. Den automatiskt skapade
`%o`-etiketten går fortfarande att använda.

Utöver inmatningsceller erbjuder _wxMaxima_ textceller för dokumentation,
bildceller, titelceller, kapitelceller och avsnittsceller. Varje cell har en
egen ångrahistorik, vilket gör det lätt att felsöka genom att ändra värden i
flera celler och sedan stegvis ångra onödiga ändringar. Arbetsbladet har
dessutom en gemensam ångrahistorik för redigering, tillägg och borttagning
av celler.

Bilden nedan visar olika celltyper: titelceller, avsnittsceller,
underavsnittsceller, textceller, inmatnings- och utdataceller samt
bildceller.

![Exempel på olika celler i wxMaxima](./cell-example.png){
id=img_cell-example }

### Celler

Arbetsbladet är indelat i celler. WxMaxima har följande celltyper:

- Matematikceller med en eller flera rader indata för _Maxima_.
- Utdata eller en fråga från _Maxima_.
- Bildceller.
- Textceller som exempelvis kan användas för dokumentation.
- En titel, ett avsnitt eller ett underavsnitt. Det finns sex olika
  rubriknivåer.
- Sidbrytningar.

När du skriver i _wxMaxima_ skapas som standard en matematikcell
automatiskt. Andra celltyper kan skapas med menyn Cell, kortkommandona i
menyn eller listrutan i verktygsfältet. När en cell av en annan typ än
matematik har skapats tolkas det du skriver som text.

En
[kommentar](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#Comments)
i C-stil kan ingå i en matematikcell på följande sätt: `/* This comment will
be ignored by Maxima */`

"`/*`" markerar kommentarens början och "`*/`" dess slut.

### Vågräta och lodräta markörer

Om du försöker markera en hel mening i en ordbehandlare brukar programmet
utöka markeringen så att den börjar och slutar vid ordgränser. På liknande
sätt utökar _wxMaxima_ markeringen till hela celler när du markerar fler än
en cell.

Det som skiljer sig från det vanliga är att _wxMaxima_ ger flexibilitet vid
dra och släpp genom att använda två markörtyper. Programmet växlar
automatiskt mellan dem efter behov:

- Markören visas vågrätt när du flyttar den till mellanrummet mellan två
  celler eller klickar där.
- En lodrät markör används inne i en cell. Den aktiveras när du flyttar
  markören in i en cell med musen eller piltangenterna och fungerar ungefär
  som markören i en textredigerare.

När du startar wxMaxima syns bara den blinkande vågräta markören. Om du börjar skriva skapas automatiskt en matematikcell och markören blir en vanlig lodrät markör. En högerpil visas som prompt. När matematikcellen har beräknats med <kbd>CTRL</kbd>+<kbd>ENTER</kbd> visas etiketter, till exempel `(%i1)` och `(%o1)`.

![(Blinkande) vågrät markör efter start av
wxMaxima](./horizontal-cursor-only.png){ id=img_horizontal_cursor_only }

När du börjar skapa arbetsbladet kanske du vill välja en annan celltyp i
menyn "Cell", till exempel en titelcell eller en textcell som beskriver vad
du ska göra.

The cell the cursor is in can be turned into another type with the keyboard: <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>1</kbd> makes it a text cell, <kbd>2</kbd> to <kbd>7</kbd> make it a title, section, subsection, subsubsection, heading 5 or heading 6, the same numbers that insert these cells with <kbd>CTRL</kbd> alone, and <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>ESC</kbd> makes it a code cell.

När du rör dig mellan cellerna syns också den blinkande vågräta markören där
du kan infoga en cell i arbetsbladet. Börja skriva en formel för att infoga
en matematikcell eller välj en annan celltyp i menyn.

![(Blinkande) vågrät markör mellan
celler](./horizontal-cursor-between-cells.png){
id=img_horizontal_cursor_between_cells }

### Skicka celler till Maxima

Kommandot i en kodcell körs när du trycker på <kbd>CTRL</kbd>+<kbd>ENTER</kbd>, <kbd>SHIFT</kbd>+<kbd>ENTER</kbd> eller <kbd>ENTER</kbd> på det numeriska tangentbordet. Som standard kör _wxMaxima_ kommandon med <kbd>CTRL</kbd>+<kbd>ENTER</kbd> eller <kbd>SHIFT</kbd>+<kbd>ENTER</kbd>, men du kan ställa in programmet så att <kbd>ENTER</kbd> används.

![Typing a command into a new cell and sending it to Maxima with
SHIFT+ENTER](./EvaluateCell.png){ id=img_EvaluateCell }

### Automatisk komplettering av kommandon

_WxMaxima_ har automatisk komplettering som aktiveras via menyn Cell/Komplettera ord eller med <kbd>CTRL</kbd>+<kbd>SPACE</kbd>. Kompletteringen anpassas efter sammanhanget. Om du till exempel aktiverar den i en enhetsangivelse för ezUnits visas en lista med lämpliga enheter.

![ezUnits](./ezUnits.png){ id=img_ezUnits }

Utöver att komplettera filnamn, enhetsnamn och det aktuella kommando- eller variabelnamnet kan kompletteringsfunktionen visa mallar för de flesta kommandon. Mallarna anger typen och betydelsen för de parametrar som kommandot förväntar sig. Aktivera funktionen med <kbd>SHIFT</kbd>+<kbd>CTRL</kbd>+<kbd>SPACE</kbd> eller motsvarande menyval, Cell/Visa mall.

#### Grekiska tecken

Datorer lagrade traditionellt tecken som 8-bitarsvärden. Det ger plats för
högst 256 olika tecken. Bokstäver, siffror och styrtecken, till exempel
överföringsslut, strängslut samt linjer och hörn för menyrektanglar, för
nästan vilket enskilt språk som helst ryms inom denna gräns.

De teckentabeller med 256 tecken som har valts för de flesta länder saknar
dock bland annat grekiska bokstäver, som används ofta i matematik. För att
övervinna sådana begränsningar skapades
[Unicode](https://home.unicode.org/), en kodning som låter engelsk text
fungera som vanligt men gör betydligt fler än 256 tecken tillgängliga.

_Maxima_ tillåter Unicode om programmet har byggts med en Lisp-kompilator
som antingen stöder Unicode eller inte tar hänsyn till
teckenkodningen. Åtminstone ett av dessa villkor är sannolikt
uppfyllt. _WxMaxima_ har ett sätt att mata in grekiska tecken med
tangentbordet:

- Du kan mata in en grekisk bokstav genom att trycka på <kbd>ESC</kbd> och
  börja skriva bokstavens namn.
- Du kan också trycka på <kbd>ESC</kbd>, en bokstav (två för omikron) och
  sedan <kbd>ESC</kbd> igen. Då stöds följande tangenter:

| tangent | Grekisk bokstav | tangent | Grekisk bokstav | tangent | Grekisk bokstav |
| :-: | :----------: | :-: | :----------: | :-: | :----------: |
|  a  |     alfa     |  i  |     jota     |  r  |     rho      |
|  b  |     beta     |  k  |    kappa     |  s  |    sigma     |
|  g  |    gamma     |  l  |    lambda    |  t  |     tau      |
|  d  |    delta     |  m  |      my      |  u  |   ypsilon    |
|  e  |   epsilon    |  n  |      ny      |  f  |     fi       |
|  z  |     zeta     |  x  |      xi      |  c  |     chi      |
|  h  |     eta      | om  |   omikron    |  y  |     psi      |
|  q  |    theta     |  p  |      pi      |  o  |    omega     |
|  A  |     Alfa     |  I  |     Jota     |  R  |     Rho      |
|  B  |     Beta     |  K  |    Kappa     |  S  |    Sigma     |
|  G  |    Gamma     |  L  |    Lambda    |  T  |     Tau      |
|  D  |    Delta     |  M  |      My      |  U  |   Ypsilon    |
|  E  |   Epsilon    |  N  |      Ny      |  P  |     Fi       |
|  Z  |     Zeta     |  X  |      Xi      |  C  |     Chi      |
|  H  |     Eta      | Om  |   Omikron    |  Y  |     Psi      |
|  T  |    Theta     |  P  |      Pi      |  O  |    Omega     |

Du kan också använda sidopanelen "Grekiska bokstäver" för att mata in
grekiska bokstäver.

##### Observera: förväxlingsbara tecken

Flera latinska bokstäver liknar grekiska bokstäver, till exempel latinskt
"A" och grekiskt "alfa". Trots att de ser likadana ut är de olika
Unicode-tecken med olika kodpunkter (nummer).

Det kan orsaka problem om du tilldelar variabeln A ett värde och senare
använder grekiskt alfa för att göra något med variabeln, särskilt i
utskrifter. Även den grekiska bokstaven my, som används som prefix för
mikro, har två olika Unicode-kodpunkter.

Sidopanelen "Grekiska bokstäver" har därför ett alternativ för att göra
förväxlingsbara tecken otillgängliga. Du kan ändra detta i högerklicksmenyn.

På samma sätt kan du mata in vissa andra matematiska symboler:

| tangenter      | matematisk symbol                                     |
| -------------- | ----------------------------------------------------- |
| hbar           | Plancks konstant: h med ett vågrätt streck ovanför     |
| Hbar           | H med ett vågrätt streck ovanför                       |
| 2              | i kvadrat                                             |
| 3              | upphöjt till tre                                      |
| /2             | 1/2                                                   |
| partial        | tecken för partiell derivata (d i dx/dt)               |
| integral       | integraltecken                                        |
| sq             | kvadratrot                                            |
| ii             | imaginär                                              |
| ee             | element                                               |
| in             | i                                                     |
| impl implies   | medför                                                |
| inf            | oändlighet                                            |
| empty          | tom                                                   |
| TB             | stor triangel åt höger                                |
| tb             | liten triangel åt höger                               |
| and            | och                                                   |
| or             | eller                                                 |
| xor            | xor                                                   |
| nand           | nand                                                  |
| nor            | nor                                                   |
| equiv          | ekvivalent med                                        |
| not            | inte                                                  |
| union          | union                                                 |
| inter          | snitt                                                 |
| subseteq       | delmängd av eller lika med                             |
| subset         | äkta delmängd                                         |
| notsubseteq    | inte delmängd av eller lika med                        |
| notsubset      | inte äkta delmängd                                    |
| approx         | ungefär lika med                                      |
| propto         | proportionell mot                                     |
| neq != /= or # | inte lika med                                         |
| +/- or pm      | plus/minus-tecken                                     |
| \<= or leq     | mindre än eller lika med                              |
| >= or geq      | större än eller lika med                              |
| \<\< or ll     | mycket mindre än                                      |
| >> or gg       | mycket större än                                      |
| qed            | bevisets slut                                         |
| nabla          | nablaoperator                                         |
| sum            | summatecken                                           |
| prod           | produkttecken                                         |
| exists         | tecken för det finns                                  |
| nexists        | tecken för det finns inte                             |
| parallel       | parallelltecken                                       |
| perp           | tecken för vinkelrät                                  |
| leadsto        | tecken för leder till                                 |
| ->             | högerpil                                              |
| -->            | lång högerpil                                         |

Du kan också använda sidopanelen "Symboler" för att mata in dessa
matematiska symboler.

Om en symbol saknas i listan kan du mata in valfria Unicode-tecken genom att trycka på <kbd>ESC</kbd> \[tecknets nummer (hexadecimalt)\] <kbd>ESC</kbd>. Sidopanelen "Symboler" har även en högerklicksmeny som visar en lista över alla tillgängliga Unicode-symboler som kan läggas till i panelen eller arbetsbladet.

<kbd>ESC</kbd><kbd>6</kbd><kbd>1</kbd><kbd>ESC</kbd> ger alltså ett `a`. Medan du skriver talet visar symbollistan vilket tecken det motsvarar och tecknets Unicode-namn.

Om talet också är början på ett symbolnamn (`be` kan vara början på `beta` eller tecknet ¾ med talet `be`) har namnet företräde. Ett inledande `0` eller `u+` anger att det är ett tal: både <kbd>ESC</kbd>`u+be`<kbd>ESC</kbd> och <kbd>ESC</kbd>`00be`<kbd>ESC</kbd> ger ett `¾`.

En bokstav med ett diakritiskt tecken som saknar ett eget tecken i Unicode, till exempel ett t med ett streck ovanför, skrivs som en bokstav följd av ett ”kombinerande” diakritiskt tecken: <kbd>t</kbd><kbd>ESC</kbd><kbd>3</kbd><kbd>0</kbd><kbd>4</kbd><kbd>ESC</kbd> ger `t̄`, som _Maxima_ behandlar som vilket annat variabelnamn som helst.

Symboler som används ofta kan läggas till i sidopanelen ”Symboler” på fliken ”Alternativ” i inställningsdialogen (Redigera -> Inställningar). Där kan de också tilldelas en tangentgenväg. En bokstav med diakritiska tecken räknas där som en symbol och får en knapp. Även de grekiska bokstäverna och de symboler som redan visas i sidopanelerna kan tilldelas tangentgenvägar där, eller genom att högerklicka på deras knappar i sidopanelen. En tangentgenväg måste innehålla <kbd>Ctrl</kbd> eller <kbd>Alt</kbd>, eller vara en funktionstangent, och skriver sin symbol när arbetsbladet har tangentbordsfokus. Inställningsdialogen varnar om ett menyalternativ redan använder samma tangenter.

Observera att de flesta av dessa symboler, med de logiska symbolerna som
viktiga undantag, inte har någon särskild betydelse i _Maxima_ och därför
tolkas som vanliga tecken. Om _Maxima_ har byggts med en Lisp-miljö som inte
stöder Unicode-tecken kan de orsaka ett felmeddelande.

Det valda typsnittet kanske saknar exempelvis grekiska tecken eller matematiska symboler. Då kan dessa inte visas.
Välj andra typsnitt via Redigera -> Inställningar -> Stil för att lösa problemet.

### Ersättning av Unicode-tecken

wxMaxima ersätter flera Unicode-tecken med motsvarande Maxima-uttryck, till exempel `²` med `^2`, `³` med `^3`, `≠` med `#` och `≤` med `<=`.

Unicode-tecken som motsvarar Maxima-namn definieras i stället som alias för
dessa namn i _Maxima_ när wxMaxima startar _Maxima_: `π` för `%pi`, `ⅈ` för
`%i`, `ⅇ` för `%e`, `∞` för `inf`, det matematiska sigmatecknet (som inte är
samma Unicode-tecken som motsvarande grekiska bokstav) för `sum`, `∏` för
`product`, `∫` för `integrate`, kvadratrotstecknet för `sqrt` samt `⋀`, `⋁`,
`⊻`, `⊼`, `⊽`, `⇒`, `⇔` och `¬` för `and`, `or`, `xor`, `nand`, `nor`,
`implies`, `equiv` och `not`. Det innebär att de även fungerar i filer som
läses in med `batch()` eller `load()`, och att `aliases` listar namnen de
motsvarar. Eftersom _Maxima_ läser dessa tecken som bokstäver måste de
skiljas från angränsande namn med blanksteg i en sådan fil: `a⋀b` är ett
variabelnamn, medan `a ⋀ b` betyder `a and b`. I en inmatningscell lägger
wxMaxima automatiskt till dessa blanksteg. Programmet sätter också
parenteser runt ett tal eller en variabel som följer direkt efter
kvadratrotstecknet, så `√2` betyder `sqrt(2)`.

Unicode kodar flera vanliga bråk som en enda kodpunkt: `¼, ½, ¾, ⅐, ⅑, ⅒, ⅓,
⅔, ⅕, ⅖, ⅗, ⅘, ⅙, ⅚, ⅛, ⅜, ⅝, ⅞`

wxMaxima ersätter dem med deras Maxima-representationer, till exempel
`(1/4)`, innan indata skickas till Maxima. Det finns även `⅟`, som ersätts
med `1/`, och `↉`, som används i baseboll och ersätts med `(0/3)`.

Vi rekommenderar att du använder **Maxima-kod** i stället för dessa
Unicode-tecken i inmatningsceller. Dels kanske typsnittet för
matematikinmatning saknar tecknen, dels brukar ett dokument sparat som `wxm`
kunna läsas av Maxima på kommandoraden, där dessa ersättningar inte
görs. Tecknen kan dock förekomma om du kopierar och klistrar in en formel
från ett annat dokument.

### Sidopaneler

Via sidopanelerna får du tillgång till genvägar till de viktigaste
_Maxima_-kommandona, en innehållsförteckning, felsökningsmeddelanden och
historik över de senaste kommandona. Du kan aktivera panelerna i menyn
"Visa". Alla paneler kan flyttas till andra platser i eller utanför
_wxMaxima_-fönstret. En annan praktisk panel låter dig mata in grekiska
bokstäver med musen.

![Exempel på olika sidopaneler](./SidePanes.png){ id=img_SidePanes }

I sidopanelen "Innehållsförteckning" kan du höja eller sänka en rubriknivå
genom att högerklicka på rubriken och välja nästa högre eller lägre
rubriktyp.

![Höj eller sänk rubriknivåer i innehållsförteckningens
sidopanel](./Sidepane-TOC-convert-headings.png){
id=Sidepane-TOC-convert-headings }

### MathML-utdata

Flera ordbehandlare och liknande program känner igen
[MathML](https://www.w3.org/Math/) och infogar det automatiskt som en
redigerbar tvådimensionell ekvation. Andra, till exempel LibreOffice, har en
ekvationsredigerare med en funktion för att importera MathML från
urklipp. Ytterligare andra stöder RTF-matematik. _WxMaxima_ erbjuder därför
flera alternativ i högerklicksmenyn.

### Klistra in LaTeX- eller MathML-formler

**Redigera → Klistra in LaTeX/MathML som Maxima-kod** (finns också i högerklicksmenyn) omvandlar en formel från urklipp till ett _Maxima_-kommando, till exempel en formel som kopierats från en artikel, en webbsida eller en ekvationsredigerare. LaTeX kan ha `$…$`, `\(…\)` eller `\[…\]` runt sig, men behöver inte ha det, så `\int_0^1 \frac{\sin x}{x}\,dx` blir `integrate(sin(x)/x,x,0,1)`. Kommandot infogas vid markören eller i en ny kodcell. MathML som klistras in i en kodcell med det vanliga kommandot **Klistra in** omvandlas på samma sätt, eftersom XML-koden inte är vad man vill ha i en kodcell. Om MathML som kopierats med **Kopiera som MathML** klistras in igen blir resultatet det ursprungliga kommandot: _wxMaxima_ lägger till det i MathML-koden som en annotation.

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

### Stöd för Markdown

_WxMaxima_ stöder vissa vanliga
[Markdown](https://en.wikipedia.org/wiki/Markdown)-konventioner som inte
krockar med matematisk notation. Ett exempel är punktlistor.

```text
Vanlig text
 * En punkt på indragsnivå 1
 * En annan punkt på indragsnivå 1
   * En punkt på andra indragsnivån
   * En andra punkt på andra indragsnivån
 * En tredje punkt på första indragsnivån
Vanlig text
```

_WxMaxima_ känner igen text som börjar med `>` som blockcitat:

```text
Vanlig text
> citat citat citat citat
> citat citat citat citat
> citat citat citat citat
Vanlig text
```

_WxMaximas_ TeX- och HTML-export känner också igen `=>` och ersätter det med motsvarande Unicode-tecken:

```text
cogito => sum.
```

Andra symboler som HTML- och TeX-exporten känner igen är `<=` och `>=` för jämförelser, en dubbelriktad dubbelpil (`<=>`), enkla pilar (`<->`, `->` och `<-`) samt `+/-` för plus/minus-tecknet. Vid TeX-export känns även `<<` och `>>` igen.

### Länkar i textceller

En webbadress i en textcell som börjar med `http://`, `https://` eller `mailto:` visas som en länk. Eftersom ett klick i en textcell placerar markören där, öppnar du en länk genom att <kbd>CTRL</kbd>+klicka på den (<kbd>CMD</kbd>+klicka på macOS) eller genom att högerklicka och välja ”Öppna länk”. När du håller pekaren över länken visas vart den leder. Vid HTML-export skapas en länk och vid TeX-export en `\url{}`. Länkar känns alltid igen utifrån själva texten, så ingen information om dem sparas i filen.

Länkar i kommentarer i en kodcell (`/* ... */`) fungerar på samma sätt. På
andra ställen i koden, till exempel i en sträng, är en adress Maxima-syntax
och ingen länk.

Detsamma gäller webbadresser i _Maximas_ utdata, till exempel i en sträng som skrivs ut med `print("See https://wxmaxima-developers.github.io/wxmaxima/")`: <kbd>CTRL</kbd>+klicka på adressen eller välj ”Öppna länk” i dess snabbmeny för att öppna den. Ett vanligt klick markerar fortfarande utdata.

### Fet, kursiv, understruken och genomstruken text

Text i en textcell, en titel eller en avsnittsrubrik kan göras fet, kursiv,
understruken eller genomstruken. Markera texten och tryck på motsvarande
knapp i verktygsfältet. Tryck på knappen igen för att ta bort formateringen
från markeringen. Om inget är markerat aktiverar eller inaktiverar knappen
formateringen för den text som skrivs härnäst. Knapparna kan döljas genom
att högerklicka på verktygsfältet och avmarkera ”Knappar för
textformatering”. Kodceller kan inte formateras: deras färger visar redan
kodens syntax.

Knapparna för upphöjd och nedsänkt text fungerar på samma sätt: de gör
texten mindre och höjer eller sänker den i förhållande till baslinjen, som i
E = mc² eller H₂O. Ett tecken kan inte vara både upphöjt och nedsänkt, så
när det ena aktiveras inaktiveras det andra. En rad som innehåller upphöjd
eller nedsänkt text, eller ett tecken som är högre än typsnittets vanliga
tecken, till exempel en emoji, får så mycket extra utrymme som behövs.

The "Text color" button colors text the same way. Its arrow opens a menu of
colors, "Other color..." for any color, and "Automatic", which gives the
text the color of the cell's style back; the button itself then applies the
color chosen last. Text in "Automatic" follows the switch between light and
dark mode, while a chosen color stays as it is, so a dark color can be hard
to read on a dark background. Older versions of wxMaxima show colored text
in its normal color.

Formateringen sparas i `.wxmx`-filer. Äldre versioner av _wxMaxima_ öppnar
sådana filer utan formateringen men behåller all text. `.wxm`-filer,
exporter och urklipp innehåller texten utan formatering.

### Attached files

**Cell → Attach File...** attaches a file of any kind -- a PDF, a spreadsheet, measured data -- to the worksheet, as a cell of its own after the cursor. The file is saved inside the `.wxmx` file, so it travels with the worksheet. Double-clicking the attachment opens it with the program your system uses for its type; right-clicking it offers "Open Attachment" and "Save Attachment As...". Files that might be programs or scripts (`.exe`, `.sh`, `.js`, macro-enabled Office files, disk images, files without an extension, ...) are not opened, only saved, as a worksheet can come from anybody. On Windows, a file opened or saved from a downloaded worksheet keeps the mark that it came from the internet, so e.g. Office still opens it in Protected View. Text typed into the line below the attachment is its caption.

Dropping a file onto the worksheet attaches it, too, at the place it was dropped. Worksheets (`.wxm`, `.wxmx`, `.mac`) dropped there are opened instead, and images (`.png`, `.jpg`, `.gif`, `.svg`, ...) become image cells. An animated GIF or animated PNG (APNG) becomes an animation. An animation plays all its frames at one speed, so an APNG frame that is meant to show longer than the others is repeated. Holding <kbd>Ctrl</kbd> (<kbd>Cmd</kbd> on macOS) while dropping attaches every file, those included; holding <kbd>Shift</kbd> inserts the file's name as text, which is also what dropping a `.txt` file does.

Dragging files with the right mouse button instead shows a menu when they
are dropped, which asks whether to attach them, insert their names, or -- if
they all are worksheets or all images -- open them or insert them as
images. Whether this works depends on the program the files are dragged from
and on the system: Windows' Explorer drags with the right button, but on
macOS and under Wayland the keys above are the way to choose.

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

Older versions of _wxMaxima_ (26.12 and before) open such a worksheet and
show a text cell instead of the attachment, which names the file and says
that it cannot be opened there. If such a version saves the worksheet, the
file is lost and only that text remains; to warn about this, they say the
worksheet "was saved using a newer version of wxMaxima" when opening
it. `.wxm` and `.mac` files cannot contain the file at all: they get the
same text, as a comment. The HTML export contains the file as a link that
downloads it; the other exports only name it.

### Kortkommandon

De flesta kortkommandon visas i respektive meny. Eftersom de hämtas från
menytexten kan de anpassas i översättningen av _wxMaxima_ efter det lokala
tangentbordet. Därför dokumenterar vi dem inte här. Några kortkommandon
eller alternativa kortkommandon visas dock inte i menyerna:

- <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>DELETE</kbd> tar bort en hel cell.
- <kbd>CTRL</kbd>+<kbd>TAB</kbd> eller
  <kbd>CTRL</kbd>+<kbd>SHIFT</kbd>+<kbd>TAB</kbd> aktiverar automatisk
  komplettering.
- <kbd>SHIFT</kbd>+<kbd>SPACE</kbd> infogar ett fast blanksteg.

Any menu entry can be given a keyboard shortcut of your own, or have its shortcut taken away, in the "Keyboard shortcuts" tab of the configuration dialog (Edit -> Configure): double-click the entry and press the keys. A shortcut has to contain <kbd>Ctrl</kbd> or <kbd>Alt</kbd> or be a function key. Your shortcut wins over one another menu entry had by default, which then loses it, and the menus show it.

### Utforska utdata med tangentbordet

En cells utdata kan markeras och utforskas del för del utan mus:

- <kbd>DOWN</kbd> i slutet av en cells inmatning markerar det första
  resultatet i dess utdata. Ytterligare tryck på <kbd>DOWN</kbd> och
  <kbd>UP</kbd> stegar genom resultaten. Efter det sista resultatet lämnar
  markören cellen. Om du vill att <kbd>DOWN</kbd> ska hoppa över utdata kan
  du aktivera ”Upp-/nedpilar hoppar över utdata” på fliken Arbetsblad i
  inställningsdialogen.
- <kbd>ENTER</kbd> går in i det markerade uttrycket och markerar dess första
  del: uttrycket utan etikett, täljaren i ett bråk, namnet på en funktion,
  det första elementet i en matris med mera. Om markeringen inte har några
  delar öppnar <kbd>ENTER</kbd> en ny inmatningscell med dess innehåll,
  precis som tidigare.
- <kbd>ESCAPE</kbd> markerar det som markeringen ingår i. Från ett helt
  resultat går markören tillbaka till cellens inmatning.
- <kbd>LEFT</kbd> och <kbd>RIGHT</kbd> markerar föregående eller nästa del
  på samma nivå. I en matris flyttar alla fyra piltangenterna markeringen
  mellan elementen.
- <kbd>SHIFT</kbd>+<kbd>LEFT</kbd> och <kbd>SHIFT</kbd>+<kbd>RIGHT</kbd>
  utökar eller minskar markeringen över angränsande delar. I en matris
  utökar <kbd>SHIFT</kbd> tillsammans med valfri piltangent det markerade
  elementet till ett block av element.
- Snabbmenytangenten eller <kbd>SHIFT</kbd>+<kbd>F10</kbd> öppnar
  högerklicksmenyn för markeringen så att den kan kopieras i valfritt
  format.

### Obehandlad TeX vid TeX-export

Om en textcell börjar med `TeX:` innehåller TeX-exporten texten efter
markören `TeX:` ordagrant. Med den funktionen kan du använda TeX-kod i
_wxMaxima_-arbetsboken.

### Typst export

[Typst](https://typst.app) is a typesetting system whose formula syntax is
similar to LaTeX's, but shorter. **File → Export** can write a worksheet as
a Typst (`.typ`) file, and **Edit → Copy as Typst** (also in the right-click
menu) copies the selection: part of an output becomes a formula between `$ …
$`, whole cells become what the export makes of them. The exported document
defines two small functions, `wxinput` and `wxoutput`, that put the prompts
and labels beside the input and the output; changing them changes the look
of every cell. Plots and images are written into a folder named after the
document, with `_img` appended; an animation shows its first frame.

Typst reads a name of several letters as one variable, so names like `abc`
are exported as strings (`"abc"`), which Typst sets upright, and functions
it doesn't know as `op("asinh")`.

## Filformat

Material som skapas under en _wxMaxima_-session kan sparas för senare
användning på tre sätt:

### .mac

`.mac`-filer är vanliga textfiler med _Maxima_-kommandon. De kan läsas med
_Maximas_ kommandon `batch()` eller `load()` eller med menyvalet
Arkiv/Kommandofil i _wxMaxima_.

Ett exempel visas nedan. `Quadratic.mac` definierar en funktion och skapar
sedan ett diagram med `wxdraw2d()`. Därefter skrivs innehållet i filen
`Quadratic.mac` ut och den nydefinierade funktionen `f()` beräknas.

![Läsa in en fil med `batch()`](./BatchImage.png){ id=img_BatchImage }

Observera: Filen `Quadratic.mac` har en vanlig _Maxima_-filändelse (`.mac`),
men kan ändå bara användas som avsett i _wxMaxima_, eftersom `wxdraw2d()` är
ett wxMaxima-tillägg till _Maxima_. Maxima på kommandoraden ignorerar det
okända kommandot `wxdraw2d()` och skriver ut det oförändrat som resultat.

Du kan använda `.mac`-filer för att skapa ett eget makrobibliotek. De
innehåller dock inte tillräckligt med strukturinformation för att kunna
läsas tillbaka som en _wxMaxima_-session.

### .wxm

`.wxm`-filer innehåller arbetsbladet utan _Maximas_ utdata. I Maxima-versioner >5.38 kan de läsas med funktionen `load()`, precis som .mac-filer. Nästan, åtminstone: frågor som `asksign(x)` är problematiska eftersom svaret skrivs i `.wxm`-filen för att kunna föreslås efter inläsning, men Maxima kan inte beräkna det.
Du kan förhindra att Maxima ställer frågor genom att använda `assume()` för att ange de egenskaper som Maxima behöver känna till.

Med detta textformat är det ibland oundvikligt att arbetsblad som använder
nya funktioner inte är bakåtkompatibla med äldre versioner av _wxMaxima_.

#### Filformatet för wxm-filer

Det är en vanlig textfil, som kan öppnas i en textredigerare, där
cellinnehållet avgränsas av särskilda Maxima-kommentarer.

Filen börjar med följande kommentar:

```maxima
/* [wxMaxima batch file version 1] [ DO NOT EDIT BY HAND! ]*/
/* [ Created with wxMaxima version 24.02.2_DevelopmentSnapshot ] */
```

Därefter följer cellerna, kodade som Maxima-kommentarer, till exempel en
avsnittscell:

```maxima
/* [wxMaxima: section start ]
Title of the section
   [wxMaxima: section end   ] */
```

eller (i en matematikcell är indata förstås *inte* bortkommenterade; utdata
sparas inte i en `wxm`-fil):

```maxima
/* [wxMaxima: input   start ] */
f(x):=x^2+1$
f(2);
/* [wxMaxima: input   end   ] */
```

Bilder är [Base64-kodade](https://en.wikipedia.org/wiki/Base64) och har
bildtypen på första raden:

```maxima
/* [wxMaxima: image   start ]
jpg
[very chaotic looking character sequence]
   [wxMaxima: image   end   ] */
```

En sidbrytning består bara av en rad med:

```maxima
/* [wxMaxima: page break    ] */
```

Hopfällda celler markeras med:

```maxima
/* [wxMaxima: fold    start ] */
...
/* [wxMaxima: fold    end   ] */
```

### .wxmx

Detta XML-baserade filformat sparar hela arbetsbladet, inklusive zoomfaktor
och bevakningslista. Det är det rekommenderade filformatet.

#### Filformatet för wxmx-filer

En `wxmx`-fil ser ut att ha ett binärt format, men kan hanteras med verktyg
som finns i operativsystemet. Det är en zip-fil som kan packas upp med
`unzip`. Du kan behöva byta namn på filen först så att operativsystemets
uppackningsprogram känner igen den. Vi använder inte
komprimeringsfunktionen, utan bara möjligheten att samla flera filer i
en. Bilderna är redan komprimerade och resten är vanlig text, som oftast tar
betydligt mindre plats än stora infogade bilder.

Filen innehåller följande:

- `mimetype`: filen innehåller MIME-typen för wxMaxima-filer:
  `text/x-wxmathml`
- `format.txt`: en kort beskrivning av wxMaxima och filformatet wxmx
- Bilder, till exempel png och jpeg: inbäddade diagram skapade i
  wxMaxima-sessionen och infogade bilder.
- `attachments/`: files attached to the worksheet (see "Attached files"),
  each in a folder of its own, under its original name.
- `content.xml`: ett XML-dokument som innehåller dokumentets olika celler i
  XML-format.

Om något går fel kan du alltså packa upp ett wxMaxima-dokument, vid behov
efter att ha bytt filändelse till `zip`, redigera `content.xml` med en
textredigerare eller ersätta en skadad bild, packa ihop filerna igen och
byta filändelsen från `zip` tillbaka till `wxmx`. Då får du en ändrad
`wxmx`-fil.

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

## Inställningsalternativ

För vissa vanliga inställningsvariabler erbjuder _wxMaxima_ två sätt att
ändra värden:

- I inställningsdialogrutan nedan kan du ändra standardvärdena för både den
  aktuella sessionen och kommande sessioner.
- Värdena för de flesta inställningsvariabler kan också ändras enbart för
  den aktuella sessionen genom att skriva över dem från arbetsbladet, som
  nedan.

![Inställningar för wxMaxima 1](./wxMaxima_configuration_001.png){
id=img_wxMaxima_configuration_001 }

### Show labels

The **Show labels** option in **Edit → Configure → Worksheet** controls the
labels shown beside input and output lines. Maxima's automatic labels look
like `(%i1)` and `(%o1)`. If a command starts with a descriptive name
followed by `:`, for example `expr: a*x^2+b*x+c;`, wxMaxima can show that
name as a user-defined label instead.

The available choices are:

- **Automatic labels (%i1, %o1,...):** always show Maxima's automatic
  labels.
- **User-defined labels if available:** show a descriptive name when the
  input provides one and an automatic label otherwise.
- **Only user-defined labels:** show labels derived from input variable
  names, not automatic labels.
- **Never:** hide input and output labels.

To restore the standard Maxima worksheet prompts after using user-defined
labels, select **Automatic labels (%i1, %o1,...)**.

### Standardbildfrekvens för animeringar

Bildfrekvensen för nya animeringar lagras i variabeln
`wxanimate_framerate`. Det ursprungliga värdet på variabeln i ett nytt
arbetsblad kan ändras i inställningsdialogrutan.

### Standardstorlek på diagram i nya _Maxima_-sessioner

Efter nästa start skapas diagram som bäddas in i arbetsbladet med denna
storlek, om inte _Maxima_ ändrar värdet på `wxplot_size`.

För att ange storleken på bara ett enskilt diagram kan du använda följande
notation, som ändrar en variabels värde endast för ett kommando:

```maxima
wxdraw2d(
   explicit(
       x^2,
       x,-5,5
   )
), wxplot_size=[480,480]$
```

### Matcha parenteser i textfält

Alternativet aktiverar två funktioner:

- Om du skriver en öppnande parentes, hakparentes eller ett dubbelt
  citattecken infogar _wxMaxima_ automatiskt det avslutande tecknet efter
  det.
- I en kodcell avslutas en kommentar som inleds med `/*` av ett automatiskt
  infogat `*/`. Om du skriver `*/` framför det flyttas markören i stället
  förbi det.
- Om text är markerad när du trycker på någon av dessa tangenter omsluts den
  markerade texten av de matchande tecknen.

### Spara inte arbetsbladet automatiskt

Om detta alternativ är valt skrivs arbetsbladets fil över bara på
användarens begäran. Vid en krasch, ett strömavbrott eller liknande finns
ändå en aktuell säkerhetskopia i den temporära katalogen.

Om alternativet inte är valt fungerar _wxMaxima_ mer som en modern mobilapp:

- Filer sparas automatiskt när programmet avslutas.
- Dessutom sparas filen automatiskt var tredje minut.

### Ordna verktygsfältet

Verktygsfältet består av avsnitt, till exempel knapparna ”Öppna” och
”Spara”, beräkningsknapparna och listrutan för celltyp. Fliken
”Verktygsfält” i inställningsdialogen visar dem i samma ordning som
verktygsfältet: dra ett avsnitt till en annan plats eller markera det och
tryck på ”Upp” eller ”Ned” för att flytta det. Avmarkera det för att dölja
det. Det flexibla mellanrummet skjuter alla efterföljande avsnitt till
fönstrets högra kant. ”Standardordning” återställer den ursprungliga
ordningen. Avsnitt kan också visas eller döljas genom att högerklicka på
verktygsfältet.

### Page settings and the page view

The "Page settings" tab of the configuration dialog sets the paper the
worksheet is printed and exported to PDF on: its size and orientation, the
margins (in millimetres) and the print scale, which makes everything on
paper bigger or smaller. Its "Default" tab is what every document is printed
with; its "This document" tab, which **Edit → Page Settings...** opens on
its own, can give the current document settings of its own instead. These
are saved in the document's `.wxmx` file, so the document is printed on the
same paper wherever it is opened (a `.wxm` file doesn't keep them).

**View → Page View** shows the worksheet the way it will be printed: it becomes as wide as the printable part of the page, so lines break where they will on paper, a matrix too large for the page is shrunk or split as it will be when printed, images get the size they will have on paper, and a dashed line marks where each page ends. The page view can be switched on and off at any time; it stays on for the next window opened.

### Var sparas inställningarna?

På Unix/Linux sparas inställningarna i filen `.wxMaxima` i hemkatalogen om du använder wxWidgets \< 3.1.1, eller i `.config/wxMaxima.conf` enligt XDG-standarden om wxWidgets >= 3.1.1 används. Du kan se wxWidgets-versionen med kommandot `wxbuild_info();` eller menyvalet Hjälp->Om. [wxWidgets](https://www.wxwidgets.org/) är det plattformsoberoende bibliotek för grafiska gränssnitt som _wxMaxima_ bygger på, därav `wx` i namnet.
Eftersom namnet börjar med en punkt är `.wxMaxima` respektive `.config` dolt.

På Windows sparas inställningarna i registret. Posterna för _wxMaxima_ finns
under `HKEY_CURRENT_USER\Software\wxMaxima`.

______________________________________________________________________

# Utökningar av _Maxima_

_WxMaxima_ är i första hand ett grafiskt gränssnitt för
_Maxima_. Huvuduppgiften är därför att vidarebefordra kommandon till
_Maxima_ och visa resultaten. I vissa fall utökar dock _wxMaxima_
funktionaliteten i _Maxima_. Möjligheten att skapa rapporter genom att
exportera arbetsbokens innehåll till HTML- och LaTeX-filer har redan
nämnts. Detta avsnitt beskriver några sätt som _wxMaxima_ förbättrar stödet
för grafik i en session.

## Variabler med nedsänkta index

<div id="wxsubscripts"></div>

`wxsubscripts` anger om och hur _wxMaxima_ automatiskt ska visa delar av
variabelnamn som nedsänkta index:

Om värdet är `false` är funktionen avstängd och wxMaxima sänker inte
automatiskt ned den del av ett variabelnamn som följer efter ett
understreck.

Om värdet är `'all` visas allt efter ett understreck som nedsänkt index.

Om värdet är `true` visas variabelnamn på formen `x_y` med nedsänkt index om

- antingen `x` eller `y` är en enda bokstav, eller
- `y` är ett heltal (som kan innehålla flera tecken).

![Automatiska nedsänkta index i variabelnamn med
wxsubscripts](./wxsubscripts.png){ id=img_wxsubscripts }

<div id="wxdeclare_subscripted"></div>

En variabel som inte omfattas av reglerna ovan kan ändå anges som ”ska ha
nedsänkta tecken” med kommandot `wxdeclare_subscripted(variable_name);`
eller `wxdeclare_subscripted([variable_name1,variable_name2,...]);` Detta
kan återställas med följande kommando:
`wxdeclare_subscripted(variable_name,false);`, som också förhindrar
nedsänkning för en variabel som omfattas av reglerna ovan.

<div id="wxdeclare_subscript"></div>

`wxdeclare_subscript(text_snippet);` eller
`wxdeclare_subscript([text_snippet1,text_snippet2,...]);` anger i stället
ett textfragment: varje variabel vars namn slutar med ett understreck följt
av detta fragment visas med nedsänkt text, oavsett hur långa de två delarna
är.

Du kan ange dessa värden via menyn "Visa->Automatisk nedsänkning".

## Återkoppling i statusfältet

<div id="wxstatusbar"></div>

Kommandon som tar lång tid kan ge användaren återkoppling i statusfältet. Ny
återkoppling ersätter den tidigare, så att fältet kan användas som
förloppsindikator. Meddelandet tas bort så snart det aktuella kommandot till
_Maxima_ är klart. Det är säkert att använda `wxstatusbar()` även i
bibliotek som kan komma att användas i vanligt _Maxima_ utan _wxMaxima_. Om
_wxMaxima_ saknas lämnas kommandot `wxstatusbar()` helt enkelt oberäknat.

```maxima
for i:1 thru 10 do (
    /* Tell the user how far we got */
    wxstatusbar(concat("Pass ",i)),
    /* (sleep n) is a Lisp function, which can be used */
    /* with the character "?" before. It delays the */
    /* program execution (here: for 3 seconds) */
    ?sleep(3)
)$
```

## Exportera arbetsbladet från Maxima

<div id="wxworksheettohtml"></div>

Kommandot `wxworksheettohtml()` exporterar det aktuella arbetsbladet till en
HTML-fil inifrån en pågående _Maxima_-session. Det är praktiskt vid
skriptstyrd export eller satsvis export. Liksom `wxstatusbar()` kan det
användas säkert i kod som även kan köras i _Maxima_ på konsolen. Om
_wxMaxima_ saknas lämnas kommandot helt enkelt oberäknat.

```maxima
wxworksheettohtml("report.html")$
wxworksheettohtml("report.html", flavor="svg", wxmx=true)$
```

Ett relativt filnamn tolkas i förhållande till _Maximas_
arbetskatalog. Följande namngivna alternativ kan anges:

| alternativ | värden                                        | betydelse                                           |
| -------- | ----------------------------------------------- | --------------------------------------------------- |
| `flavor` | `mathml` (standard), `mathjax`, `svg`, `bitmap`    | hur ekvationerna återges på den exporterade sidan    |
| `wxmx`   | `false` (standard), `true`                       | bädda in en nedladdningsbar `.wxmx`-kopia av sessionen |

The images and the `.wxmx` copy are written into a folder named after the
HTML file, with `_htmlimg` appended. If "Embed images into the .html file"
is checked in the Export tab of the configuration dialog, they are embedded
into the HTML file instead, so it can be mailed as a single file. Animations
are written as animated PNGs, which every current web browser plays.

Värdena för `flavor` motsvarar ekvationsformaten i dialogrutan **Arkiv →
Exportera**. `mathml` skapar en fristående sida som inte kräver
internetanslutning, `mathjax` lägger till MathJaX som reservlösning för
webbläsare som ännu saknar MathML, och `svg`/`bitmap` återger varje ekvation
som en bild.

<div id="wxworksheettotex"></div>

Det motsvarande kommandot `wxworksheettotex()` exporterar till en LaTeX-fil
(`.tex`) på samma sätt:

```maxima
wxworksheettotex("report.tex")$
wxworksheettotex("report.tex", documentclass="report", documentclassoptions="12pt,a4paper")$
```

| alternativ             | betydelse                                                            |
| ---------------------- | -------------------------------------------------------------------- |
| `documentclass`        | åsidosätter LaTeX-kommandot `\documentclass` (t.ex. `"article"`, `"report"`) |
| `documentclassoptions` | åsidosätter dess alternativ (t.ex. `"12pt,a4paper"`)                  |

<div id="wxworksheettopdf"></div>

`wxworksheettopdf()` exports the worksheet to a PDF file, as **File →
Export** does when a `.pdf` file is chosen:

```maxima
wxworksheettopdf("report.pdf")$
wxworksheettopdf("report.pdf", language="de", paper="letter", landscape=true)$
```

| option      | meaning                                                                                  |
| ----------- | ---------------------------------------------------------------------------------------- |
| `title`     | the document title PDF viewers show (default: the worksheet's title cell, or the file name) |
| `language`  | the document's language, e.g. `"en"` or `"de-AT"` (default: the language of _wxMaxima_'s menus) |
| `paper`     | `a4`, `a3`, `a5`, `letter` or `legal` (default: the paper of the page settings)          |
| `landscape` | `false`, `true` (default: the orientation of the page settings)                          |

The PDF looks like a printout, on the paper, with the margins and the print
scale, of the document's page settings (see "Page settings and the page
view"). Unlike a printout to a PDF printer, it keeps the text as text, in
the worksheet's fonts, all of which are embedded in the file; characters
that the worksheet's fonts lack, Greek letters and mathematical symbols for
example, are taken from another installed font that has them. The PDF is
also *tagged*: screen readers and other assistive technology can tell
headings, text, code and formulas apart and read them in the right
order. Each formula carries _Maxima_'s linear notation of it as its spoken
description and its MathML, which screen readers that understand MathML
present as a formula, and each plot the command that created it. Screen
readers need to know the document's language to pronounce it, which is what
the `language` option is for.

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

## Diagramritning

Diagramritning är till sin natur grafisk, och därför är det ett område där
ett grafiskt användargränssnitt behöver utöka det ursprungliga programmet.

### Bädda in ett diagram i arbetsbladet

<div id="wxplot2d"></div>
<div id="wxplot3d"></div>
<div id="wximplicit_plot"></div>
<div id="wxcontour_plot"></div>

_Maxima_ instruerar normalt det externa programmet _Gnuplot_ att öppna ett
separat fönster för varje diagram. Ofta är det mer praktiskt att bädda in
diagrammen i arbetsbladet. Därför erbjuder _wxMaxima_ egna diagramfunktioner
som bara skiljer sig från motsvarande funktioner i _Maxima_ genom namnet: de
börjar alla med ”wx”.

Följande diagramfunktioner har wx-motsvarigheter:

| Diagramfunktion i wxMaxima | Diagramfunktion i Maxima                                                                    |
| ------------------------ | ----------------------------------------------------------------------------------------------- |
| `wxplot2d()`             | [plot2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#plot2d)               |
| `wxplot3d()`             | [plot3d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#plot3d)               |
| `wxdraw2d()`             | [draw2d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw2d)               |
| `wxdraw3d()`             | [draw3d](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw3d)               |
| `wxdraw()`               | [draw](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#draw)                   |
| `wximplicit_plot()`      | [implicit_plot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#implicit_plot) |
| `wxhistogram()`          | [histogram](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#histogram)         |
| `wxscatterplot()`        | [scatterplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#scatterplot)     |
| `wxbarsplot()`           | [barsplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#barsplot)           |
| `wxpiechart()`           | [piechart](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#piechart)           |
| `wxboxplot()`            | [boxplot](https://maxima.sourceforge.io/docs/manual/maxima_singlepage.html#boxplot)             |

Om en `wxm`-fil läses av Maxima på konsolen ignoreras dessa funktioner och
skrivs ut som resultat, precis som andra okända funktioner i Maxima.

Om du får problem med någon av funktionerna bör du kontrollera om problemet
också finns i motsvarande Maxima-funktion. Om `wxplot2d()` ger ett fel kan
du till exempel prova samma diagram med Maxima-kommandot `plot2d()`, som
öppnar det i ett separat fönster. Om problemet kvarstår är det troligen ett
fel i Maxima som bör rapporteras i [Maximas
felrapporteringssystem](https://sourceforge.net/p/maxima/bugs/). Det kan
också vara ett fel i Gnuplot.

### Ändra storlek på inbäddade diagram

<div id="wxplot_size"></div>

Som nämnts ovan kan du ändra standardstorleken för diagram i
inställningsdialogrutan. Det anger startvärdet för
`wxplot_size`. _WxMaximas_ diagramrutiner använder denna variabel för
diagramstorleken i bildpunkter. Du kan när som helst läsa dess värde eller
ändra det för kommande diagram:

```maxima
wxplot_size:[1200,800]$
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
)$
```

Om du bara vill ändra storleken på ett diagram har _Maxima_ ett etablerat
sätt att ändra en egenskap enbart för den aktuella cellen. Ange `wxplot_size
= [value1, value2]` efter kommandot `wxdraw2d( )`, alltså inte som en del av
själva `wxdraw2d`-kommandot.

```maxima
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
),wxplot_size=[1600,800]$
```

Du kan ange storleken med `wxplot_size` för inbäddade diagram skapade med
exempelvis `wxplot`, `wxdraw`, `wxcontour_plot` och `wximplicit_plot`, samt
för inbäddade animeringar skapade med `with_slider_draw` och `wxanimate`.

<div id="wxplot_scale"></div>

`wxplot_size` anger hur många bildpunkter _Gnuplot_ ska rita. Om ett diagram
är bredare än fönstret förminskar _wxMaxima_ det tills det ryms. Om ett
visst diagram ska visas större, även om det då inte längre ryms på skärmen,
eller mindre, anger variabeln `wxplot_scale` (standardvärde: `1`) hur många
gånger så stort _wxMaxima_ ska visa det jämfört med den vanliga storleken:

```maxima
wxdraw2d(
    explicit(
        sin(x),
        x,1,10
    )
),wxplot_scale=2$
```

Till skillnad från ett större `wxplot_size`, som gör text och linjer mindre
i förhållande till diagrammet, gör `wxplot_scale` allt större, inklusive
texten. Faktorn sparas i arbetsbladet tillsammans med diagrammet och bevaras
därför när filen sparas och öppnas igen. Den används av samma kommandon som
`wxplot_size`. Om _wxMaxima_ visar diagram som skalbar vektorgrafik (se
”Skapa skalbara diagram” i inställningsdialogen) förblir de skarpa oavsett
skala. Ett bitmappsdiagram blir däremot suddigt om det förstoras mycket.

Ett diagram som ska vara brett men inte högt, till exempel en vågform,
skapas lämpligen med `wxplot_size`: ett bredare `wxplot_size` ger mer plats
för data med oförändrad höjd och textstorlek. Eftersom ett sådant diagram
normalt förminskas för att rymmas i fönstret, vilket gör texten liten igen,
kan `wxplot_scale='native` användas för att låta _wxMaxima_ visa diagrammet
i exakt den storlek som `wxplot_size` anger, även om det är bredare än
fönstret:

```maxima
wxdraw2d(
    explicit(
        sin(10*x)*exp(-x/3),
        x,0,10
    )
),wxplot_size=[1600,300],wxplot_scale='native$
```

### Looking at a plot at full screen size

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

### Diagram med bättre kvalitet

_Gnuplot_ verkar sakna ett plattformsoberoende sätt att avgöra om det stöder
den högkvalitativa bitmappsutdata som Cairo-biblioteket erbjuder. På system
där _Gnuplot_ har byggts med detta bibliotek aktiverar alternativet pngCairo
i inställningsmenyn stöd för kantutjämning och ytterligare
linjestilar. Alternativet kan åsidosättas med variabeln
`wxplot_pngcairo`. Om `wxplot_pngCairo` är aktiverat utan stöd i _Gnuplot_
blir resultatet felmeddelanden i stället för grafik.

### Öppna inbäddade diagram i interaktiva _Gnuplot_-fönster

Om ett diagram skapats med kommandon av typen `wxdraw` och det underliggande
_Gnuplot_-projektet inte är för stort kan du via _wxMaximas_ högerklicksmeny
öppna diagrammet i ett interaktivt _Gnuplot_-fönster. Funktionen stöder inte
`wxplot2d` och `wxplot3d`.

### Öppna Gnuplots kommandokonsol i `plot`-fönster

På Microsoft Windows finns två Gnuplot-program: `gnuplot.exe` och
`wgnuplot.exe`. Du kan välja vilket kommando som ska användas i
inställningsmenyn. `wgnuplot.exe` kan öppna ett konsolfönster där du kan
ange _gnuplot_-kommandon, vilket `gnuplot.exe` inte kan. Tyvärr gör
`wgnuplot.exe` också att _Gnuplot_ kortvarigt tar tangentbordsfokus varje
gång ett diagram förbereds.

### Bädda in animeringar i arbetsbladet {#embedding-animations-into-the-spreadsheet}

Det kan vara svårt att läsa av kvantitativa data i 3D-diagram. Ett
alternativ är att låta mushjulet styra den tredje parametern. Kommandot
`with_slider_draw` är en variant av `wxdraw2d` som förbereder flera diagram
och låter dig växla mellan dem med skjutreglaget högst upp på
skärmen. _WxMaxima_ kan exportera animeringen som en animerad gif-bild.

Right-clicking an animation and choosing "Save Animation..." saves it either
as an animated PNG (APNG) or as an animated GIF, chosen by the file type in
the dialog. An animated PNG keeps every colour and partial transparency,
while a GIF is limited to 256 colours; every current web browser plays
both. A program that doesn't know animated PNGs shows the frame the
animation currently displays.

De två första argumenten till `with_slider_draw` är namnet på variabeln som
ändras mellan diagrammen och en lista med variabelns värden. Därefter följer
de vanliga argumenten till `wxdraw2d`:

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

Motsvarande funktion för 3D-diagram heter `with_slider_draw3d` och gör det
möjligt att rotera 3D-diagram:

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

Om det viktigaste är diagrammets övergripande form kan det räcka att röra
det lite för att ge en intuitiv uppfattning om den tredimensionella formen:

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

`with_slider_draw` och `with_slider_draw3d` skapar varje bildruta av en enda
2D- eller 3D-scen. `with_slider_draw_bare` skickar i stället argumenten
efter variabeln och dess värden till ett vanligt `draw`-kommando. Varje
bildruta kan därför bestå av flera `gr2d`- och `gr3d`-scener, och globala
alternativ för `draw`, som `columns` och `dimensions`, kan också användas:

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

Liksom `with_slider_draw` accepterar `with_slider_draw_bare` alternativet
`file_name="name"`, som sparar animeringen som `name.gif` i Maximas
arbetskatalog. Eftersom `draw` inte kan omvandla en bildruta med flera
scener till en enda GIF-bildruta sätter wxMaxima samman GIF-filen av de
bildrutor som visas, och animeringen visas fortfarande i
arbetsbladet. GIF-filen skrivs bara när kommandot beräknas i wxMaxima.

<div id="with_slider"></div>
<div id="wxanimate"></div>

För dig som är mer van vid `plot` än vid `draw` finns ytterligare två
funktioner:

- `with_slider` och
- `wxanimate`.

<div id="wxanimate_framerate"></div>

Normalt spelas animeringar upp eller exporteras med den bildfrekvens som
valts i _wxMaximas_ inställningar. För att ange uppspelningshastigheten för
en viss animering kan du använda variabeln `wxanimate_framerate`:

```maxima
wxanimate(a, 10,
    sin(a*x), [x,-5,5]), wxanimate_framerate=6$
```

Animeringsfunktionerna använder _Maximas_ kommando `makelist` och har därför
samma begränsning: skjutreglagevariabelns värde sätts in i uttrycket bara om
variabeln är direkt synlig i det. Följande exempel fungerar därför inte:

```maxima
f:sin(a*x);
with_slider_draw(
    a,makelist(i/2,i,1,10),
    title=concat("a=",float(a)),
    grid=true,
    explicit(f,x,0,10)
)$
```

Om du uttryckligen ber _Maxima_ att sätta in skjutreglagets värde fungerar
diagramritningen:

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

### Öppna flera diagram i samtidiga fönster

Denna funktion kommer från _Maxima_ snarare än _wxMaxima_ och kan ibland
vara användbar på system som stöder den. Följande exempel kommer från ett
inlägg av Mario Rodriguez på _Maximas_ sändlista:

```maxima
load(draw);

/* Parabola in window #1 */
draw2d(terminal=[wxt,1],explicit(x^2,x,-1,1));

/* Parabola in window #2 */
draw2d(terminal=[wxt,2],explicit(x^2,x,-1,1));

/* Paraboloid in window #3 */
draw3d(terminal=[wxt,3],explicit(x^2+y^2,x,-1,1,y,-1,1));
```

Det går också att rita flera diagram i samma fönster. Detta fungerar även i
Maxima på kommandoraden med standardkommandot `draw()`:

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

### Sidopanelen "Rita med draw"

Sidopanelen "Rita med draw" innehåller en enkel kodgenerator som låter dig
skapa scener med en del av flexibiliteten i paketet _draw_, som följer med
_Maxima_.

#### 2D

Skapar stommen till ett `draw()`-kommando som ritar en 2D-scen. Scenen måste
sedan fyllas med kommandon som skapar innehållet, exempelvis med knapparna
under knappen "2D".

En användbar egenskap hos 2D-knappen är att den kan skapa scenen som en
animering där en variabel, normalt _t_, har olika värde i varje
bildruta. Ett rörligt 2D-diagram är ofta lättare att tolka än ett
stillastående 3D-diagram med samma data.

#### 3D

Skapar stommen till ett `draw()`-kommando som ritar en 3D-scen. Om ingen 2D-
eller 3D-scen har skapats skapar övriga knappar en 2D-scen med det kommando
som knappen genererar.

#### Uttryck

Lägger till ett vanligt diagram för ett uttryck som `sin(x)`, `x*sin(x)`
eller `x^2+2*x-4` i det `draw()`-kommando där markören står. Om det inte
finns något draw-kommando skapas en 2D-scen med diagrammet. Varje scen kan
innehålla valfritt antal diagram.

#### Implicit diagram

Försöker hitta alla punkter där ett uttryck som `y=sin(x)`, `y*sin(x)=3`
eller `x^2+y^2=4` är sant och ritar den resulterande kurvan i det
`draw()`-kommando där markören står. Om det inte finns något draw-kommando
skapas en 2D-scen med diagrammet.

#### Parameterkurva

Stegar en variabel från en undre till en övre gräns och använder uttryck som
`t*sin(t)` och `t*cos(t)` för att skapa x- och y-koordinater, samt
z-koordinater i 3D-diagram, för en kurva i det aktuella draw-kommandot.

#### Punkter

Ritar många punkter som också kan förbindas. Punktkoordinaterna hämtas från
en lista med listor, en tvådimensionell array eller en separat lista eller
array för varje axel.

#### Diagramtitel

Ritar en titel högst upp i diagrammet.

#### Axel

Ställer in axlarna.

#### Nivåkurva

Endast för 3D-diagram: lägger till nivåkurvor, liknande höjdkurvor på en
karta, för de efterföljande diagramkommandona i det aktuella
`draw()`-kommandot och/eller på diagrammets basplan. Guiden kan också dölja
själva ytan och enbart visa nivåkurvorna.

#### Diagramnamn

Lägger till en post med nästa diagrams namn i teckenförklaringen. Ett tomt
namn stänger av nya poster i teckenförklaringen för efterföljande diagram.

#### Linjefärg

Anger linjefärgen för efterföljande diagram i det aktuella draw-kommandot.

#### Fyllningsfärg

Anger fyllningsfärgen för efterföljande diagram i det aktuella
draw-kommandot.

#### Rutnät

Öppnar en guide där du kan ange rutnätslinjer.

#### Noggrannhet

Låter dig välja en lämplig avvägning mellan hastighet och noggrannhet, som i
alla diagramprogram.

### Ändra typsnitt och textstorlek i diagram

Särskilt på en skärm med hög upplösning kan standardtextstorleken vara
mycket liten. För kommandon baserade på `draw` kan du ange typsnitt och
textstorlek med alternativ som `font=...` och `font_size=...`, till exempel:

~~~maxima
wxdraw2d(
     font="Helvetica",
     font_size=30,
     explicit(sin(x),x,1,10));
~~~

För `plot`-kommandon, till exempel `wxplot2d` och `wxplot3d`, kan typsnitt
och textstorlek anges med `gnuplot_preamble`, till exempel:

~~~maxima
wxplot2d(sin(x),[x,1,10],
         [gnuplot_preamble, "set tics font \"Arial, 30\"; set xlabel font \",20\"; set ylabel font \",20\";"]);
~~~

Detta anger Arial med storlek 30 för talen och storlek 20 för xlabel och
ylabel, med standardtypsnittet.

Mer information finns i dokumentationen för Maxima och Gnuplot. Observera
att Gnuplot verkar ha problem med större textstorlekar; se [wxMaxima-ärende
1966](https://github.com/wxMaxima-developers/wxmaxima/issues/1966).

## Bädda in grafik

Om filformatet `.wxmx` används kan du bädda in filer i ett
_wxMaxima_-projekt genom att dra och släppa dem. Ibland är det dock bättre
att låta bilden läsas in vid beräkning, till exempel om bildens innehåll kan
ändras senare under sessionen:

```maxima
show_image("man.png");
```

## Startfiler

I _wxMaximas_ inställningsdialogruta kan du redigera två filer med kommandon
som körs vid start:

- En fil med kommandon som körs när _Maxima_ startas: `maxima-init.mac`.
- En fil med ytterligare kommandon som körs när _wxMaxima_ startar _Maxima_:
  `wxmaxima-init.mac`.

Om Gnuplot exempelvis är installerat i `/opt`, vilket kan förekomma på
macOS, kan du lägga till `gnuplot_command:"/opt/local/bin/gnuplot"$` i dessa
filer. Använd `/opt/gnuplot/bin/gnuplot` eller någon annan sökväg om det är
där programmet finns.

Filerna finns i Maximas användarkatalog, normalt `%USERPROFILE%/maxima` på
Windows och `$HOME/.maxima` på andra system. Du kan ta reda på platsen med
kommandot `maxima_userdir;`.

## Specialvariabler wx...

<div id="wxfilename"></div>
<div id="wxdirname"></div>
<div id="wxplot_pngcairo"></div>
<div id="wxchangedir"></div>
<div id="wxanimate_autoplay"></div>
<div id="wxmaximaversion"></div>
<div id="wxwidgetsversion"></div>
<div id="wxdirs"></div>
<div id="wxplot_usesvg"></div>

- `wxsubscripts` anger om _Maxima_ ska omvandla variabelnamn med
  understreck, till exempel `R_150`, till variabler med nedsänkta index. Se
  `wxdeclare_subscript` för information om vilka namn som omvandlas
  automatiskt.
- `wxfilename`: variabeln innehåller namnet på filen som är öppen i
  _wxMaxima_.
- `wxdirname`: variabeln innehåller namnet på katalogen där filen som är
  öppen i _wxMaxima_ finns.
- `wxplot_pngcairo` anger om _wxMaxima_ försöker använda _Gnuplots_
  pngcairo-terminal, som ger fler linjestilar och bättre grafikkvalitet.
- `wxplot_usesvg` tells whether new embedded plots are made as scalable
  vector graphics (SVG) instead of bitmaps. Its start value is the "Create
  scalable plots" option of the configuration dialog, which is off by
  default; _Plot/Scalable plots_ switches it for the current session. SVG
  plots stay sharp at any zoom factor, but the SVG renderer cannot draw
  every plot, and a build whose renderer cannot draw text offers neither the
  option nor the menu entry.
- `wxplot_size` anger upplösningen för inbäddade diagram.
- `wxchangedir`: på de flesta operativsystem ställer _wxMaxima_ automatiskt
  in _Maximas_ arbetskatalog till den aktuella filens katalog. Då fungerar
  filinläsning och filskrivning, till exempel med `read_matrix`, utan att du
  behöver ange hela sökvägen. På Windows orsakar detta ibland
  felmeddelanden, och funktionen kan därför stängas av med värdet `false` i
  inställningsdialogrutan.
- `wxanimate_framerate`: antalet bildrutor per sekund för efterföljande
  animeringar.
- `wxanimate_autoplay`: ska animeringar spelas upp automatiskt som standard?
- `wxmaximaversion`: returnerar versionsnumret för _wxMaxima_.
- `wxwidgetsversion`: returnerar wxWidgets-versionen som _wxMaxima_
  använder.
- `wxdirs`: en struktur med de sökvägar som _wxMaxima_ använder. Dessa
  varierar mellan paketerare, distributioner och operativsystem:
  - `wxdirs@userconfdir`: katalogen där användarens inställningar
    sparas. Det är samma katalog som `maxima_userdir` ovan. Båda pekar på
    samma plats, och `wxdirs@userconfdir` är bara användbar om den är
    enklare att nå från en `.mac`-fil än variabeln på Maxima-sidan.
  - `wxdirs@datadir`: katalogen där _wxMaximas_ egna data, till exempel
    ikoner och den inbyggda kompletteringslistan, är installerade.
  - `wxdirs@helpdir`: katalogen där den lokala kopian av denna handbok är
    installerad.
  - `wxdirs@localedir`: katalogen där _wxMaximas_ översättningsfiler är
    installerade.
  - `wxdirs@maximalocation`: sökvägen till den körbara _Maxima_-fil som
    _wxMaxima_ är inställt på att starta.

## Snygg formatering av tvådimensionella utdata

<div id="table_form"></div>

Funktionen `table_form()` visar en tvådimensionell lista i ett mer lättläst
format än _Maximas_ vanliga utdatarutin. Indata är en lista med en eller
flera listor. Liksom kommandot "print" visar detta kommando utdata även om
det avslutas med ett dollartecken. Om kommandot avslutas med semikolon visas
samma tabell följd av "done".

```maxima
table_form(
    [
        [1,2],
        [3,4]
    ]
)$
```

Som nästa exempel visar kan listorna som sammanställs med `table_form`
skapas innan kommandot körs.

![Ett tredje tabellexempel](./MatrixTableExample.png){
id=img_MatrixTableExample }

Eftersom en matris är en lista med listor kan också matriser omvandlas till
tabeller på liknande sätt.

![Ett annat exempel på table_form](./SecondTableExample.png){
id=img_SecondTableExample }

<div id="wx_matrix"></div>

Funktionen `wx_matrix()` utökar Maximas kommando `matrix()` med flexiblare
matrisformatering i wxMaxima:

**`wx_matrix( <matrix>, [options] )`**

- **`lines=true`**: ritar avskiljande linjer mellan cellerna. Det krävs för
  att visuellt skilja rubriker från data.
- **`rownames=true`**: anger för wxMaxima att matrisens första kolumn
  innehåller etiketter.
- **`colnames=true`**: anger för wxMaxima att matrisens första rad
  innehåller etiketter.
- **`parenstyle=<style>`**: anger typen av parenteser eller klamrar runt
  matrisen. Följande stilar stöds: `round` `()`, `square` `[]`, `angled`
  `<>`, `straight` `||` och `none`.
- **`oversized=<mode>`**: Anger hur just denna matris visas om den är för
  stor för fönstret, oavsett inställningen _Matriser som är för stora för
  fönstret_ (se nedan): `full` visar hela matrisen, `elide` utelämnar
  raderna och kolumnerna i mitten och `scroll` visar den i en ruta som är
  lika stor som fönstret och har egna rullningslister.
- **`banding=<mode>`**: Anger om varannan rad och kolumn i matrisen ska
  skuggas svagt (se nedan): `true` skuggar dem alltid, även om matrisen ryms
  i fönstret. `false` gör det aldrig, inte ens i fönstret som öppnas vid
  dubbelklickning. Standardvärdet `auto` skuggar dem bara om matrisen är för
  stor för fönstret.
- **`wrap=false`**: Keeps the strings of this matrix on one line even if the
  matrix is too wide for the window (see below).

Exempel:

```maxima
wx_matrix(matrix(["Name", "Value"], ["X", 10], ["Y", 20]),
          lines=true, rownames=true, colnames=true, parenstyle=square);
```

`wx_matrix()` visar inget i sig: funktionen returnerar matrisen med bifogad
formatering, som används när värdet visas. Den kan alltså lagras i en
variabel och visas med sin formatering senare, och en matris som avslutas
med `$` visas inte alls. En ny matris som beräknas utifrån den, till exempel
genom addition eller transponering, visas på vanligt sätt igen.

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

A matrix cannot be broken into lines the way a long sum can. So by default
wxMaxima leaves out the middle rows and columns of a matrix that is too
large for the window and marks the gap with `⋯`, `⋮` and `⋱`, the way a
large matrix is written by hand. The first and last rows and columns always
stay visible, and hovering the mouse over the matrix tells which rows and
columns are not shown. The option _Matrices too large for the window_ in the
_Worksheet_ tab of the configuration dialog can instead draw such a matrix
in full, which makes the whole worksheet scroll sideways, or show it in a
box the size of the window, with scrollbars of its own; there the mouse
wheel scrolls the worksheet, unless that matrix or something inside it is
selected, and such a matrix is printed with its middle rows and columns left
out. Whether it is elided or shown in a scrolling box, every other row and
column of such a matrix is faintly shaded, so that a row or a column is easy
to follow across it; a matrix that fits the window stays plain, unless
`wx_matrix()`'s `banding` option says otherwise. All of this affects only
what is shown on screen and printed: copying, saving and exporting the
matrix always include every entry. `wx_matrix()`'s `oversized` option
overrides that option for a single matrix; a matrix it asks to scroll is
still elided on paper, and exporting a matrix as an image still always shows
all of it. On paper -- printing and the PDF export -- a matrix that is drawn
in full but is too wide for the page is shrunk to fit it, though not below
60% of its size; one that would have to shrink further is split into blocks
of columns printed one below the other, each headed with the numbers of its
columns. A matrix taller than a page continues on the next page between two
of its rows. Double-clicking a matrix that is elided or shown in a scrolling
box opens a window of its own that shows all of it; the window can be
resized and scrolled, and _Escape_ closes it. _Ctrl+F_ in that window
searches the matrix: each match selects the entry it is in and scrolls it
into view, and searching again steps on to the next matching entry.

## Rapportera fel

<div id="wxbuild_info"></div>
<div id="wxbug_report"></div>

_WxMaxima_ har några funktioner som samlar in information om det aktuella
systemet för felrapporter:

- `wxbuild_info()` samlar in information om den version av _wxMaxima_ som
  körs.
- `wxbug_report()` beskriver hur och var du kan rapportera fel.

## Markera utdata med röd färg

Om du anger texten `highlight` som andra argument till _Maximas_ kommando
`box()` skriver _wxMaxima_ det första argumentet med röd förgrundsfärg.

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

## Visning av utdata.

Med `set_display()` kan du ange hur wxMaxima ska återge utdata.

`set_display('xml)` är standardvärdet. Då kommunicerar Maxima med wxMaxima
via en maskinläsbar XML-dialekt, som kan ses i sidopanelen "Obehandlad XML",
och visar de resulterande formlerna snyggt formaterade med bland annat
matriser, rottecken och bråk.

<!--- Currently that does not work as it should, the line with the output label is shifted right (issue: #2006) -->
`set_display('ascii)` får wxMaxima att visa formler som ASCII-grafik, precis som Maxima på kommandoraden.

`set_display('none)` ger ASCII-resultat på en rad, precis som
`display2d:false;` i Maxima på kommandoraden.

# Hjälpmenyn

WxMaximas hjälpmeny ger tillgång till handböckerna för Maxima och wxMaxima,
tips, några exempelarbetsblad och demonstrationerna som ingår i Maxima på
kommandoraden, via kommandot `demo()`.

Observera att demonstrationerna skriver:

~~~text
Skriv ';' vid prompten '_' och tryck på <enter> för att fortsätta demonstrationen.
~~~

Det gäller för Maxima på kommandoraden. I wxMaxima fortsätter du däremot som standard med <kbd>CTRL</kbd>+<kbd>ENTER</kbd>.

Du kan ändra detta under Inställningar->Arbetsblad->"Snabbtangenter för att skicka kommandon till Maxima".

______________________________________________________________________

# Felsökning

## Felsökningsdialogen

_Hjälp > Felsökning_ kontrollerar de vanligaste orsakerna till att _wxMaxima_ inte fungerar: om _Maxima_ hittas, om _Maxima_ startar, ansluter till _wxMaxima_, skickar sin första prompt och bekräftar att det är den _Maxima_-process som _wxMaxima_ startade, om den accepterar Lisp-koden från _wxMaxima_ och kan läsa in paket och `draw`, om dess temporära katalog kan användas för diagram, om _gnuplot_ kan rita diagram i formaten `png` och `pngcairo`, om _wxMaxima_ kan stoppa _Maxima_ igen och om handböckerna, hjälpsidopanelen, en webbläsare, översättningarna, text i SVG-bilder och AI-sidopanelen är tillgängliga. För detta startas en egen _Maxima_-process, så arbetsbladets _Maxima_-process och dess eventuella beräkningar lämnas i fred. Kontrollerna är grupperade på sidor (_Maxima_, paket och diagram, hjälp och handböcker samt användargränssnitt), som var och en markeras med symbolen för sitt viktigaste resultat: en grön bock om allt fungerar och ett rött kryss om något inte fungerar. Markera en rad för att se vad kontrollen visade och, vid problem, vad du kan göra åt det. _Kopiera rapport_ kopierar allt till urklipp, färdigt att klistra in i en felrapport.

## Kan inte ansluta till _Maxima_

_Maxima_, som utför själva matematiken, och _wxMaxima_, som tillhandahåller
användargränssnittet, är separata program som kommunicerar via en lokal
nätverksanslutning. Den troligaste orsaken är därför att anslutningen inte
fungerar. En brandvägg kan till exempel vara inställd på att inte bara
stoppa obehöriga internetanslutningar utan också blockera kommunikation
mellan processer på samma dator. Eftersom _Maxima_ körs i en Lisp-miljö
behöver processen vars kommunikation blockeras inte heta "maxima". Vanliga
namn på programmet som öppnar nätverksanslutningen är sbcl, gcl, ccl,
lisp.exe eller liknande.

På Unix-datorer kan en annan orsak vara att loopback-nätverket, som
möjliggör nätverksanslutningar mellan program på samma dator, inte är
korrekt inställt.

## Rädda data från en skadad .wxmx-fil

De flesta moderna XML-baserade format är i grunden vanliga
zip-filer. _WxMaxima_ använder ingen komprimering, så innehållet i
`.wxmx`-filer kan visas i valfri textredigerare.

Om zip-signaturen i slutet av filen är oskadad kan de flesta operativsystem
packa upp informationen efter att du bytt filändelse från `.wxmx` till
`.zip`. På liknande sätt kan man återställa ursprungliga bildfiler ur ett
ordbehandlingsdokument. Om zip-signaturen är skadad finns ändå hopp: om
_wxMaxima_ upptäckte ett fel vid sparandet kan det finnas en `.wxmx~`-fil
vars innehåll kan hjälpa.

Även om en sådan fil saknas finns möjligheter. `.wxmx` är ett behållarformat och XML-delen lagras okomprimerad. Du kan byta filändelsen från `.wxmx` till `.txt` och använda en textredigerare för att rädda XML-delen. Den börjar med `<?xml version="1.0" encoding="UTF-8"?>` och slutar med `</wxMaximaDocument>`. Före och efter denna text visas en del oläsbart binärt innehåll i textredigeraren.

Om du sparar en textfil som enbart innehåller denna del, exempelvis genom
att kopiera den till en ny fil, med filändelsen `.xml`, kan _wxMaxima_
återställa texten från dokumentet.

## Jag vill visa felsökningsinformation innan kommandot är klart

Normalt väntar _wxMaxima_ tills hela den tvådimensionella formeln har
överförts innan den formateras. Det sparar tid genom att undvika upprepade
försök att formatera en ofullständig ekvation. Kommandot `disp` kan dock
visa felsökningsutdata direkt utan att vänta på att det aktuella
_Maxima_-kommandot blir klart:

```maxima
for i:1 thru 10 do (
   disp(i),
   /* (sleep n) is a Lisp function, which can be used */
   /* with the character "?" before. It delays the */
   /* program execution (here: for 3 seconds) */
   ?sleep(3)
)$
```

Se även kommandot `wxstatusbar()` ovan.

## Diagramritning visar bara ett stängt tomt kuvert med ett felmeddelande

Det betyder att _wxMaxima_ inte kunde läsa filen som _Maxima_ skulle ha bett
_Gnuplot_ att skapa.

Möjliga orsaker är:

- Diagramkommandot ingår i ett tilläggspaket, till exempel `implicit_plot`,
  som inte lästes in med _Maximas_ kommando `load()` innan diagrammet skulle
  ritas.
- _Maxima_ försökte göra något som den installerade _Gnuplot_-versionen inte
  förstår. Då finns en fil med filändelsen `.gnuplot` i katalogen som anges
  av _Maxima_-variabeln `maxima_userdir`. Filen innehåller instruktionerna
  från _Maxima_ till _Gnuplot_ och är därför oftast användbar vid
  felsökning.
- Gnuplot ombads använda pngCairo-biblioteket, som ger kantutjämning och
  fler linjestilar, men programmet byggdes utan stöd för det. Lösning:
  avmarkera "Använd Cairo-terminalen för diagram" i inställningsdialogrutan
  och ange inte `wxplot_pngcairo` som true i _Maxima_.
- Gnuplot skapade inte en giltig `.png`-fil.

## Ritning av en animering ger ”error: undefined variable”

Som standard sätts skjutreglagevariabelns värde in i uttrycket som ska ritas
bara om variabeln är synlig i uttrycket. Problemet löses genom att använda
`subst` för att sätta in skjutreglagevariabeln i ekvationen. Ett exempel
finns i slutet av avsnittet [Bädda in animeringar i
arbetsbladet](#embedding-animations-into-the-spreadsheet).

## Jag förlorade cellinnehåll och Ångra minns det inte

Det finns separata ångrafunktioner för cellåtgärder och för ändringar inne i
celler, så detta händer förhoppningsvis sällan. Om det ändå inträffar finns
flera sätt att återställa data:

- _WxMaxima_ har två ångrafunktioner: en gemensam ångrahistorik som är aktiv
  när ingen cell är markerad och en separat ångrahistorik för varje cell som
  är aktiv när markören står inne i cellen. Prova båda för att se om ett
  gammalt värde fortfarande går att nå.
- Om du fortfarande kan ta reda på vilken etikett _Maxima_ gav cellen kan du
  skriva etiketten så visas innehållet igen.
- Om du inte kan det behöver du inte ge upp. I menyn ”Visa” kan du öppna en
  historikpanel som visar alla _Maxima_-kommandon som nyligen körts.
- Om inget annat hjälper har _Maxima_ en återspelningsfunktion:

```maxima
playback();
```

## _WxMaxima_ startar med meddelandet ”Maxima-processen avslutades.”

En möjlig orsak är att _Maxima_ inte finns på den plats som anges på fliken
”Maxima” i _wxMaximas_ inställningsdialogruta och därför inte kan
startas. Ange sökvägen till en fungerande körbar _Maxima_-fil för att lösa
problemet.

## Maxima beräknar oavbrutet och svarar inte på inmatning

Det är teoretiskt möjligt att _wxMaxima_ inte upptäcker att _Maxima_ har
avslutat beräkningen och därför aldrig får veta att nya data kan skickas. I
så fall kan ”Utlös beräkning” synkronisera programmen igen.

## Min SBCL-baserade _Maxima_ får slut på minne

Lisp-kompilatorn SBCL har som standard en minnesgräns som gör att den kan
köras även på enklare datorer. Gränsen kan vara för låg vid kompilering av
stora programvarupaket som Lapack eller vid hantering av mycket stora
ekvationslistor. Du kan höja den med kommandoradsparametern
`--dynamic-space-size`, som anger hur många megabyte SBCL ska reservera. En
32-bitarsversion av SBCL på Windows kan reservera upp till 999 megabyte. En
64-bitarsversion på Windows kan ställas in på mer än de cirka 1280 megabyte
som kompileringen av Lapack kräver.

Ett sätt att ge _Maxima_, och därmed SBCL, kommandoradsparametrar är att
använda fältet "Ytterligare parametrar för Maxima" i _wxMaximas_
inställningsdialogruta.

![SBCL-minne](./sbclMemory.png){ id=img_sbclMemory }

## Inmatningen är ibland långsam eller missar tangenttryckningar på Ubuntu

Installation av paketet `ibus-gtk` bör lösa problemet. Mer information finns
på
([https://bugs.launchpad.net/ubuntu/+source/wxwidgets3.0/+bug/1421558](https://bugs.launchpad.net/ubuntu/+source/wxwidgets3.0/+bug/1421558)).

## _WxMaxima_ stannar när _Maxima_ behandlar grekiska bokstäver eller bokstäver med omljud

Om din _Maxima_ bygger på SBCL behöver följande rad läggas till i `.sbclrc`:

```commonlisp
(setf sb-impl::*default-external-format* :utf-8)
```

Katalogen där filen ska placeras beror på systemet och installationen. En
SBCL-baserad _Maxima_ som redan har beräknat en cell i den aktuella
sessionen kan ange platsen med följande kommando:

```maxima
:lisp (sb-impl::userinit-pathname)
```

## Om Wayland i nyare Linux- och BSD-distributioner

Det verkar finnas problem mellan visningsservern Wayland och
wxWidgets. WxMaxima kan påverkas, till exempel genom att sidopaneler inte
går att flytta.

Du kan antingen stänga av Wayland och använda X11 för hela systemet, eller
enbart ange att wxMaxima ska använda X Window System genom att ställa in
`GDK_BACKEND=x11`.

Starta till exempel wxMaxima med:

`GDK_BACKEND=x11 wxmaxima`

## Menyraden försvinner på KDE Plasma

På vissa KDE Plasma-installationer försvinner den globala menyraden när du
klickar på den. Felet finns i proxyn för den globala menyn, och lösningen är
att låta wxMaxima använda en egen menyrad. Det gör du genom att ange
`UBUNTU_MENUPROXY=0`.

Från och med version 26.05.0 försöker wxMaxima ange denna variabel
automatiskt om ett berört system upptäcks: KDE, Unity eller Ubuntu med äldre
wxWidgets-versioner.

Om den automatiska lösningen inte fungerar kan du starta wxMaxima manuellt
med:

`UBUNTU_MENUPROXY=0 wxmaxima`

## Varför erbjuds inte den inbyggda handboksvisaren på min Windows-dator?

Antingen byggdes wxWidgets utan stöd för Microsoft WebView2 eller så är
Microsoft WebView2 inte installerat.

_Hjälp/Om_ visar vilka av den inbyggda webbläsarens förutsättningar som
finns i denna wxMaxima-version och vilka som saknas. Loggfönstret
(_Visa/Visa eller dölj loggfönster_) visar samma lista.

## Varför fungerar inte den externa handboksvisaren på min Linux-dator?

Webbläsaren kan vara installerad som Snap, Flatpak eller AppImage. Sådana
versioner kan ofta inte komma åt filer som är installerade lokalt i
systemet. En annan orsak kan vara att Maxima eller wxMaxima är installerat
som Snap, Flatpak eller i ett annat format som inte ger värdsystemet åtkomst
till innehållet. En tredje möjlighet är att Maximas HTML-handbok inte är
installerad och att nätversionen inte går att nå.

## Kan _wxMaxima_ skapa både bildfiler och inbäddade diagram samtidigt?

Arbetsbladet bäddar in `.png`-filer. I _wxMaxima_ kan du ange var de ska
skapas:

```maxima
wxdraw2d(
    file_name="test",  /* extension .png automatically added */
    explicit(sin(x),x,1,10)
);
```

Om du vill använda ett annat format är det enklare att skapa bilderna och
sedan importera dem till arbetsbladet:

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

## Kan jag ange bildförhållandet för ett inbäddat diagram?

Använd variabeln `wxplot_size`:

```maxima
wxdraw2d(
    explicit(sin(x),x,1,10)
),wxplot_size=[1000,1000];
```

## Efter uppgradering till macOS 13.1 ger plot- eller draw-kommandon felmeddelanden som

```text
1 HIToolbox 0x00007ff80cd91726 _ZN15MenuBarInstance22EnsureAutoShowObserverEv + 102
2 HIToolbox 0x00007ff80cd912b8 _ZN15MenuBarInstance14EnableAutoShowEv + 52
3 HIToolbox 0x00007ff80cd35908 SetMenuBarObscured + 408
...
```

Det kan vara ett problem i operativsystemet. Att stänga av automatisk döljning av menyraden under Systeminställningar => Skrivbord och Dock => Menyrad kan lösa det. Mer information finns i [wxMaxima-ärende #1746](https://github.com/wxMaxima-developers/wxmaxima/issues/1746).

## På macOS öppnar `plot2d` eller `draw` inget fönster utan skriver ”Broken pipe”

Ett meddelande som

```text
WARNING:
   Couldn't write to #<SB-SYS:FD-STREAM for "descriptor 9" {1002FC5EF3}>:
     Broken pipe
```

betyder att _Gnuplot_ avslutades innan _Maxima_ hann skicka diagrammet. På macOS beror det vanligtvis på att macOS blockerar en _Gnuplot_-version som hämtats från internet. Eftersom _Maxima_ startar _Gnuplot_ i bakgrunden kan macOS inte fråga om programmet får köras. Starta _Gnuplot_ en gång från Terminal eller tillåt det under Systeminställningar => Integritet och säkerhet för att ange att macOS får köra det. `xattr -r -d com.apple.quarantine` följt av sökvägen till _Gnuplot_ (till exempel `Gnuplot.app`) gör samma sak. Se [wxMaxima-ärende #1461](https://github.com/wxMaxima-developers/wxmaxima/issues/1461).

_XQuartz_ behövs inte för diagram i separata fönster: varken _wxMaxima_
eller _Maxima_ väljer någon _Gnuplot_-terminal för dem, så _Gnuplot_
använder sin egen standardterminal. Den är `qt` för _Gnuplot_ från Homebrew
och `aqua` (AquaTerm) för _Gnuplot_ från MacPorts. Båda kan rita utan
_XQuartz_. Endast en _Gnuplot_-version som enbart erbjuder terminalen `x11`,
eller där `GNUTERM` är satt till `x11`, behöver _XQuartz_. Inbäddade diagram
(`wxplot2d`, `wxdraw` med flera) öppnar aldrig något fönster och behöver
inget av detta.

## Loggning

Loggmeddelanden kan hjälpa vid felsökning. WxMaxima kan logga många händelser. De flesta loggposter är användbara för utvecklare, särskilt vid problem eller fel. I en utgåveversion
visas loggfönstret inte som standard, men i en utvecklingsversion visas det normalt som ett andra fönster. Du kan visa eller dölja
fönstret via menyn "Visa->Visa/dölj loggfönster".

Meddelanden går inte förlorade när loggfönstret är dolt. Om du visar det
senare ser du tidigare loggmeddelanden, förutsatt att du inte har rensat
dem.

Dessa meddelanden kan vara användbara när du rapporterar fel eller själv
försöker hitta ett fel.

Loggmeddelanden kan dessutom skrivas till standardfel, STDERR, med
kommandoradsalternativet "--logtostderr". På Windows öppnas en separat
textkonsol eftersom ett grafiskt Windows-program inte har standardströmmarna
anslutna.

______________________________________________________________________

# Vanliga frågor

## Går det att få plats med mer text på en LaTeX-sida?

Ja. Använd [LaTeX-paketet "geometry"](https://ctan.org/pkg/geometry) för att
ange marginalernas storlek.

För att ange marginaler på 1 cm kan du lägga till följande rad i LaTeX-inledningen, till exempel via fältet "Exportera"->"Ytterligare rader för TeX-inledningen" i inställningsdialogrutan:

```latex
\usepackage[left=1cm,right=1cm,top=1cm,bottom=1cm]{geometry}
```

## Finns det ett mörkt läge?

Om wxWidgets är tillräckligt nytt använder _wxMaxima_ automatiskt mörkt läge
när operativsystemet gör det. Själva arbetsbladet har som standard en ljus
bakgrund, men det går att ändra. Du kan också snabbt växla arbetsbladet
mellan ljust och mörkt med menyvalet `Visa/Invertera arbetsbladets ljushet`.

De flesta bilder är gjorda för vit bakgrund, och svarta linjer med
genomskinlig bakgrund skulle vara osynliga på ett mörkt arbetsblad. Därför
fylls bilders genomskinliga delar som standard med en bakgrundsfärg om
arbetsbladets bakgrund är mörk. Färgen anges med stilen _Bakgrund för
genomskinliga bilder_ på fliken _Stil_ i inställningsdialogen. Inställningen
_Bakom genomskinliga delar av bilder_ på fliken _Arbetsblad_ kan stänga av
bakgrunden eller låta den visas även på ljusa arbetsblad.

## _WxMaxima_ stannar ibland i flera sekunder under den första minuten

_WxMaxima_ utför vissa stora uppgifter, exempelvis tolkning av _Maximas_ handbok på över tusen sidor, i bakgrunden. Det märks normalt inte alls. När resultatet av en sådan uppgift behövs kan _wxMaxima_ dock behöva vänta några sekunder innan arbetet kan fortsätta.

## Meddelandet ”locale ’xx_YY’ can not be set” visas, särskilt när nya lokalinställningar provas

![Varning om lokalinställning](./locale-warning.png){ id=img_locale_warning}

Samma problem kan också förekomma i andra program. Översättningarna verkar
fungera efter att du klickat på OK. WxMaxima använder både egna
översättningar och översättningar från wxWidgets-ramverket.

De aktuella lokalerna kanske saknas i systemet. På Ubuntu- och Debian-system
kan de genereras med `dpkg-reconfigure locales`.

## Hur använder jag symboler för reella tal, naturliga tal (ℝ, ℕ) och liknande?

Du hittar symbolerna i Unicode-sidopanelen genom att söka efter
”double-struck capital”. Det valda typsnittet måste också stödja
symbolerna. Välj ett annat typsnitt om de inte visas korrekt.

## Hur kan ett Maxima-skript avgöra om det körs i wxMaxima eller i Maxima på kommandoraden?

När wxMaxima används är Maxima-variabeln `maxima_frontend` satt till
`wxmaxima`. Variabeln `maxima_frontend_version` innehåller då
wxMaxima-versionen.

Om inget gränssnitt används, alltså om du kör Maxima på kommandoraden, har
dessa variabler värdet `false`.

### Är wxMaxima tillräckligt nytt för detta arbetsblad?

<div id="wx_version_min"></div>

`wx_version_min("26.09.0")` returnerar `true` om den wxMaxima-version som
körs är minst 26.09.0 och `false` om den är äldre eller om kommandot körs i
_Maxima_ på kommandoraden. Versionsnumrets delar jämförs som tal, så 26.10.0
räknas som nyare än 26.9.0, och en utelämnad del räknas som 0:
`wx_version_min("26.9")` är samma sak som `wx_version_min("26.09.0")`. En
utvecklingsversion räknas som den version den kommer att ges ut som.

_wxMaxima_ 26.08.0 och äldre känner ännu inte till `wx_version_min()`. Där
ger anropet, liksom alla funktioner som _Maxima_ inte känner till, inget
fel: det returnerar bara sig självt utan beräkning som
`wx_version_min("26.09.0")`, vilket varken är `true` eller `false`. Ett
enkelt `if wx_version_min("26.09.0") then ...` lämnas därför också oberäknat
i dessa versioner. Ett arbetsblad som även måste fungera med dem kan jämföra
resultatet med `true`, vilket ger `false` där:

```maxima
if wx_version_min("26.09.0") = true then
    wx_matrix(M, oversized=scroll)
else
    M;
```

## Hjälp! Jag kan inte spara dokumentet!

Om det inte går att spara som wxmx-fil kan du prova att spara som wxm-fil, eller tvärtom. Du kan också försöka ta bort alla utdata via Cell->Ta bort alla utdata och spara filen igen. Oväntade utdata kan orsaka problem vid sparandet.

______________________________________________________________________

# Kommandoradsargument

Program med grafiska gränssnitt startas vanligen genom att du klickar på en
skrivbordsikon eller ett menyval. WxMaxima erbjuder ändå några
kommandoradsalternativ när programmet startas från kommandoraden.

- `-v` eller `--version`: visa versionsinformation.
- `-h` eller `--help`: visa en kort hjälptext.
- `-o` eller `--open=<str>`: öppna filen vars namn anges som argument till
  alternativet.
- `-e` eller `--eval`: beräkna filen efter att den öppnats.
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
- `-d` eller `--diff`: Jämför 2 eller 3 filer sida vid sida i jämförelsevyn.
- `--single_process`: Öppna alla arbetsblad i samma process.
- `--single_thread`: Kör alla bakgrundsuppgifter i huvudtråden.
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

Vissa operativsystem kan använda ett tankstreck i stället för ett
minustecken framför kommandoradsalternativen.

På Linux och andra Unix-liknande system installerar wxMaxima kompletteringar för bash, zsh och fish, så att <kbd>Tab</kbd>-tangenten kompletterar dessa alternativ och namnen på filer som wxMaxima kan öppna.

En lyckad körning avslutas med status 0. En satskörning som måste avbrytas
innan den är klar avslutas i stället med någon av följande statuskoder, så
att ett skript som anropar _wxMaxima_ kan avgöra orsaken utan att läsa
loggen:

- `90`: _Maxima_ rapporterade ett fel och `--exit-on-error` hade angetts.
- `91`: _Maxima_ ställde en fråga som saknar ett förberett svar.
- `92`: Filen som angavs på kommandoraden kunde inte öppnas.
- `93`: Arbetsbladet kunde inte sparas.
- `94`: Data för en bild i arbetsbladet kunde inte läsas in.
- `95`: En bild i arbetsbladet kunde inte avkodas (kontrolleras bara med
  `--debug`).
- `96`: `--screenshot` could not show or save what it was asked for.
- `97`: `--export` could not write a file, or doesn't know the format its
  name asks for.

______________________________________________________________________

# Om programmet och hur du bidrar till wxMaxima

wxMaxima utvecklas huvudsakligen i C++ med
[wxWidgets-ramverket](https://www.wxwidgets.org). Vi använder
[CMake](https://www.cmake.org) som byggsystem, och en liten del av
programmet är skriven i Lisp. Om du kan dessa programmeringsspråk och vill
hjälpa till med projektet med öppen källkod kan du delta i
wxMaxima-projektet på <https://github.com/wxMaxima-developers/wxmaxima>.

Det behövs inte bara programmerare! Du kan också bidra genom att förbättra
dokumentationen, hitta och rapportera fel, föreslå rättningar och nya
funktioner eller översätta wxMaxima och handboken till ditt språk. Läs
README.md i [underkatalogen
locales](https://github.com/wxMaxima-developers/wxmaxima/tree/main/locales)
om hur översättningen går till.

Du kan också besvara andra användares frågor i diskussionsforumet.

wxMaximas källkod är dokumenterad med Doxygen
[här](https://wxmaxima-developers.github.io/wxmaxima/Doxygen-documentation/).

Programmet är nästan fristående. Förutom systembibliotek och
wxWidgets-biblioteket behövs inga externa beroenden, såsom grafikfiler eller
Lisp-delen i `wxmathML.lisp`, eftersom dessa filer ingår i den körbara
filen.

Om du är utvecklare och vill prova en ändrad `wxmathML.lisp` utan att kompilera om allt kan du använda kommandoradsalternativet `--wxmathml-lisp=<str>` för att läsa en annan Lisp-fil än den inbyggda.
