# Turingovi stroji

Stroje pišemo in poganjamo na strani [turingmachine.io](https://turingmachine.io).

Če ni rečeno drugače, velja naslednji dogovor:

- Števila so na traku zapisana dvojiško brez vodilnih ničel, število 0 pa kot `0`.
- Na začetku je glava na prvem (najbolj levem) znaku vhoda, preostanek traku je prazen.
- Na koncu naj bo na traku zapisan samo rezultat, glava pa naj bo na njegovem prvem znaku.
- Stroj se ustavi, ko za trenutno stanje in prebrani znak ni prehoda, na primer v stanju `done` brez pravil.

## Sestavljanje strojev

1. Na turingmachine.io poženite stroj `increment.yml` s predavanj na vhodih `1011`, `1010` in `111`. Popravite stroj, da se bo vedno ustavil na prvi števki rezultata.

    Namig: med stanji `carry` in `done` dodajte novo stanje.

    Stroj s predavanj se ustavi eno mesto levo od zadnje spremenjene števke: pri `1011` na prvi števki, pri `1010` na tretji, pri `111` pa na praznem polju levo od rezultata. Zato po prenosu dodamo stanje, ki gre levo do praznega polja in se nato premakne nazaj na prvo števko.

    ```yaml
    input: '111'
    blank: ' '
    start state: right
    table:
      right:
        [1,0]: R
        ' '  : {L: carry}
      carry:
        1      : {write: 0, L}
        [0,' ']: {write: 1, L: left}
      # novo stanje: gremo na začetek števila
      left:
        [1,0]: L
        ' '  : {R: done}
      done:
    ```

2. Sestavite stroj, ki številu prišteje 2, npr. `1011` ↦ `1101` in `1` ↦ `11`. Nalogo rešite na dva načina:

    - neposredno, pri čemer upoštevate, da je 2 dvojiško `10`, zato se zadnja števka ne spremeni;
    - tako, da zaporedno vežete dve kopiji stroja iz 1. naloge.

    Pri prvem načinu zadnjo števko preskočimo, nato pa prištejemo 1 kot pri 1. nalogi.

    ```yaml
    input: '1011'
    blank: ' '
    start state: right
    table:
      right:
        [1,0]: R
        ' '  : {L: skip}
      # zadnja števka se ne spremeni
      skip:
        [1,0]: {L: carry}
      carry:
        1      : {write: 0, L}
        [0,' ']: {write: 1, L: left}
      left:
        [1,0]: L
        ' '  : {R: done}
      done:
    ```

    Pri drugem načinu stanja druge kopije preimenujemo, prva kopija pa namesto v `done` preide v začetno stanje druge. To deluje le zato, ker se prva kopija ustavi na prvi števki. Stroj s predavanj se pri `111` ustavi na praznem polju levo od števila, zato bi druga kopija takoj prebrala presledek in enico zapisala na napačno mesto.

    ```yaml
    input: '1011'
    blank: ' '
    start state: right1
    table:
      # prva kopija stroja iz 1. naloge
      right1:
        [1,0]: R
        ' '  : {L: carry1}
      carry1:
        1      : {write: 0, L}
        [0,' ']: {write: 1, L: left1}
      left1:
        [1,0]: L
        ' '  : {R: right2}
      # druga kopija s preimenovanimi stanji
      right2:
        [1,0]: R
        ' '  : {L: carry2}
      carry2:
        1      : {write: 0, L}
        [0,' ']: {write: 1, L: left2}
      left2:
        [1,0]: L
        ' '  : {R: done}
      done:
    ```

3. Sestavite stroj, ki od števila odšteje 1, npr. `1011` ↦ `1010`. Predpostavite, da je število večje od 0. Rezultat naj nima vodilnih ničel, torej `100` ↦ `11` in `1` ↦ `0`.

    Odštevanje je zrcalno prištevanju: od desne proti levi ničle spreminjamo v enice, dokler ne naletimo na enico, ki jo spremenimo v ničlo. Ker je število večje od 0, enico zagotovo najdemo. Vodilna ničla nastane le, če je bilo število potenca števila 2 (npr. `100` ↦ `011`), in je lahko samo prva števka. Pobrišemo jo, razen če je edina (`1` ↦ `0`).

    ```yaml
    input: '100'
    blank: ' '
    start state: right
    table:
      right:
        [1,0]: R
        ' '  : {L: borrow}
      # odštejemo 1
      borrow:
        0: {write: 1, L}
        1: {write: 0, L: left}
      left:
        [1,0]: L
        ' '  : {R: first}
      # na 1 ni prehoda, zato se stroj tam ustavi
      first:
        0: {R: zero}
      zero:
        [1,0]: {L: erase}
        ' '  : {L: done}
      # za ničlo so še števke, zato jo pobrišemo
      erase:
        0: {write: ' ', R: done}
      done:
    ```

4. Oglejte si stroj `addition.yml` s predavanj. Kateri del stroja od drugega števila odšteje 1 in kateri prvemu prišteje 1? Kako stroj ugotovi, da je končal?

    Stanji `right` in `rightB` gresta na zadnjo števko drugega števila $b$. Stanje `borrow` od $b$ odšteje 1 tako kot pri 3. nalogi (le brez brisanja vodilnih ničel). Stanje `left` gre nazaj na zadnjo števko prvega števila $a$, stanje `carry` pa $a$ prišteje 1 tako kot `increment.yml` in nato spet preide v `right`. Zanka se torej ponovi $b$-krat.

    Ko je $b = 0$, stanje `borrow` vse njegove ničle spremeni v enice in ne najde nobene enice, ki bi jo spremenilo v ničlo, zato pride do presledka med številoma. Tedaj stroj preide v stanje `erase`, ki pobriše $b$ (zdaj same enice), in se ustavi v `done`.

    Stroj se ne drži našega dogovora, saj je na koncu glava desno od rezultata. Ker zanko ponovi $b$-krat, je število korakov eksponentno v dolžini zapisa števila $b$.

5. Sestavite stroj, ki preveri, ali je število deljivo s 3. Na koncu naj bo na traku `1`, če je, in `0`, če ni, npr. `110` ↦ `1`, `111` ↦ `0`, `1001` ↦ `1`.

    Števko za števko beremo od leve proti desni in si v stanju zapomnimo ostanek pri deljenju s 3 že prebranega dela števila. Če številu z ostankom $r$ na desni dodamo števko $d$, dobimo število z ostankom $(2r + d) \bmod 3$. Prebrane števke sproti brišemo, na koncu pa glede na ostanek zapišemo `1` ali `0`.

    ```yaml
    input: '1001'
    blank: ' '
    start state: r0
    table:
      # v stanju rK je ostanek že prebranega dela enak K
      r0:
        0  : {write: ' ', R: r0}
        1  : {write: ' ', R: r1}
        ' ': {write: 1, L: finish}
      r1:
        0  : {write: ' ', R: r2}
        1  : {write: ' ', R: r0}
        ' ': {write: 0, L: finish}
      r2:
        0  : {write: ' ', R: r1}
        1  : {write: ' ', R: r2}
        ' ': {write: 0, L: finish}
      # glavo postavimo na rezultat
      finish:
        ' ': {R: done}
      done:
    ```

6. Sestavite stroj, ki preveri, ali je vhod oblike $0^n 1^n$ za neki $n \ge 0$, torej nekaj ničel, ki jim sledi enako število enic. Na koncu naj bo na traku `1` ali `0`, npr. `0011` ↦ `1`, `0101` ↦ `0`, `001` ↦ `0`.

    Stroj hodi sem in tja: pobriše prvi znak, ki mora biti `0`, gre na konec in pobriše zadnji znak, ki mora biti `1`, nato pa se vrne na začetek. Vsak krog odstrani eno ničlo spredaj in eno enico zadaj, zato se vse pobriše natanko tedaj, ko je vhod oblike $0^n 1^n$. Če kateri od znakov ni pravi, stroj pobriše ostanek in zapiše `0`. Na vhodu dolžine $n$ naredi približno $n^2 / 2$ korakov.

    Samo s stanji tega ne moremo narediti. Če bi stroj s $k$ stanji vhod le bral od leve proti desni, bi bil po branju dveh od nizov $0^1, 0^2, \ldots, 0^{k + 1}$ v istem stanju, recimo po $0^i$ in $0^j$ za $i \ne j$. Od tam naprej ju ne bi več ločil, zato bi za $0^i 1^i$ in $0^j 1^i$ vrnil isti odgovor.

    ```yaml
    input: '0011'
    blank: ' '
    start state: start
    table:
      # prva preostala števka: 0 pobrišemo in gremo iskat zadnjo enico
      start:
        0  : {write: ' ', R: right}
        1  : {write: ' ', R: clearR}
        ' ': {write: 1, R: finish}
      right:
        [0,1]: R
        ' '  : {L: last}
      # zadnja preostala števka: 1 pobrišemo in gremo nazaj na začetek
      last:
        1  : {write: ' ', L: back}
        0  : {write: ' ', L: clearL}
        ' ': {write: 0, R: finish}
      back:
        [0,1]: L
        ' '  : {R: start}
      # ni oblike 0^n 1^n: pobrišemo ostanek in zapišemo 0
      clearR:
        [0,1]: {write: ' ', R}
        ' '  : {write: 0, R: finish}
      clearL:
        [0,1]: {write: ' ', L}
        ' '  : {write: 0, R: finish}
      # glavo postavimo na rezultat
      finish:
        ' ': {L: done}
      done:
    ```

## Različice Turingovih strojev

Na predavanjih je Turingov stroj peterica $(\Gamma, \Box, Q, q_0, \delta)$ s prehodno funkcijo $\delta : \Gamma \times Q \rightharpoonup \Gamma \times Q \times \{ \mathtt{L}, \mathtt{R} \}$.

7. Recimo, da lahko glava v koraku tudi ostane na mestu, torej da je prehodna funkcija oblike $\delta : \Gamma \times Q \rightharpoonup \Gamma \times Q \times \{ \mathtt{L}, \mathtt{N}, \mathtt{R} \}$. Pokažite, da lahko vsak tak stroj simuliramo z običajnim Turingovim strojem.

    Premik $\mathtt{N}$ nadomestimo s premikom desno in nato nazaj levo. Za vsako stanje $q$ dodamo novo stanje $\bar{q}$ (vračanje v $q$), torej $Q' = Q \cup \{ \bar{q} \mid q \in Q \}$, in definiramo

    $$
    \delta'(a, q) = \begin{cases}
      (b, q', d) & \delta(a, q) = (b, q', d),\ d \in \{ \mathtt{L}, \mathtt{R} \} \\
      (b, \bar{q'}, \mathtt{R}) & \delta(a, q) = (b, q', \mathtt{N}) \\
      \uparrow & \delta(a, q) \uparrow
    \end{cases}
    \qquad
    \delta'(c, \bar{q}) = (c, q, \mathtt{L}) \text{ za vse } c \in \Gamma
    $$

    Vsak korak stroja s premikom $\mathtt{N}$ postane dva koraka, sicer pa se oba stroja obnašata enako in se ustavita pri istem traku.

8. Turingov stroj s $k$ trakovi ima na vsakem traku svojo glavo. V enem koraku prebere znake pod vsemi glavami, na vsak trak zapiše nov znak in vsako glavo premakne levo ali desno.

    - Zapišite definicijo $k$-tračnega Turingovega stroja. Kakšnega tipa je prehodna funkcija?
    - Z besedami opišite dvotračni stroj, ki reši 6. nalogo. Koliko korakov naredi na vhodu dolžine $n$ v primerjavi z enotračnim strojem?
    - Pokažite, da lahko vsak $k$-tračni stroj simuliramo z enotračnim. Koliko počasnejša je simulacija?

    $k$-tračni Turingov stroj je peterica $(\Gamma, \Box, Q, q_0, \delta)$, kjer je prehodna funkcija oblike $\delta : \Gamma^k \times Q \rightharpoonup \Gamma^k \times Q \times \{ \mathtt{L}, \mathtt{R} \}^k$. Konfiguracija je $(q, t_1, \ldots, t_k, i_1, \ldots, i_k)$, vhod je na začetku na prvem traku, ostali trakovi so prazni, rezultat pa preberemo s prvega traku.

    Dvotračni stroj za $0^n 1^n$ gre po prvem traku desno in za vsako ničlo na drugi trak zapiše znak. Ko pride do enic, gre po prvem traku še naprej desno, po drugem pa za vsako enico en znak nazaj. Odgovor je `1`, če po ničlah pridejo samo enice in obe glavi hkrati prideta do praznega polja. Naredi približno $n$ korakov, enotračni stroj iz 6. naloge pa približno $n^2 / 2$.

    Pri simulaciji en trak razdelimo na $k$ sledi: za nove simbole vzamemo $\Gamma' = \Gamma \cup (\Gamma \times \{ 0, 1 \})^k$, kjer $i$-ta komponenta pove znak na $i$-tem traku in ali je tam glava. Na začetku vhod pretvorimo v ta zapis. En korak $k$-tračnega stroja simuliramo z dvema prehodoma čez uporabljeni del traku: v prvem si v stanju zapomnimo znake pod vsemi $k$ glavami (teh možnosti je končno mnogo), v drugem pa zapišemo nove znake in oznake glav premaknemo. Na koncu prvo sled pretvorimo nazaj v običajne simbole.

    Po $t$ korakih je uporabljeni del traku dolg največ $n + 2t$, zato en simuliran korak stane $O(n + t)$ korakov. Če $k$-tračni stroj naredi $t \ge n$ korakov, jih enotračni naredi $O(t^2)$, simulacija je torej največ kvadratno počasnejša.
