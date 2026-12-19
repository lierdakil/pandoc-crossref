---
cref: false
chapters: false
chaptersDepth: 1
chaptersIgnoreTop: "0"
listings: false
codeBlockCaptions: true
autoSectionLabels: false
numberSections: false
sectionsDepth: "0"
figLabels: arabic
eqLabels: arabic
tblLabels: arabic
lstLabels: arabic
secLabels: arabic
figureTitle: Figure
tableTitle: Table
listingTitle: Listing
titleDelim: ":"
chapDelim: .
rangeDelim: "-"
pairDelim: ", "
lastDelim: ", "
refDelim: ", "
figPrefix:
- fig.
- figs.
eqnPrefix:
- eq.
- eqns.
tblPrefix:
- tbl.
- tbls.
lstPrefix:
- lst.
- lsts.
secPrefix:
- sec.
- secs.
figPrefixTemplate: $$p$$ $$i$$
eqnPrefixTemplate: $$p$$ $$i$$
tblPrefixTemplate: $$p$$ $$i$$
lstPrefixTemplate: $$p$$ $$i$$
secPrefixTemplate: $$p$$ $$i$$
eqnBlockTemplate: |
  +:-------------------------------------------------------------:+------:+
  | $$t$$                                                         | $$i$$ |
  +---------------------------------------------------------------+-------+
eqnIndexTemplate: ($$i$$)
eqnInlineTemplate: $$e$$$$equationNumberTeX$${$$i$$}
eqnBlockInlineMath: false
refIndexTemplate: $$i$$$$suf$$
subfigureRefIndexTemplate: $$i$$$$suf$$ ($$s$$)
secHeaderTemplate: $$i$$$$secHeaderDelim[n]$$$$t$$
secHeaderDelim: 
lofTitle: |
  # List of Figures
lotTitle: |
  # List of Tables
lolTitle: |
  # List of Listings
listOfMetadata: true
figureTemplate: $$figureTitle$$ $$i$$$$titleDelim$$ $$t$$
tableTemplate: $$tableTitle$$ $$i$$$$titleDelim$$ $$t$$
listingTemplate: $$listingTitle$$ $$i$$$$titleDelim$$ $$t$$
lofItemTemplate: |
  $$lofItemTitle$$$$i$$$$listItemTitleDelim$$ $$t$$\
lotItemTemplate: |
  $$lotItemTitle$$$$i$$$$listItemTitleDelim$$ $$t$$\
lolItemTemplate: |
  $$lolItemTitle$$$$i$$$$listItemTitleDelim$$ $$t$$\
listItemTitleDelim: .
crossrefYaml: pandoc-crossref.yaml
subfigureChildTemplate: $$i$$
subfigureTemplate: $$figureTitle$$ $$i$$$$titleDelim$$ $$t$$. $$ccs$$
subfigLabels: alpha a
ccsDelim: ", "
ccsLabelSep: " --- "
ccsTemplate: $$i$$$$ccsLabelSep$$$$t$$
tableEqns: false
autoEqnLabels: false
subfigGrid: false
linkReferences: false
nameInLink: false
equationNumberTeX: \\qquad
eqnDisplayTemplate: $$e$$
eqnInlineTableTemplate: $$e$$
standalone: true
list-of-listings: |
  # List of Listings

  ::: {.list .list-of-lst}
  1\. Listing caption 1\

  2\. Listing caption 2\

  3\. Listing caption 3\

  4\. Listing caption 4\
  :::
list-of-tables: |
  # List of Tables

  ::: {.list .list-of-tbl}
  1\. My table\

  2\. Table\
  :::
list-of-figures: |
  # List of Figures

  ::: {.list .list-of-fig}
  1\. 1\

  2\. 2\

  3\. 3\

  4\. 4\

  5\. 5\

  6\. 6\

  7\. 7\

  8\. 8\

  9\. 9\
  :::
---

![Figure 1: 1](fig1.png){#fig:1}

![Figure 2: 2](fig2.png){#fig:2}

![Figure 3: 3](fig3.png){#fig:3}

![Figure 4: 4](fig4.png){#fig:4}

![Figure 5: 5](fig5.png){#fig:5}

![Figure 6: 6](fig6.png){#fig:6}

![Figure 7: 7](fig7.png){#fig:7}

![Figure 8: 8](fig8.png){#fig:8}

![Figure 9: 9](fig9.png){#fig:9}

::: {#lst:code1 .listing .haskell}
Listing 1: Listing caption 1

``` haskell
main :: IO ()
main = putStrLn "Hello World!"
```
:::

::: {#lst:code2 .listing .haskell}
Listing 2: Listing caption 2

``` haskell
main :: IO ()
main = putStrLn "Hello World!"
```
:::

::: {#lst:code3 .listing .haskell}
Listing 3: Listing caption 3

``` haskell
main :: IO ()
main = putStrLn "Hello World!"
```
:::

::: {#lst:code4 .listing .haskell}
Listing 4: Listing caption 4

``` haskell
main :: IO ()
main = putStrLn "Hello World!"
```
:::

------------------------------------------------------------------------

  a   b   c
  --- --- ---
  1   2   3
  4   5   6

  : Table 1: My table {#tbl:mytable}

  a   b
  --- ---
  1   2

  : Table 2: Table {#tbl:1}

# List of Figures

::: {.list .list-of-fig}
1\. 1\

2\. 2\

3\. 3\

4\. 4\

5\. 5\

6\. 6\

7\. 7\

8\. 8\

9\. 9\
:::

# List of Tables

::: {.list .list-of-tbl}
1\. My table\

2\. Table\
:::

# List of Listings

::: {.list .list-of-lst}
1\. Listing caption 1\

2\. Listing caption 2\

3\. Listing caption 3\

4\. Listing caption 4\
:::
