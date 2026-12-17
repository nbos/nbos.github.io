---
title: "Chunking with Types"
author: Nathaniel Bos
date: 2026-12-07
summary: (Draft)
---

In a [previous post](chunk.html), we showed that extending a simple
[categorical](https://en.wikipedia.org/wiki/Categorical_distribution)
text model by inductively introducing the count of co-occurrences of
pairs of symbols could lead to meaningful-looking
[constructions](https://en.wikipedia.org/wiki/Chunking_(psychology)) and
effective compression---in a way similar to
[Re-Pair](https://en.wikipedia.org/wiki/Re-Pair).

Here, we complete the logic of the model with the dual operation of
construction,
[categorization](https://en.wikipedia.org/wiki/Cognitive_categorization).

<style>
  .table-wrap th {
    padding-block: 1.5rem;
  }
</style>
::: {.table-wrap}
| [Boolean](https://en.wikipedia.org/wiki/Boolean_algebra)                   | [Type Theory](https://en.wikipedia.org/wiki/Type_theory)   | [Grammar Rule](https://en.wikipedia.org/wiki/Chomsky_normal_form) | Cognitive                                                                                         |
|----------------------------------------------------------------------------|------------------------------------------------------------|-------------------------------------------------------------------|---------------------------------------------------------------------------------------------------|
| [Conjunction](https://en.wikipedia.org/wiki/Logical_conjunction) ($\land$) | [Product Type](https://en.wikipedia.org/wiki/Product_type) | $$A \to BC$$                                                      | [Chunking](https://en.wikipedia.org/wiki/Chunking_(psychology))<br>(whole from parts)             |
| [Disjunction](https://en.wikipedia.org/wiki/Logical_disjunction) ($\lor$)  | [Sum Type](https://en.wikipedia.org/wiki/Tagged_union)     | $$A \to a$$                                                       | [Categorization](https://en.wikipedia.org/wiki/Cognitive_categorization)<br>(instances of a type) |
:::

While chunking was formalized as the recording of symbol co-occurrences
(re-introduced as *joint*-symbols), categorization intuitively
corresponds to [sets of possible
symbols](https://en.wikipedia.org/wiki/Enumerated_type), or a
[type](https://en.wikipedia.org/wiki/Typology) of symbol.

## Definition

We work our way backward from the concrete instantiation of the string
towards the abstractions of the model, appending terms into a sum of
total information content.

### Permutation Length

If the
[multiplicities](https://en.wikipedia.org/wiki/Multiplicity_(mathematics))
$\mathrm{\bf n}$ (henceforth *counts*) containing individual counts
$n_0, n_1, ... n_{m-1}$ of a set of symbols is known, e.g.

![](res/chunk/figs/counts-fig.svg)

then a [multiset
permutation](https://en.wikipedia.org/wiki/Permutation#Permutations_of_multisets)
$\pi \in M\!S\!P(\mathrm{\bf n})$ can resolve this vector of counts into an
individual string.

![](res/chunk/figs/permutation.svg)

The size of the set of permutations $M\!S\!P(\mathrm{\bf n})$ (its
[variety](https://en.wikipedia.org/wiki/Variety_(cybernetics))) is given
by the [multinomial
coefficient](https://en.wikipedia.org/wiki/Multinomial_theorem#Multinomial_coefficients)

$$V(M\!S\!P(\mathrm{\bf n})) = {N \choose n_0,n_1,\ldots,n_{m-1}}.$$

The information content of one among an equiprobable set of those is
simply

$$\begin{align}
I(\pi) &= \log(V(M\!S\!P(\mathrm{\bf n})))\\
	&= \underbrace{\log\!{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
		_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}
\end{align}$$

where $$N = \sum_{i=0}^{m-1} n_i.$$

### Count Vector Length

If the number of symbols in the alphabet $m$ and the number of symbols
in the string $N$ are known, then a specific counts vector $\mathrm{\bf
n} \in \mathcal{N}(N,m)$ is one among

$$V(\mathcal{N}(N,m)) = {N + m - 1 \choose m - 1}$$

as given by the so-called
[stars-and-bars](https://en.wikipedia.org/wiki/Stars_and_bars_(combinatorics))
method, giving a [binomial
coefficient](https://en.wikipedia.org/wiki/Binomial_coefficient) for the
number of [combinations](https://en.wikipedia.org/wiki/Combination) of
$N$ elements $\star$ and $m-1$ separating bars $|$, e.g.

$$\star
\hspace{0.5em} | \hspace{0.5em} \star \star \star
\hspace{0.5em} | \hspace{0.5em} \star \star
\hspace{0.5em} | \hspace{0.5em} \star$$

which is also sometimes called the [multiset
coefficient](https://en.wikipedia.org/wiki/Combination#Number_of_combinations_with_repetition):

$$\begin{align}
\left(\!\!\!{m \choose N}\!\!\!\right) &= {m+N-1 \choose N}\\
	&= \frac{(m+N-1)!}{N!\,(m-1)!}\\
	&= {N + m - 1 \choose m - 1}.
\end{align}$$

This brings us to information

$$\begin{align}
I(\mathrm{\bf n},\pi)
&= \underbrace{\log\!{N + m - 1 \choose m - 1}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf n})\rule{0pt}{2.5ex}}
+ \underbrace{\log\!{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}.
\end{align}$$

### Construction Rules Length

In keeping with the format in the [previous
post](chunk.html#format-description), if we started with a set of $m_0$
atomic symbols, then $m - m_0$ symbols are called *joint*-symbols and
identified in the string at consecutive occurences of a pair of
previously defined symbols.

$$r_i ~~:~~ (s_a,s_b) \mapsto s_i ~~~~\mathrm{where}~~~~ a,b < i$$

The first of those rules being one among

$$r_{m_0} \in S_{m_0} \times S_{m_0}$$
$$V(S_{m_0} \times S_{m_0}) = (m_0)^2$$

possible pairs, where

$$|S_{m_0}| = m_0,$$

the space of total set of rules $\mathrm{\bf r} =
r_{m_0},r_{m_0+1},\ldots,r_{m-1}$ is a product

$$\begin{align}
V(\mathrm{\bf r}) &= (m_0)^2 \cdot (m_0 + 1)^2 \cdot (m_0 + 2)^2 \cdots\\
&= \prod_{i=m_0}^{m-1} i^2\\
&= \left(\frac{(m-1)!}{(m_0 - 1)!}\right)^2
\end{align}$$

which is information

$$\begin{align}
I(\mathrm{\bf r}) &= \log \left[\left(\frac{(m-1)!}{(m_0 - 1)!}\right)^2\right]\\
&= 2\log \left(\frac{(m-1)!}{(m_0 - 1)!}\right).
\end{align}$$

This brings us to

$$\begin{align}
I(\mathrm{\bf r},\mathrm{\bf n},\pi)
&= \underbrace{2\log\!\left(\frac{(m-1)!}{(m_0 - 1)!}\right)\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf r})\rule{0pt}{2.5ex}}\\[5pt]
&+ \underbrace{\log\!{N + m - 1 \choose m - 1}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf n})\rule{0pt}{2.5ex}}
+ \underbrace{\log\!{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}
\end{align}$$

which makes a complete encoding scheme of known length, assuming codes
for parameters $N$ and $m$ (and perhaps $m_0$ depending on the
implementation) are pre-pended, taking an at most $O(\log n)$ bits for
truly [universal prefix
codes](https://en.wikipedia.org/wiki/Universal_code_(data_compression)).

[It was shown](chunk.html#results) that simply adding the rule that
minimized this function lead to minimization of total code
length---i.e. compression---effectively replicating the
[Re-Pair](https://en.wikipedia.org/wiki/Re-Pair) compression scheme.

We will now show that introducing categories or types of symbols
independently, and mirroring the construction of symbols is vacuous,
motivating a synthesis of both operations into *joint* types.

### Symbol Re-categorization Doesn't Improve the Model

Similarly to the way permutations (and their
[coefficients](https://en.wikipedia.org/wiki/Multinomial_theorem#Multinomial_coefficients))
compose, mutating a categorical distribution by re-classifying symbols
always has an *insignificant* effect on the total code length once the
appropriate codes to resolve the introduced ambiguity are added.

#### Demonstration

Say, for whichever reason, we place $\ell$ symbols under a [union
type](https://en.wikipedia.org/wiki/Union_type)-like construction $U =
\{s_0,s_1,...,s_{\ell-1}\}$ with a cumulative count

$$n_U = \sum_{i=0}^{\ell-1}n_i,$$

moving their counts to a secondary counts vector produces a combined
description length:

$$\begin{align}
I(\mathrm{\bf n})
&= \log {N - n_U + m - \ell - 1 \choose m - \ell - 1}
	+ \log {n_U + \ell - 1 \choose \ell - 1}\\[5pt]
&= \log \left[ {N - n_U + m - \ell - 1 \choose m - \ell - 1}
	{n_U + \ell - 1 \choose \ell - 1} \right].
\end{align}$$

Similarly, removing those counts from the encoding of the permutation
and adding them to a disambiguating permutation separates the
coefficient:

$$\begin{align}
I(\mathrm{\bf s})
&= \log {N - n_U\choose n_\ell,n_{\ell+1},\ldots,n_{m-1}}
	+ \log {n_U\choose n_0,n_1,\ldots,n_{\ell-1}} \\[5pt]
&= \log \left[ {N - n_U\choose n_\ell,n_{\ell+1},\ldots,n_{m-1}}
	{n_U\choose n_0,n_1,\ldots,n_{\ell-1}} \right],
\end{align}$$

which, by [Vandermonde's
identity](https://en.wikipedia.org/wiki/Vandermonde%27s_identity)

$${m+n \choose r}=\sum _{k=0}^{r}{m \choose k}{n \choose r-k},$$

are approximately equal to the initial code length. Respectively,

$$\begin{align}
I(\mathrm{\bf n})
&= \log \left[ {N - n_U + m - \ell - 1 \choose m - \ell - 1}
	{n_U + \ell - 1 \choose \ell - 1} \right]\\[5pt]
&= \log {N+m \choose m},
\end{align}$$

and

$$\begin{align}
I(\mathrm{\bf s})
&= \log \left[ {N - n_U\choose n_\ell,n_{\ell+1},\ldots,n_{m-1}}
	{n_U\choose n_0,n_1,\ldots,n_{\ell-1}} \right]\\[5pt]
&= \log {N \choose n_0,n_1,\ldots,n_{m-1}}.
\end{align}$$

The bottom line is that in combinatorics, permutations are constant
under hierarchical decompositions which, for our application, indicates
that unions wouldn't pay off their added cost, at least by themselves.

### Joint Types

The way to make unions work for us is to put them into joints.
<!-- Categorization is only useful in the context of chunking. -->

Where the naive union appreared as a type or class of symbols in the
alphabet:

![](res/types/figs/subset.svg)

we instead look for such classes in pairs---a "joint-of-unions"---such
that they have a relatively high number of joints between them.

As a [graph](https://en.wikipedia.org/wiki/Graph_theory), the set of
joint occurrences of symbols in a string form edges in a [bipartite
graph](https://en.wikipedia.org/wiki/Bipartite_graph) connecting left
and right symbols. Then, we are looking for a subgraph with high
connectivity.

![](res/types/figs/bipartite-joint.svg)

Logically, this is a [type](https://en.wikipedia.org/wiki/Type_theory)
for joint symbols. Specifically, this is simply a [product
type](https://en.wikipedia.org/wiki/Product_type) containing the set of
joints corresponding to the [Cartesian
product](https://en.wikipedia.org/wiki/Cartesian_product) of the left
and right union types:

$$\frac{s_a \in A ~~~~ s_b \in B}{(s_a,s_b) \in A \times B}.$$

Loosely speaking, the unions still don't work themselves to reduce the
size of codes---it's only that through the introduction of the joint,
unions will allow joint types to be defined between groups of symbols
which, individually, would lack the numbers to justify the introduction
of a construction rule for all the individual joints that the type
covers.

Furthermore, if the same (or similar) unions are repeatedly used for
different joint types, the compressor is incentivized to find
correlations, and possibly merging and/or organizing them in a
hierarchy, leading to what could be seen as the reason for a type
structure, or ontology.

### Joint Types Length

Going from joint to joint type brings an increase in complexity for the
encoding of each type, assuming we represent the space equiprobably

<style>
  .table-wrap th {
    padding-block: 1.5rem;
  }
</style>
::: {.table-wrap}
|                        | Joint rules ($\mathrm{\bf r}$)                  | Joint Types ($\mathrm{\bf t}$)                   |
|------------------------|-------------------------------------------------|--------------------------------------------------|
| Space                  | $$(a,b) : S \times S$$                          | $$(A,B) : \mathcal{P}(S) \times \mathcal{P}(S)$$ |
| Variety                | $$m^2$$                                         | $$2^{2m}$$                                       |
| Code length<br>(one)   | $$2\log m$$                                     | $$2m$$                                           |
| Code length<br>(total) | $$2\log\!\left(\frac{(m-1)!}{(m_0 - 1)!}\right)$$ | $$m(m-1) - m_0(m_0-1)$$                          |
| Complexity<br>(total)  | $$O(m\log m)$$                                  | $$O(m^2)$$                                       |
:::

according to:

$$\begin{align}
I({\bf t})
&= 2m_0 + 2(m_0+1) + \ldots + 2(m - 1) \\[5pt]
&= 2 \left( \sum_{i=1}^{m-1}i - \sum_{i=1}^{m_0-1}i \right) \\[5pt]
&= 2 \left( \frac{(m-1)m}{2} - \frac{(m_0-1)m_0}{2} \right) \\[5pt]
&= \underbrace{m(m-1) - m_0(m_0-1) \vphantom{\prod}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf t}) \vphantom{\prod}}.
\end{align}$$

Introducing a $O(m^2)$ term to the length formula being intuitively a
bad idea, we assume that the size of the subsets will remain small or at
least constant, as $m$ increases and opt for a size-factored encoding
(size + [combination](https://en.wikipedia.org/wiki/Combination)) which
is more economical when the number of specified elements ([pop.
count](https://en.wikipedia.org/wiki/Hamming_weight)) is relatively
low---or relatively high.

![](res/types/plots/size-factored.svg)

which tends towards the [entropy function of the
Bernoulli](https://en.wikipedia.org/wiki/Binary_entropy_function)

$$H(p) = -p\log p -(1-p)\log(1-p)$$

For an approximately constant subset size $|A_i| \approx |B_i|$ for all
$i$, as $m\to\infty$, the difference between $-p\log p - q\log q$ and
$m$ becomes asymptotically large as we approach the a "ratio chosen" of
$0$.

$$V_n = \prod_{i=0}^{n-1} \binom{m_0 + \sum_j |A_j||B_j|}{|A_i|}\binom{m_0 + \sum_j |A_j||B_j|}{|B_i|}$$

<style>
  .table-wrap th {
    padding-block: 1.5rem;
  }
</style>
::: {.table-wrap}
|                        | Joint Types<br>(naive)  | Joint Types<br>(size-factored)                                                                                                                                      |
|------------------------|-------------------------|---------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| Code length<br>(one)   | $$2m$$                  | $$2\log m + \log\!{m \choose \vert A\vert } + \log\!{m \choose \vert B\vert }$$                                                                                         |
| Code length<br>(total) | $$m(m-1) - m_0(m_0-1)$$ | $$\sum_{i=0}^m \left[ 2\log m_i + \log\!{m_i \choose \vert A_i\vert } ... \right]$$ $$\mathrm{where}\ \ m_i = m_0 + \sum_{j=0}^{i-1} \vert A_j\vert \vert B_j\vert $$ |

which is still $O(m^2)$, because degenerate selections $A_i$ and $B_i$

$$\mathrm{len}(\mathrm{\bf t})
= \sum_{i=0}^{m-1}\left[ 2\log m_i + \log\!{m_i \choose |A_i|} + \log\!{m_i \choose |B_i|}\right]\rule[-3.5ex]{0pt}{0pt}$$

which brings us to

$$\begin{align}
I(\mathrm{\bf t},\mathrm{\bf n},\pi)
&= \underbrace{\sum_{i=0}^{m-1}\left[ 2\log m_i + \log\!{m_i \choose |A_i|} + \log\!{m_i \choose |B_i|}\right]\rule[-3.5ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf t})\rule{0pt}{2.5ex}}\\[5pt]
&+ \underbrace{\log\!{N + m - 1 \choose m - 1}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf n})\rule{0pt}{2.5ex}}
+ \underbrace{\log\!{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}
\end{align}$$

### Difference Across Introduction

At any point in the construction of the model, however, we only consider
the difference between this length and the one following a potential
joint type introduction, meaning we look at the delta

$$\begin{align}\Delta I(\mathrm{\bf t},\mathrm{\bf n},\pi)
&= I(\mathrm{\bf t}',\mathrm{\bf n}',\pi') - I(\mathrm{\bf t},\mathrm{\bf n},\pi)\\
&= \Delta I(\mathrm{\bf t}) + \Delta I(\mathrm{\bf n}) + \Delta I(\pi)
\end{align}$$

where

$$\begin{align} \Delta I(\pi)
&= I(\pi') - I(\pi)\\
&= \log\!{N' \choose n_0',n_1',\ldots,n_{m-1}'} - \log\!{N \choose n_0,n_1,\ldots,n_{m-1}}\\
&= \log\!\left(\frac{N'!}{N!}\right) + \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)
\end{align}$$

and

$$\begin{align} \Delta I(\mathrm{\bf n})
&= I(\mathrm{\bf n}') - I(\mathrm{\bf n})\\
&= \log\!{N' + m' - 1 \choose m' - 1} - \log\!{N + m - 1 \choose m - 1}\\
&= \log\!\left(\frac{(N' + m' - 1)!\,(m-1)!}{(N + m - 1)!\,(m'-1)!}\right)
	+ \log\!\left(\frac{N!}{N'!}\right)
\end{align}$$

which simplify to

$$\begin{align} \Delta I(\mathrm{\bf n},\pi)
&= \log\!\left(\frac{(N' + m' - 1)!\,(m-1)!}{(N + m - 1)!\,(m'-1)!}\right)
	+ \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)\\[5pt]
&= \log\!\left(\frac{(N - n_m + m + |A||B| - 1)!\,(m-1)!}{(N+m-1)!\,(m+|A||B|-1)!}\right)\\
&\rule{11.5pt}{0pt}+ \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)\\[5pt]
&= \log\!\left(\frac{(N - n_m + m + |A||B| - 1)!}{\rule{46.5pt}{0pt}(m+|A||B|-1)!}\right)\\
&\rule{11.5pt}{0pt}+ \log\!\left(\frac{~~~~~~~~(m-1)!}{(N+m-1)!}\right) + \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right).
\end{align}$$

Adding the term for the encoding of a new type

$$\begin{align} \Delta I(\mathrm{\bf t},\mathrm{\bf n},\pi)
&= 2\log m + \log\!{m \choose |A|} + \log\!{m \choose |B|}\\
&\rule{11.5pt}{0pt}+ \log\!\left(\frac{(N - n_m + m + |A||B| - 1)!}{\rule{46.5pt}{0pt}(m+|A||B|-1)!}\right)\\
&\rule{11.5pt}{0pt}+ \log\!\left(\frac{~~~~~~~~(m-1)!}{(N+m-1)!}\right) + \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)\\[5pt]
&= 2\log m + \log\!\left(\frac{(m!)^2}{|A|!\,|B|!\,(m-|A|)!\,(m-|B|)!}\right)\\
&\rule{11.5pt}{0pt}+ \log\!\left(\frac{(N - n_m + m + |A||B| - 1)!}{\rule{46.5pt}{0pt}(m+|A||B|-1)!}\right)\\
&\rule{11.5pt}{0pt}+ \log\!\left(\frac{~~~~~~~~(m-1)!}{(N+m-1)!}\right) + \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)
\end{align}$$

which makes the exact loss of a joint type introduction---negatve if the
introduction improves the model.

For a simpler function to evaluate a type candidate $A \times B$, we can
drop the terms constant given $N$ and $m$:

$$\Delta I(\mathrm{\bf t},\mathrm{\bf n},\pi) = \mathcal{L}(A,B,\mathrm{\bf n}) + C(N,m)$$

$$\boxed{~\rule[-43pt]{0pt}{92pt}\begin{align}
\mathcal{L}(A,B,\mathrm{\bf n})
&= -\log(|A|!) -\log((m-|A|)!) \\
&\rule{11.5pt}{0pt}-\log(|B|!)  -\log((m-|B|)!)\\
&\rule{11.5pt}{0pt}+ \log\!\left(\frac{(N - n_m + m + |A||B| - 1)!}{\rule{46.5pt}{0pt}(m+|A||B|-1)!}\right)\\
&\rule{11.5pt}{0pt}+ \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)
\end{align}~}$$

$$\begin{align}\mathrm{where} ~~~~ C(N,m)
&= 2\log m + 2\log (m!) \\
&~~~~+ \log\!\left(\frac{~~~~~~~~(m-1)!}{(N+m-1)!}\right)\\[5pt]
&= 4\log m + 3\log ((m-1)!)\\
&~~~~- \log((N+m-1)!)
\end{align}$$

By component, we have a loss on the encoding of the type, a function of
the sizes of unions $A$ and $B$:

$$\begin{align}
\mathcal{L}_\mathrm{\bf t}(A,B,m) &= -\log(|A|!) -\log((m-|A|)!) \\
&\rule{11.5pt}{0pt}-\log(|B|!)  -\log((m-|B|)!),
\end{align}$$

a loss on the encoding of the count vector, a function of the size the
unions and the number of joints $n_m$ under the type $A \times B$:

$$\mathcal{L}_\mathrm{\bf n}(A,B,\mathrm{\bf n})
= \log\!\left(\frac{(N - n_m + m + |A||B| - 1)!}
	               {\rule{46.5pt}{0pt}(m+|A||B|-1)!}\right),$$

and a loss on the encoding of the multiset permutation, a function of
symbol counts

$$\mathcal{L}_\pi(\mathrm{\bf n})
= \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right),$$

a loop that, in practice, can be limited to only the affected symbol
counts (those where $n_i' \neq n_i$), because $\log 1 = 0$.

## Type Evolution

Unlike the enumeration of all joints which is a $O(n^2)$ operation, the
enumeration of [all pairs of subsets of two
sets](https://en.wikipedia.org/wiki/Power_set) is exponential at
$O(2^n)$ and computationally unreachable for all but very small
alphabets.

We therefore skip the description of an exact greedy algorithm and
instead rely on [hill
climbing](https://en.wikipedia.org/wiki/Hill_climbing) with a fixed
number of random initializations to produce good-enough joint types.

Hill-climbing consists of:

1) generating a random type (details moved to a [separate
note](tight.html)), and

2) mutating those types greedily until a local maximum (minimum code
length) is reached for this introduction.

We repeat this hill-climbing procedure, introducing joint types to the
model, until no introduction is found that reduces the code length.

### Difference Across Mutation

To avoid re-computing the loss $\mathcal{L}$ for each candidate
mutation, we compute the difference in the function between successive
states of the evolution of a type $A \times B$.

We consider a set of atomic mutations, where every symbol out of a union
may be $\texttt{Add}$ed to it and every symbol in a union may be
removed ($\texttt{Del}$eted) from it. This gives us 4 types of
mutations:

$$\mu : \mathrm{\bf Mut} = \begin{cases}
~\texttt{AddA } s\\
~\texttt{AddB } s\\
~\texttt{DelA } s\\
~\texttt{DelB } s
\end{cases}$$

Each mutation has the effect of adding or removing from the joint type
$A \times B$ (a bipartite subgraph) all joints (edges) between the
affected symbol (a vertex) and any in-symbol (member of the
union/subset) of the opposite side.

Graph

![$$\mathrm{\bf String} = (S,\mathrm{\bf Jts})$$](res/types/figs/bipartite.svg)

where

$$\mathrm{\bf Jts} \subseteq S \times S$$

is the set of edges in the graph, or joints (consecutive symbols) in the
text.

Since we only consider those atomic mutations, any mutation with no
affected joint is automatically either an improvement (for vacuous
$\texttt{Del}$s) or deterioration (for vacuous $\texttt{Add}$s). We
avoid having to consider vacuous $\texttt{Del}$s by generating "tight"
graphs (types) at initialization-time, containing no "dangling" symbol
with no joint in the string, and vacuous $\texttt{Add}$ are never chosen
on the basis that they cannot improve the code length of the model: they
increase the complexity of the definition of types, but do not reduce
the complexity of the encoding of the counts vector or the permutation.

Since this places out of each of hill climbing any joint without a path
(in the graph) to the working type, a set of joints which could be
an arbitrarily large, we also consider---

$$\mu : \mathrm{\bf Mut} = \begin{cases}
~\texttt{AddA } s\\
~\texttt{AddB } s\\
~\texttt{Add2 } s\ s\\
~\texttt{DelA } s\\
~\texttt{DelB } s\\
~\texttt{Del2 } s\ s\\
\end{cases}$$

According to

<style>
  .spacer {
    margin-bottom: 2.5em;
  }
</style>

$$\frac{s_a \notin A ~~~~~~ \exists s_b \in B.(s_a,s_b) \in \mathrm{\bf Jts}}
{\texttt{AddA }s_a \in \mathrm{\bf Mut}}$$

::: {.spacer}
:::

$$\frac{s_b \notin B ~~~~~~ \exists s_a \in A.(s_a,s_b) \in \mathrm{\bf Jts}}
{\texttt{AddB }s_b \in \mathrm{\bf Mut}}$$

::: {.spacer}
:::

$$\frac{\stackrel{\displaystyle s_a \notin A ~~~~~~ s_b \notin B ~~~~~~ (s_a,s_b) \in \mathrm{\bf Jts}\rule[-5pt]{0pt}{0pt}}
{\nexists s_a' \in A.(s_a',s_b) \in \mathrm{\bf Jts} ~~~~~~
\nexists s_b' \in A.(s_a,s_b') \in \mathrm{\bf Jts}}}
{\texttt{Add2 }s_a\ s_b \in \mathrm{\bf Mut}}$$

::: {.spacer}
:::

$$\frac{s_a \in A ~~~~~~ \mathrm{\bf Dep}(s_a,B) = \emptyset}
{\texttt{DelA }s_a \in \mathrm{\bf Mut}}$$

::: {.spacer}
:::

$$\frac{s_b \in B ~~~~~~ \mathrm{\bf Dep}(s_b,A) = \emptyset}
{\texttt{DelB }s_b \in \mathrm{\bf Mut}}$$

::: {.spacer}
:::

$$\frac{\stackrel{\displaystyle s_a \in A ~~~~~~ s_b \in B\rule[-5pt]{0pt}{0pt}}
{s_a \in \mathrm{\bf Dep}(s_b,A) ~~~~~~ s_b \in \mathrm{\bf Dep}(s_a,B)}}
{\texttt{Del2 }s_a\ s_b \in \mathrm{\bf Mut}}$$

This gives each joint at least one path to inclusion or exclusion.

We get mutation-level loss as three terms:

$$\begin{align}
\Delta\mathcal{L}_\mathrm{\bf t}
&= \mathcal{L}_\mathrm{\bf t}' - \mathcal{L}_\mathrm{\bf t} \\[5pt]
&= -\log(|A'|!) -\log((m-|A'|)!) \\
&\rule{11.5pt}{0pt}-\log(|B'|!) -\log((m-|B'|)!)\\
&\rule{11.5pt}{0pt}+\log(|A|!)  +\log((m-|A|)!) \\
&\rule{11.5pt}{0pt}+\log(|B|!)  +\log((m-|B|)!)\\[5pt]
&= \begin{cases}
\log\!\left(\dfrac{m-|A|}{|A|+1}\right)                   & \text{for }\texttt{AddA} \\
\log\!\left(\dfrac{m-|B|}{|B|+1}\right)                   & \text{for }\texttt{AddB} \\
\log\!\left(\dfrac{(m-|A|)(m-|B|)}{(|A|+1)(|B|+1)}\right) & \text{for }\texttt{Add2} \\
\log\!\left(\dfrac{|A|}{m-|A|+1}\right)                   & \text{for }\texttt{DelA} \\
\log\!\left(\dfrac{|B|}{m-|B|+1}\right)                   & \text{for }\texttt{DelB} \\
\log\!\left(\dfrac{|A||B|}{(m-|A|+1)(m-|B|+1)}\right)     & \text{for }\texttt{Del2}
\end{cases}
\end{align}$$

:::{.spacer}
:::

$$\begin{align}
\Delta\mathcal{L}_\mathrm{\bf n}
&= \Delta\mathcal{L}_\mathrm{\bf n}' - \Delta\mathcal{L}_\mathrm{\bf n}\\[5pt]
&= \log\!\left(\frac{(N - n_m' + m + |A'||B'| - 1)!}
{(N - n_m + m + |A||B| - 1)!}\right)\\
&~~~~ + \log\!\left(\frac{(m+|A||B|-1)!}
	{(m+|A'||B'|-1)!}\right)
\end{align}$$

:::{.spacer}
:::

$$\begin{align}
\Delta\mathcal{L}_\pi
&= \mathcal{L}_\pi' - \mathcal{L}_\pi \\
&= \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i''!}\right)
- \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!}{n_i'!}\right)\\
&= \sum_{i=0}^{m-1}\log\!\left(\frac{n_i!\,n_i'!}{n_i''!\,n_i!}\right)\\
&= \sum_{i=0}^{m-1}\log\!\left(\frac{n_i'!}{n_i''!}\right).
\end{align}$$
