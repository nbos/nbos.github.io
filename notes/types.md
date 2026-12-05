---
title: "Chunking with Types"
author: Nathaniel Bos
date: 2026-12-05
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
$\pi \in \mathcal{P}$ can resolve this vector of counts into an
individual string.

![](res/chunk/figs/permutation.svg)

The size of the set of permutations $\mathcal{P}$ (its
[variety](https://en.wikipedia.org/wiki/Variety_(cybernetics))) is given
by the [multinomial
coefficient](https://en.wikipedia.org/wiki/Multinomial_theorem#Multinomial_coefficients)

$$V(\mathcal{P}) = {N \choose n_0,n_1,\ldots,n_{m-1}}.$$

The information content of one among an equiprobable set of those is
simply

$$\begin{align}
I(\pi) &= \log(V(\mathcal{P}))\\
	&= \underbrace{\log{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
		_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}
\end{align}$$

where $$N = \sum_{i=0}^{m-1} n_i.$$

### Count-Vector Length

If the number of symbols in the alphabet $m$ and the number of symbols
in the string $N$ are known, then a specific counts vector $\mathrm{\bf
n} \in \mathcal{N}$ is one among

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
&= \underbrace{\log{N + m - 1 \choose m - 1}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf n})\rule{0pt}{2.5ex}}
+ \underbrace{\log{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}.
\end{align}$$

### Construction-Rules Length

In keeping with the format in the [previous
post](chunk.html#format-description), if we started with a set of $m_0$
atomic symbols, then $m - m_0$ symbols are called *joint*-symbols and
identified in the string at consecutive occurences of a pair of
previously defined symbols.

The first of those rules being one among

$$r_{m_0} \in S_{m_0} \times S_{m_0}$$
$$V(S_{m_0} \times S_{m_0}) = (m_0)^2$$

possible pairs, where

$$|S_{m_0}| = m_0,$$

the space of total set of rules $\mathrm{\bf r} = r_{m_0},r_{m_0+1},\ldots,r_{m-1}$ is a product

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
&= \underbrace{2\log\left(\frac{(m-1)!}{(m_0 - 1)!}\right)\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf r})\rule{0pt}{2.5ex}}\\[5pt]
&+ \underbrace{\log{N + m - 1 \choose m - 1}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\mathrm{\bf n})\rule{0pt}{2.5ex}}
+ \underbrace{\log{N \choose n_0,n_1,\ldots,n_{m-1}}\rule[-3ex]{0pt}{0pt}}
	_{\displaystyle\mathrm{len}(\pi)\rule{0pt}{2.5ex}}
\end{align}$$

which makes a complete encoding scheme of known length, assuming codes
for parameters $N$ and $m$ (and perhaps $m_0$ depending on the
implementation) are prepended, taking at most $O(\log n)$ bits for truly
[universal prefix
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

$$\frac{s_0 \in A ~~~~ s_1 \in B}{(s_0,s_1) \in A \times B}.$$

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

## Overview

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
length) is reached.

The following section tackles the scoring of joint types, and
transitions/mutations between them.

## Extending the Categorical Model

To score different mutations of a given joint type to greedily select
the best, we express the length of the whole encoding before and after
the introduction of a joint type and prior and after each possible
mutation of that joint type.

Starting from the format used in the joints-only logic (marked with a
${}^*$) as a sum of code lengths

$$\begin{align}
I^*(m,{\bf n})
\leq~&~ \underbrace{2\log (m-256)\vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle m \vphantom{\prod}}
+ \underbrace{2\log \left(\frac{(m-1)!}{255!}\right)\vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle\mathrm{Rules} \vphantom{\prod}}
+ \underbrace{2\log N\vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle N \vphantom{\prod}}\\[10pt]
&+ \underbrace{\log {N + m - 1 \choose m - 1} \vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle \mathrm{\bf n}: n_0,n_1,\ldots,n_{m-1} \vphantom{\prod}}
+ \underbrace{\log {N \choose n_0,n_1,\ldots,n_{m-1}} \vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle\mathrm{{\bf s} : String\ order} \vphantom{\prod}},
\end{align}$$

the $\mathrm{Rules}$ term is replaced with one defining the joint types
($\mathrm{Types}$) and a new term that counts the information required
to resolve each type back into joints is added ($\mathrm{Resolution}$).

### Joint Types

For introducing individual joints in the previous logic (one left
symbol, one right symbol), two indexes, each with information $\log(m)$,
were sufficient to specify a construction rule, where $m$ is the number
of symbols before the introduction.

Cumulatively for a dictionary of $m$ total symbols, that came out to

$$\begin{align} I^*_{\bf r}(m)
&= \log\left(\prod_{i=256}^{m-1} i^2\right)\\[5pt]
&= \log\left(\left(\frac{(m-1)!}{255!}\right)^2\right)\\[5pt]
&= 2\log\left(\frac{(m-1)!}{255!}\right),
\end{align}$$

assuming we start with 256 atomic symbols (a stream of bytes).

To encode a joint type inductively, each symbol defined so far needs to
be potentially included or excluded, twice (once for each side), pushing
the information per introduction from $2\log(m)$ to $2m$.

Still assuming 256 starting atomic symbols, we get a total

$$\begin{align}
I_{\bf t}(m)
&= 2 \cdot 256 + 2 \cdot 257 + \ldots + 2 \cdot (m - 1) \\[5pt]
&= 2 \left( \sum_{i=1}^{m-1}i - \sum_{i=1}^{255}i \right) \\[5pt]
&= 2 \left( \frac{(m-1)m}{2} - \frac{255 \cdot 256}{2} \right) \\[5pt]
&= (m-1)m - 255 \cdot 256\\[5pt]
&= \underbrace{m^2 - m - 65280 \vphantom{\prod}}
	_{\displaystyle\mathrm{Types} \vphantom{\prod}}
\end{align}$$

### Resolution

Given the final string of symbols, the definition of composite symbols
is no longer sufficient to expand them back into a string of atoms, as
symbols that are joint types now refer to sets of unspecified joints.

For each symbol $t_i$, its
[variety](https://en.wikipedia.org/wiki/Variety_(cybernetics))
is

$$v_i = V(t_i) = \begin{cases}
1 & \text{when }t_i\text{ atomic (fully determined)} \\
|A| \cdot |B| & \text{when }t_i\text{ joint type } A \times B
\end{cases}
$$

which, for joint types, is the number of joints under the type, i.e. the
product of the sizes of its unions.

For each symbol $t_i$, a code of length $$\log v_i$$ is required to
disambiguate each of the joints it is to instantiate into. The number of
instantiation is $n_i$ at the moment of introduction, but as subsequent
introductions create chunks out of this symbol, this count $n_i$ goes
down while the number of joints to disambiguates remain constant, as
disambiguations have to cascade through all parent definitions. We
therefore refer to the count at the time of introduction as $k_i$.

The sum of the lengths of all those codes is:

$$I_{\bf r}({\bf k}, {\bf v}) = \underbrace{\sum_i k_i \log v_i}
_{\displaystyle \mathrm{Resolution} \vphantom{\prod}}$$

and the vector of initial counts $\bf k$ can be reconstructed at
decode-time given the vector of counts $\bf n$ and the definition of
the types $\bf t$ by adding the counts of child symbols to their
parent symbols.

Together, we have the total length of the encoding:

$$\begin{align}
I(m,{\bf n},{\bf k},{\bf v})
\leq~&~ \underbrace{2\log (m-256)\vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle m \vphantom{\prod}}
+ \underbrace{m^2 - m - 65280\vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle\mathrm{{\bf t} : Types} \vphantom{\prod}}
+ \underbrace{2\log N\vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle N \vphantom{\prod}}\\[10pt]
&+ \underbrace{\log {N + m - 1 \choose m - 1} \vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle \mathrm{\bf n}: n_0,n_1,\ldots,n_{m-1} \vphantom{\prod}}
+ \underbrace{\log {N \choose n_0,n_1,\ldots,n_{m-1}} \vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle\mathrm{{\bf s} : String} \vphantom{\prod}}\\[10pt]
&+ \underbrace{\sum_i^{m-1} k_i \log v_i \vphantom{\prod_{\displaystyle i}}}
	_{\displaystyle \mathrm{{\bf r} : Resolution} \vphantom{\prod}}
\end{align}$$

which by reducing in value through strategic type introduction will
result in compression.

### Difference Across Introductions

To score different type introductions against each other, we formulate
the difference in information produced by a single introduction.

First, we ignore the length of the encodings of hyperparameter $m$ and
$\mathrm{Types}$ definitions which are constant regardless of which new
joint type is introduced. Similarly, changes in the length of $N$ are
minimal and occur at intervals of powers of two regardless of the chosen
type structure so we also ignore it for the scoring of types.

We are left with generalizing the difference in length of $\bf n$ and
$\bf s$ from the introduction of a joint

$$(t_0,t_1) \mapsto t_m$$

from [loss](chunk.html#loss-function):

$$\begin{align}
\Delta I^*_{(\mathrm{\bf n},\mathrm{\bf s})}
&= \log \left(\frac
	{(N + m - n_m)!}
	{m\,(N + m - 1)!\,n_m!} \right)\\
&~~~~~+~ \begin{cases}
	\log \left(\frac{\displaystyle n_0!}{\displaystyle (n_0 - 2n_m)!} \right)
	& \text{when } t_0 = t_1 \\
	\log \left(\frac{\displaystyle n_0!\,n_1!}
	{\displaystyle (n_0 - n_m)!\,(n_1 - n_m)!} \right)
	& \text{when } t_0 \neq t_1
\end{cases}
\end{align}$$

to the introduction of a joint type

$$\forall (a,b)\!:\! A\!\times\! B. (a,b) \mapsto t_m$$

with loss:

$$\Delta I_{(\mathrm{\bf n},\mathrm{\bf s})} =
\log \left(\frac
	{(N + m - n_m)!}
	{m\,(N + m - 1)!\,n_m!} \right)
+ \sum_i^{m-1} \log\left(\frac{n_i!}{n_i'!}\right)$$

where $n_i'$ is the updated entry in the counts vector $\bf n$ after the
type introduction, i.e. with however many times symbol $t_i$ appears as
either $a$ or $b$ (as $A$ and $B$ may intersect) subtracted from its
previous count $n_i$.

To this we add the difference in length of resolutions, which is only
the addition of resolutions for $t_m$:

$$\begin{align}\Delta I_{\bf r}
&= \sum_i^m k_i \log v_i - \sum_i^{m-1} k_i \log v_i\\
&= k_m \log v_m
\end{align}$$

which, at the time of introduction, is the same as

$$n_m \log v_m$$

<div id="loss-formula">
All together, we get:

$$\begin{align}
\Delta I_{(\mathrm{\bf n},\mathrm{\bf s},\mathrm{\bf r})}
	&= \Delta I_{(\mathrm{\bf n},\mathrm{\bf s})} + \Delta I_{\bf r} \\[5pt]
	&= \log \left(\frac
	{(N + m - n_m)!}
	{m\,(N + m - 1)!\,n_m!} \right)
+ \sum_i^{m-1} \log\left(\frac{n_i!}{n_i'!}\right)\\
&~~~~~+~ n_m \log v_m.
\end{align}$$
</div>

### Difference Across Mutations

As stated before, instead of evaluating the loss on all possible types,
we apply mutations to a randomly sampled type, again in a greedy
manner. For each type, there is a $O(m)$ sized set of valid mutations:
either adding or removing each symbol in the alphabet to each side's
union, unless they would produce isolated vertices, in which case pairs
are added or removed together.

We evaluate the difference in code length incurred by each mutation
individually, computing the difference in the difference in code length
on the whole serialization.

$$\begin{align}
\Delta\Delta I_{(\mathrm{\bf n},\mathrm{\bf s},\mathrm{\bf r})}
&= \Delta I_{(\mathrm{\bf n},\mathrm{\bf s},\mathrm{\bf r})}'
	- \Delta I_{(\mathrm{\bf n},\mathrm{\bf s},\mathrm{\bf r})}\\[10pt]
&= \log \left(\frac{(N + m - n_m')!}{n_m'!} \right)
+ \sum_i^{m-1} \log\left(\frac{n_i!}{n_i''!}\right)
+ n_m' \log v_m' \\
&~~~~~ - \log \left(\frac{(N + m - n_m)!}{n_m!} \right)
- \sum_i^{m-1} \log\left(\frac{n_i!}{n_i'!}\right)
- n_m \log v_m\\[10pt]
&= \log \left(\frac{(N + m - n_m')!\,n_m!}{(N + m - n_m)!\,n_m'!} \right)
+ \sum_i^{m-1} \log\left(\frac{n_i'!}{n_i''!}\right)\\
&~~~~~+~ n_m' \log v_m' - n_m \log v_m
\end{align}$$

where $n_i'$ and $n_i''$ are the updated symbol counts of a symbol $s_i$
by the introduction before and after the mutation,
respectively. Original counts $n_i$ (prior to the type introduction) of
affected symbols cancel out and so do every count for symbols that don't
have their counts affected ($\log\!\frac{n!}{n!} = 0$).

With this compact formula, mutations can be incrementally added in a
greedy fashion until a minimum/maximum is reached (i.e. [hill
climbing](https://en.wikipedia.org/wiki/Hill_climbing)) or, to
accelerate the process, all mutations with a negative loss can be added
at once (if we make sure to enumerate a set of entirely independent
mutations) and advance the state of the type to be introduced in
alternating phases of evaluation and selection
(i.e. [expectation-maximization](https://en.wikipedia.org/wiki/Expectation%E2%80%93maximization_algorithm))
until the minimum is reached.
