---
title: "Counting Trees"
author: Nathaniel Bos
date: 2026-11-24
edit: 2026-11-30
---

The [formal language](https://en.wikipedia.org/wiki/Formal_language) of
balanced strings of brackets

$$\mathcal{D} = \{~\epsilon,\,\texttt{()},\,\texttt{(())},\,\texttt{()()},
\,\texttt{((()))},\,\texttt{(()())},\,...~\}$$

is named the [Dyck
language](https://en.wikipedia.org/wiki/Dyck_language). Its member
strings, called **Dyck words**, always have for a given length $2n$, a
matching set of $n$ opening brackets and $n$ closing brackets.

Any string with a prefix containing more closing than opening brackets,
like

$$\texttt{)()(} ~\notin~ \mathcal{D}$$

is excluded from this language.

The *number* of Dyck words of a given length $2n$ is given by the
$n$<sup>th</sup> [Catalan
number](https://en.wikipedia.org/wiki/Catalan_number)

$$|\mathcal{D_n}| = C_n,$$

defined as:

$$\begin{align}
C_n &= \frac{1}{n+1}{2n \choose n}\\[5pt]
	&= \frac{1}{n+1}\frac{(2n)!}{n!\,n!}\\[5pt]
	&= \frac{(2n)!}{(n+1)!\,n!},
\end{align}$$

a function on integers $n \ge 0$, making the rapidly growing
[series](https://oeis.org/A000108):

```
+-----+---+---+---+---+----+----+-----+-----+-----
| n   | 0   1   2   3    4   5     6     7    ...
+-----+---+---+---+---+----+----+-----+-----+-----
| C_n | 1   1   2   5   14   42   132   429   ...
+-----+---+---+---+---+----+----+-----+-----+-----
```

We are interested in these numbers since Dyck words have a one-to-one
mapping on different classes of trees. Being able to count them allows
us to rank and unrank---and therefore efficiently serialize
(i.e. compress)---tree data structures.

We show three such mappings below.

## Rooted, Ordered Trees

Trees which are rooted (as is usually expected of trees) and ordered
(meaning sibling order is significant) map naturally onto Dyck words by
interpreting the nesting of parentheses as parent and children in the
tree, with empty sets $\texttt{()}$ corresponding to leaves.

| ![](res/trees/general/t1.svg)                   |
|:------------------------------------------------|
| $$\mathcal{D_3}\texttt{[0]} = \texttt{((()))}$$ |

The order of the concatenation of sub-Dyck expression is preserved as
order of sibling sub-trees. For $\mathcal{D_3}\texttt{[1,2,3]}$:

| ![](res/trees/general/t2.svg) | ![](res/trees/general/t3.svg) | ![](res/trees/general/t4.svg) |
|:-----------------------------:|:-----------------------------:|:-----------------------------:|
| $$\texttt{(()())}$$           | $$\texttt{(())()}$$           | $$\texttt{()(())}$$           |
|                               |                               |                               |

Although every pair of parentheses can be thought of as a node, the root
node does not appear as such in the word, but can be thought of as an
implicit overarching pair of brackets.

| ![](res/trees/general/t5.svg)                   |
|:------------------------------------------------|
| $$\mathcal{D_3}\texttt{[4]} = \texttt{()()()}$$ |

Meaning that for Dyck words of length $2n$, with cardinality given by
ethe Catalan number $C_n$, we have the class of ordered trees of $n+1$
nodes, or $n$ non-root nodes.

## Binary Trees

Binary trees, in the simplest sense, have for each node either a left
child, a right child, or both, unless the node is a leaf. This means
that we differentiate between a left- or right-child even if that node
has no siblings (unlike in the previous section).

These binary trees map onto non-binary trees through the so called
["left-child right-sibling
representation"](https://en.wikipedia.org/wiki/Left-child_right-sibling_binary_tree).

Every first child connection of the non-binary tree is introduced as a
node to the left (or root) of its parent and each successive sibling is
introduced as a node to the right (child) of its previous sibling.

| ![](res/trees/binary/t1.svg)                    | ![](res/trees/binary/t2.svg)                    |
|:-----------------------------------------------:|:-----------------------------------------------:|
| $$\mathcal{D_3}\texttt{[0]} = \texttt{((()))}$$ | $$\mathcal{D_3}\texttt{[1]} = \texttt{(()())}$$ |

In other words, to get a binary tree from a non-binary tree:

1. Discard the root node and its edges;
2. Discard all edges besides those going from the first sibling to its
   parent (left-child);
3. Connect with an edge every sibling after the first to its previous
   sibling (right-sibling);
4. Rotate tree 45° clockwise (child-parent edges go on the left,
   sibling-sibling edges go on the right).

| ![](res/trees/binary/t3.svg)                     |
|:------------------------------------------------:|
| $$\mathcal{D_3}\texttt{[2]} = \texttt{(())()}$$  |

| ![](res/trees/binary/t4.svg)                    | ![](res/trees/binary/t5.svg)                    |
|:-----------------------------------------------:|:-----------------------------------------------:|
| $$\mathcal{D_3}\texttt{[3]} = \texttt{()(())}$$ | $$\mathcal{D_3}\texttt{[4]} = \texttt{()()()}$$ |

Notice that, since edges in the non-binary tree equivalent corresponds
to nodes in this binary representation, we have trees of $n$ nodes for
Dyck words of length $2n$, with cardinality $C_n$.

## Full Binary Trees

Shifting to the domain of binary trees where non-leaf nodes have exactly
two children---e.g. syntax trees built from binary operators---we get
for a Dyck word of length $2n$, trees with $2n-1$ total nodes, or $n+1$
leaves.

| ![](res/trees/binary-full/t1.svg)               | ![](res/trees/binary-full/t2.svg)               |
|:-----------------------------------------------:|:-----------------------------------------------:|
| $$\mathcal{D_3}\texttt{[0]} = \texttt{((()))}$$ | $$\mathcal{D_3}\texttt{[1]} = \texttt{(()())}$$ |

The mapping matches the "left-child right-sibling" representation of the
non-full binary trees, except that every node of the simple binary tree
becomes an internal one in the full binary tree, leaves get two new
(leaf) children, and unsaturated internal nodes become saturated with a
new (leaf) child on the missing side.

| ![](res/trees/binary-full/t3.svg)               |
|:-----------------------------------------------:|
| $$\mathcal{D_3}\texttt{[2]} = \texttt{(())()}$$ |

| ![](res/trees/binary-full/t4.svg)               | ![](res/trees/binary-full/t5.svg)               |
|:-----------------------------------------------:|:-----------------------------------------------:|
| $$\mathcal{D_3}\texttt{[3]} = \texttt{()(())}$$ | $$\mathcal{D_3}\texttt{[4]} = \texttt{()()()}$$ |

## Code Length

Code length (or
[information](https://en.wikipedia.org/wiki/Information_content) being
the logarithm of the
[variety](https://en.wikipedia.org/wiki/Variety_(cybernetics)), we have
for a Dyck word of length $2n$,

$$\begin{align}
I(\mathcal{D_n}) &= \log V(\mathcal{D_n})\\[5pt]
	&= \log C_n\\[5pt]
	&= \log \left(\frac{(2n)!}{(n+1)!\,n!}\right)\\[5pt]
	&= \log (2n)! - \log (n+1)! - \log n!
\end{align}$$

which grows on the order of $O(n)$.

![](res/trees/plots/on.svg)

Expanding the three terms using [Stirling's
approximation](https://en.wikipedia.org/wiki/Stirling%27s_approximation):

$$\log n! = n \log n - n + O(\log n),$$

and the same for $n+1$

$$\begin{align}
\log (n+1)! &= \log(n+1) + \log n!\\[5pt]
	&= n \log n - n + O(\log n),
\end{align}$$

we get

$$\begin{align}
I(\mathcal{D_n}) &= \log (2n)! - \log (n+1)! - \log n!\\[5pt]
	&= 2n \log 2n - 2n + O(\log n)\\
	&~~~~~ -2\left( n \log n - n + O(\log n) \right)\\[5pt]
	&= 2n \log 2n - 2n + O(\log n)\\
	&~~~~~ -2n \log n + 2n - O(\log n)\\[5pt]
	&= 2n \log 2 + O(\log n)\\[5pt]
	&= O(n)
\end{align}$$
