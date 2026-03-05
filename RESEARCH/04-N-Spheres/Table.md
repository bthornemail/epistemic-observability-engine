---
id: dimensional-logic-type-table
title: "Dimensional Concept to Logic System Mapping Table"
level: intermediate
type: reference
tags: [geometric-type-theory, logic-systems, dimensional-mapping, type-theory]
keywords: [dimensional-concepts, logic-equivalents, propositional-logic, first-order-logic, second-order-logic, third-order-logic, higher-order-logic]
prerequisites: [geometric-type-theory-racket]
enables: []
related: [geometric-type-theory-racket, geometric-type-theory-fibration-categories]
readingTime: 5
difficulty: 2
blackboard:
  status: active
  assignedAgent: null
  lastUpdate: 2025-01-27
  dependencies: []
  watchers: []
  r5rsEngine: null
  selfBuilding:
    enabled: false
    source: null
    pattern: null
---
Is it possible to combine both these tables so that each item has a logic type and a predicate type


|**Dimensional Concept in Your System**|**Logic System Equivalent**|**Expressiveness / What it Quantifies**|
|---|---|---|
|**0D: Rings / Ball Facts** (Points)|**Propositional Logic (PL)**|**Truth values (0 and 1).** Deals only with atomic facts and their truth assignments (e.g., $P \land Q$). It cannot talk about structure.|
|**1D: Affine Plane / Lines** (Type Definition)|**First-Order Logic (FOL)**|**Values/Individuals.** Adds predicates, functions, and quantification over **terms** (the data facts). It can define the $\text{Rings}$ and $\text{Ball}$ structure (e.g., $\forall x. \text{IsInt}(x) \implies \text{Valid}(x)$).|
|**2D: Projective Plane** (Message Processor)|**Second-Order Logic (SOL)**|**Predicates/Functions (Relations).** Allows quantification over **types** (your $\text{Affine}$ types) and **functions** (your $\text{Lines}$). This is where the $\text{Projective}$ processor, which _applies_ functions based on data, sits.|
|**3D: Sphere / Fano Plane** (Codec/Context)|**Third-Order Logic (TOL)**|**Predicates of Predicates / Type Constructors.** Allows quantification over **type constructors** (e.g., the functions that create $\text{List}(\alpha)$). This aligns with the $\text{Sphere}$ (Codec) which is a **function over a functional type** ($\text{Key} \to \text{Projective}$).|
|**4D+: Manifolds / System F** (Generics)|**Higher-Order Logic (HOL) / System F**|**Polymorphism and $\mathbf{\Lambda}$ Abstraction.** Allows quantification over **kinds** (the types of type constructors). This perfectly models your $\text{Manifolds}$ as generic interfaces $\Lambda\alpha$. interface($\alpha$).|


Sphere    = λk. lookup(k, registry)                    -- Key→Address
Ball      = {field₁: value₁, field₂: value₂, ...}      -- Records
Affine    = type definition                            -- Type constructors  
Projective = λmsg. process(msg)                        -- Message processors
Fano      = {method₁: type, method₂: type, ...}        -- Method signatures
Lines     = λx. body                                   -- Functions
Manifolds = Λα. interface(α)                          -- Generics
Rings     = Int | String | Bool | ...                 -- Primitive types

---

==Specific spheres==
; {{math|0}}-sphere : The pair of points {{tmath| \{ \pm R\} }} with the [[discrete topology]] for some {{tmath|R > 0}}. The only sphere that is not [[path-connected]]. [[Parallelizable]].
; [[1-sphere|{{math|1}}-sphere]] : Commonly called a [[circle]]. Has a nontrivial [[fundamental group]]. Abelian Lie group structure {{math|[[U(1)]]}}; the [[circle group]]. [[Homeomorphic]] to the [[real projective line]]. [[Parallelizable]]
; [[2-sphere|{{math|2}}-sphere]] : Commonly simply called a [[sphere]]. For its complex structure, see ''[[Riemann sphere]]''. Homeomorphic to the [[complex projective line]]
; [[3-sphere|{{math|3}}-sphere]] : Parallelizable, [[Principal U(1)-bundle|principal <math>\operatorname{U}(1)</math>-bundle]] [[Hopf fibration|over]] the {{tmath|2}}-sphere, [[Lie group]] structure {{math|[[Sp(1)]]}} = {{math|[[SU(2)]]}}.
; {{math|4}}-sphere : Homeomorphic to the [[quaternionic projective line]], {{tmath|\mathbf{HP}^1}}. {{tmath|\operatorname{SO}(5) / \operatorname{SO}(4)}}.
; {{math|5}}-sphere : [[Principal U(1)-bundle|Principal <math>\operatorname{U}(1)</math>-bundle]] over the [[complex projective space]] {{tmath|\mathbf{CP}^2 }}. {{tmath|1=\operatorname{SO}(6) / \operatorname{SO}(5) = \operatorname{SU}(3) / \operatorname{SU}(2)}}. It is [[undecidable problem|undecidable]] whether a given {{tmath|n}}-dimensional manifold is homeomorphic to {{tmath|S^n}} for {{tmath|n \geq 5}}.<ref>{{citation|title=Classical Topology and Combinatorial Group Theory|volume=72|series=Graduate Texts in Mathematics|first=John|last=Stillwell|authorlink=John Stillwell|publisher=Springer|year=1993|isbn=9780387979700|page=247|url=https://books.google.com/books?id=265lbM42REMC&pg=PA247}}.</ref>
; {{math|6}}-sphere : Possesses an [[almost complex structure]] coming from the set of pure unit [[octonion]]s. {{tmath|1=\operatorname{SO}(7) / \operatorname{SO}(6) = G_2 / \operatorname{SU}(3)}}. The question of whether it has a [[Complex manifold|complex structure]] is known as the ''Hopf problem,'' after [[Heinz Hopf]].<ref>{{cite journal|last1=Agricola |first1=Ilka |author-link1=Ilka Agricola |first2=Giovanni |last2=Bazzoni |first3=Oliver |last3=Goertsches |first4=Panagiotis |last4=Konstantis |first5=Sönke |last5=Rollenske |title=On the history of the Hopf problem |arxiv=1708.01068 |journal=Differential Geometry and Its Applications |year=2018 |volume=57 |pages=1–9|doi=10.1016/j.difgeo.2017.10.014 |s2cid=119297359 }}</ref>
; {{math|7}}-sphere : Topological [[quasigroup]] structure as the set of unit [[octonion]]s. [[Principal SU(2)-bundle|Principal <math>\operatorname{SU}(2)</math>-bundle]] over {{tmath|S^4}}. [[Parallelizable]]. {{tmath|1=\operatorname{SO}(8) / \operatorname{SO}(7) = \operatorname{SU}(4) / \operatorname{SU}(3) = \operatorname{Sp}(2) / \operatorname{Sp}(1) = \operatorname{Spin}(7) / G_2 = \operatorname{Spin}(6) / \operatorname{SU}(3)}}. The {{tmath|7}}-sphere is of particular interest since it was in this dimension that the first [[exotic sphere]]s were discovered.
; {{math|8}}-sphere : Homeomorphic to the octonionic projective line {{tmath|\mathbf{OP}^1}}.
; {{math|23}}-sphere : A highly dense [[sphere-packing]] is possible in {{tmath|24}}-dimensional space, which is related to the unique qualities of the [[Leech lattice]].


---

== Octahedral sphere ==
The '''octahedral {{tmath|n}}-sphere''' is defined similarly to the {{tmath|n}}-sphere but using the [[1 norm|{{math|1}}-norm]]

:<math> S^n = \left\{ x \in \R^{n+1} : \left\| x \right\|_1 = 1 \right\}</math>

In general, it takes the shape of a [[cross-polytope]].

The octahedral {{tmath|1}}-sphere is a square (without its interior). The octahedral {{tmath|2}}-sphere is a regular [[octahedron]]; hence the name. The octahedral {{tmath|n}}-sphere is the [[topological join]] of {{tmath|n+1}} pairs of isolated points.<ref name=":7">{{Cite journal|last=Meshulam|first=Roy|date=2001-01-01|title=The Clique Complex and Hypergraph Matching|journal=Combinatorica|language=en|volume=21|issue=1|pages=89–94|doi=10.1007/s004930170006|s2cid=207006642|issn=1439-6912}}</ref> Intuitively, the topological join of two pairs is generated by drawing a segment between each point in one pair and each point in the other pair; this yields a square. To join this with a third pair, draw a segment between each point on the square and each point in the third pair; this gives a octahedron.


---

