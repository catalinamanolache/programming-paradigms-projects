# Programming Paradigms Projects

This repository contains three projects implemented in different 
programming languages and paradigms, developed in stages throughout the 
Programming Paradigms course.

## Projects Description

## 1. LightUp Game (Prolog)
**Description:** Implementation of the LightUp puzzle game using a logical
programming paradigm. LightUp is a puzzle where players must place light bulbs
on a grid to illuminate all empty cells. The challenge lies in satisfying
multiple constraints: bulbs cannot illuminate each other, numbered cells must
have exactly that many adjacent bulbs and black cells block light.

**Files:**
- `lightup.pl` - Core game implementation containing puzzle validation logic, 
  constraint checking predicates, light propagation rules and the main 
  solver that uses backtracking to find valid bulb placements.
- `util.pl` - Auxiliary predicates and utility functions. (Not implemented
  by me)

## 2. Pairing Heaps (Racket)
**Description:** Implementation of pairing heaps data structure using a
functional programming paradigm. Pairing heaps are a type of priority queue 
that supports efficient merge operations and maintain heap property through 
a tree-like structure. This project was developed in 4 stages, ranging from
basic operations to advanced optimizations.

**Files:**
- `stage1.rkt` - Features basic max heap construction, element insertion,
  minimum extraction and fundamental heap property maintenance, using a
  purely functional approach and recursive functions.
- `stage2.rkt` - Updates the first stage with the possibility of using many
  different merging techniques, not only max-heap merging. Includes Racket
  structures manipulation in the form of movies, using functionals like `map`,
  `filter` and `foldl`.
- `stage3.rkt` - Combines the first two stages to provide functions which
  extract the best k elements from the heap and merge different heaps, 
  based on different merging conditions.
- `stage4.rkt` - Uses streams to implement a real-life situation where
  users can constantly create movie reviews, which are used to make a
  statistical analysis of the movie.

## 3. SAT Solver (Haskell)
**Description:** Implementation of a Boolean Satisfiability (SAT) solver using 
pure functional programming with Haskell's strong static type system. The 
SAT problem determines whether a boolean formula in Conjunctive Normal Form 
(CNF) can be satisfied by some assignment of truth values to variables. 

**Files:**
- `Formula.hs` - Basic formula representation using data types to 
  model boolean formulas in CNF. Includes fundamental operations like formula 
  parsing, literal manipulation, clause handling and basic satisfiability 
  checking.
- `ExtendedFormula.hs` - Includes optimizations due to efficient data
  representations using maps and sets and extended formula transformations
  such as preprocessing optimizations.
- `Solver.hs` - Contains clause resolution algorithms, conflict-driven clause 
  learning mechanisms and reduction of the 3-coloring problem to SAT. 
  Implements the `resolve` function for combining clauses and the `learn` 
  function for deriving new clauses from conflict analysis history.
