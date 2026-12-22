# DirichletCharacters`

Mathematica code for handling Dirichlet Characters properly.

Uses Conrey's notation, as on the LMFDB. Allows for multiplying characters, raising characters to powers, computing properties (even, odd, primitive, equal), finding inducing characters and lifting characters, character tables, switching notation between Conrey and Mathematica. Also has rigorously computed zeros of L-series with conductor up to 934. Will compute more zeros nonrigorously.

The zeros, guaranteed correct with 2*10^{-12}, were computed by Andrew Rechnitzer as part of our work "Counting Zeros of Dirichlet L-Functions" (https://arxiv.org/abs/2005.02989).

## Metadata
      Author:  Kevin O'Bryant
      Version: 2
      Date:    December 20, 2026
      License: Feel free to use and reuse however, noncommercially, but I'd appreciate a citation if you have one to give. And prior permission for commercial use.

## New in Version 2
- `CountLZeros[chi, T]` counts the zeros of the L-series of `chi` in the critical strip whose height is in `T`, where `T` is an `Interval` (possibly with several pieces). It moves to the inducing character, uses the table of zeros where the table applies, and uses the argument principle numerically elsewhere.
- `LFunctionZeros[chi, T]` has been rewritten. It moves to the inducing character, uses the table of zeros where the table applies, and searches for sign changes elsewhere. It uses `CountLZeros` to warn if it has missed a zero. The step size is now optional.
- `CountLZerosBound[chi, T]` gives proved lower and upper bounds for the number of zeros with height in `T`: exact where the table of zeros applies, and from an explicit theorem elsewhere.
- `FactorCharacter[chi]` factors a character, by modulus and then by order.
- `CharacterDecomposition` is now implemented.
- `GaussSum`, `RootNumber` and `JacobiSum` are new.
- `LSeriesZeros` has been renamed to `LFunctionZeros`. The old name still works, but it is deprecated.
- `LSeriesXi` and `LSeriesZeroHeights` have been renamed to `LFunctionXi` and `LFunctionZeroHeights`. The old names are gone.
- `IdentifyCharacter` now finds the character with the smallest modulus that has the given values, and it accepts an association of integers and values.
- `NTchi` assumed that the character is primitive. It is kept for compatibility, and now calls `CountLZeros`.
- `InducingCharacter`, `Conductor` and `PrimitiveCharacterQ` are much faster.
- `DC[q,i]` with `q` and `i` not relatively prime is the zero function. It is not a character, but it can be evaluated, multiplied, raised to a positive power, conjugated and compared, and it is both even and odd. Commands that need a character give a message when they are given the zero function.
- All commands test their inputs, and give a message when the input does not make sense.
- Unit tests for every command, in five notebooks, with expected values from the LMFDB where it has them.

## Getting Started
Put DirichletCharacters.wl in the directory FileNameJoin[{$UserBaseDirectory, "Applications"}]
Put dataset.mx (if you want to use the precomputed zeros of L-series) in the directory FileNameJoin[{$UserBaseDirectory, "ApplicationData","DirichletCharacters"}]

Use "<< DirichletCharacters`" (without the double-quotes, but with the backward quote) to load the package.

Examples are in the DCExamples.nb file.

Unit tests are in five testing notebooks, by kind of function. Load the package, open a notebook, and click Run.
- `UnitTests-Basics.nb`: values of characters, the data structure, the zero function, and bad input.
- `UnitTests-Arithmetic.nb`: properties of characters, products, powers, equality, conjugates and order.
- `UnitTests-Conductors.nb`: induced moduli, conductors, inducing characters, primitive characters, lifting and factoring.
- `UnitTests-LFunctions.nb`: L-functions and their zeros.
- `UnitTests-Sums.nb`: Gauss sums, root numbers, Jacobi sums, `CharacterDecomposition` and `IdentifyCharacter`.

## Commands
Characters are written `DC[q,i]`, with modulus `q` and Conrey index `i`. After loading the package, `?CountLZeros` (for example) gives the details of a command, and ``?DirichletCharacters`*`` lists them all.

### Characters
- `DC[q,i]` is the character with modulus `q` and Conrey index `i`, and `DC[q,i][n]` is its value at `n`.
- `CharacterQ[chi]` tests whether `chi` is a valid character.
- `CharacterModulus[chi]` and `ConreyIndex[chi]` return `q` and `i`.
- `CharacterIndices[q]` lists the indices of the characters with modulus `q`.
- `CharacterGroup[q]` lists the characters with modulus `q`.
- `CharacterTable[q]` is the table of values of the characters with modulus `q`.
- `Generators[q]` lists residues that generate the group of units modulo `q`.
- `IdentifyCharacter[values]` finds the first character (by modulus, and then by index) with given values at 1, 2, ..., n, or with given values at given integers.
- `ConreyIndexToMathematicaIndex[chi]` and `ConreyIndexFromMathematicaIndex[q,j]` translate between `DC[q,i]` and the built-in `DirichletCharacter[q,j,n]`.
- `LMFDBLink[chi]` gives links to the character and its L-series in the LMFDB.

### Properties
- `TrivialCharacterQ[chi]`, `PrincipalCharacterQ[chi]`, `RealCharacterQ[chi]`, `PrimitiveCharacterQ[chi]`
- `Sign[chi]`, `EvenQ[chi]`, `OddQ[chi]`
- `CharacterOrder[chi]` is the order of `chi` in the group of characters.

### Arithmetic
- `chi1 * chi2` and `chi^n` multiply characters, including characters with different moduli.
- `chi1 == chi2` tests whether two characters, possibly with different moduli, are the same function.
- `ConjugateCharacter[chi]` is the complex conjugate of `chi`.
- `LiftCharacter[chi, Q]` is the character with modulus `Q` induced by `chi`.
- `FactorCharacter[chi]` writes `chi` as a product of primitive characters, each with prime power modulus and prime power order.

### Conductors and primitive characters
- `InducedModulusQ[chi, d]` tests whether `d` is an induced modulus of `chi`, and `InducedModuli[chi]` lists the induced moduli.
- `Conductor[chi]` is the conductor of `chi`.
- `InducingCharacter[chi]` is the primitive character that induces `chi`.
- `PrimitiveCharacters[q]` lists the primitive characters with modulus `q`.
- `NumberOfPrimitiveCharacters[q]` and `NumberOfPrimitiveCharacters[q, a]` count them, and count those with a given parity.

### L-series and their zeros
- `DirichletL[chi, s]` is the value of the L-series of `chi` at `s`.
- `LFunctionXi[chi, t]` is a symmetrized form of the L-series.
- `CountLZeros[chi, T]` is the number of zeros whose height is in the `Interval` `T`.
- `CountLZerosBound[chi, T]` is an `Interval` containing the number of zeros whose height is in `T`, using only the table of zeros and a theorem.
- `LFunctionZeros[chi, T]` lists the heights in `T` of the zeros.
- `LFunctionZeroHeights[chi]` returns the rigorously computed zeros from the table.
- `CharacterData` is the table itself. It is loaded when needed.
- `NTchi[chi, T]` and `LSeriesZeros[chi, T]` are deprecated names for `CountLZeros[chi, T]` and `LFunctionZeros[chi, T]`. They still work.

### Gauss sums
- `GaussSum[chi]` and `GaussSum[chi, n]` are the Gauss sums of `chi`, exactly. Characters with prime power modulus are evaluated in closed form.
- `RootNumber[chi]` is the root number in the functional equation of the L-function.
- `JacobiSum[chi, psi]` is the Jacobi sum.
- All three take the option `WorkingPrecision -> k` to give numbers.

### Linear combinations
- `CharacterDecomposition[values]` writes a function with period `q`, given by its `q` values, as a linear combination of the characters with modulus `q`.
