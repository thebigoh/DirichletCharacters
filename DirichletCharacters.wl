(* ::Package:: *)

(* ::Title:: *)
(*DirichletCharacters Package*)


(* ::Chapter:: *)
(*Enhanced functionality for handling Dirichlet characters. A primary enhancement is via the use of Conrey's notation, which makes arithmetic with characters transparent.*)


BeginPackage["DirichletCharacters`"]


(* ::Subsection:: *)
(*Usage Messages*)


(* ::Text:: *)
(*These are accessed by "?CommandName". A list of commands can be obtained by "?DirichletCharacters`*".*)


DC::usage = "DC[q,i] represents the Dirichlet character with modulus q and index i, in Conrey's naming scheme. DC[q,i][n] evaluates the character at n. If q and i are not relatively prime, then DC[q,i] is the zero function, which is not a character: it can be evaluated, multiplied and compared, but commands that need a character give a message. A list of commands can be obtained by \"?DirichletCharacters`*\".";
CharacterModulus::usage = "Returns the modulus of a character given in DC[modulus,index] form.";
ConreyIndex::usage = "Returns the index of a character given in DC[modulus,index] form.";
CharacterQ::usage = "Returns True if the input is in the form DC[modulus,index] with modulus a positive integer and index is an integer that is relatively prime to modulus, and returns False otherwise."; 

ConreyIndexToMathematicaIndex::usage="ConreyIndexToMathematicaIndex[\[Chi]] takes in a character in DC[q,i] form and returns {q,j}, where the character is the same as the built-in DirichletCharacter[q,j,#].";
ConreyIndexFromMathematicaIndex::usage="ConreyIndexFromMathematicaIndex[q,j] returns DC[q,i], which is the character built into Mathematica as DirichletCharacter[q,j,#].";

Generators::usage="Generators[q] returns a list of residues that multiplicatively generate the group of units modulo q.";
IdentifyCharacter::usage="IdentifyCharacter[{\!\(\*SubscriptBox[\(z\), \(1\)]\),\!\(\*SubscriptBox[\(z\), \(2\)]\),...,\!\(\*SubscriptBox[\(z\), \(n\)]\)}] returns the character \[Chi] with \[Chi][k]=\!\(\*SubscriptBox[\(z\), \(k\)]\) for k from 1 to n. \
IdentifyCharacter[<|\!\(\*SubscriptBox[\(r\), \(1\)]\)->\!\(\*SubscriptBox[\(z\), \(1\)]\),\!\(\*SubscriptBox[\(r\), \(2\)]\)->\!\(\*SubscriptBox[\(z\), \(2\)]\),...|>] returns the character \[Chi] with \[Chi][\!\(\*SubscriptBox[\(r\), \(k\)]\)]=\!\(\*SubscriptBox[\(z\), \(k\)]\) for every k. \
If there are several such characters, the one with the smallest modulus is returned, and among those with the same modulus, the one with the smallest index. If there is no such character, $Failed is returned. \
Values are compared numerically, to within \!\(\*SuperscriptBox[\(10\), \(-8\)]\). If the values are consistent then there is such a character, but the search for it is by increasing modulus, and can be slow if the smallest modulus is large.";

CharacterIndices::usage="CharacterIndices[q] returns the subset of {1,...,q} of numbers that are relatively prime to q.";
CharacterGroup::usage="CharacterGroup[q] returns the list of all EulerPhi[q] characters with modulus q.";

LMFDBLink::usage="LMFDBLink[\[Chi]] returns hyperlinks into the L-functions and Modular Forms Database (LMFDB) for the character and, if the character is primitive, for the associated L-series.";

TrivialCharacterQ::usage="TrivialCharacterQ[\[Chi]] returns True if \[Chi]=DC[q,i] is the trivial character. That is, if q==1.";
PrincipalCharacterQ::usage="PrincipalCharacterQ[\[Chi]] returns True if \[Chi]=DC[q,i] is a principal character. That is, if Mod[i,q]==1.";
RealCharacterQ::usage="RealCharacterQ[\[Chi]] returns True if \[Chi]=DC[q,i] is a real character. That is, if Mod[i^2,q]==1.";
(* These built-in functions are extended to characters. Their usage messages are added to, and are not replaced. *)
Scan[
	If[Not[StringQ[MessageName[#1,"usage"]]],
		MessageName[#1,"usage"]=#2,
		If[StringFreeQ[MessageName[#1,"usage"],#2],MessageName[#1,"usage"]=MessageName[#1,"usage"]<>" "<>#2]]&@@#&,
	{
	{Sign,"For a character \[Chi]=DC[q,i], Sign[\[Chi]] returns 1 or -1 according to whether \[Chi] is an even or odd function. That is, it returns \[Chi](-1)."},
	{EvenQ,"For a character \[Chi]=DC[q,i], EvenQ[\[Chi]] returns True if \[Chi] is an even function, and False otherwise."},
	{OddQ,"For a character \[Chi]=DC[q,i], OddQ[\[Chi]] returns True if \[Chi] is an odd function, and False otherwise."},
	{Times,"For \[Chi] and \[Psi] in the form DC[q,i], \[Chi]*\[Psi] is their product as functions, in the form DC[q,i] with q the least common multiple of the two moduli."},
	{Power,"For a character \[Chi]=DC[q,i] and an integer n, \[Chi]^n is the n-th power of \[Chi] in the group of characters with modulus q."},
	{Equal,"For \[Chi] and \[Psi] in the form DC[q,i], \[Chi]==\[Psi] is True if they are the same function on the integers, even if their moduli are different, and is False otherwise."},
	{DirichletL,"For a character \[Chi]=DC[q,i], DirichletL[\[Chi],s] gives the Dirichlet L-function of \[Chi] evaluated at s."}
	}];
PrimitiveCharacterQ::usage="PrimitiveCharacterQ[\[Chi]] returns True if \[Chi]=DC[q,i] is a primitive character, and False otherwise.";

InducedModulusQ::usage="InducedModulusQ[\[Chi],d] returns true if d is an induced modulus for the character \[Chi] (with \[Chi] input in the form DC[q,i]).";
InducedModuli::usage="InducedModuli[\[Chi]] returns a list of the induced moduli for the character \[Chi] (with \[Chi] input in the form DC[q,i]).";
Conductor::usage="Conductor[\[Chi]] returns the conductor of \[Chi] (with \[Chi] input in the form DC[q,i]).";

NumberOfPrimitiveCharacters::usage="NumberOfPrimitiveCharacters[q] returns the number of primitive characters modulo q. \
NumberOfPrimitiveCharacters[q,a] returns the number of primitive characters modulo q with sign a (a=0 for even, a=1 for odd).";
PrimitiveCharacters::usage="PrimitiveCharacters[q] returns a list of the primitive characters with modulus q.";
InducingCharacter::usage="InducingCharacter[\[Chi]] returns the character that induces \[Chi]=DC[q,i].";

CharacterTable::usage="CharacterTable[q] returns the character table for the group of characters modulo q. To get labelling, provide the option Method -> TableForm";

ConjugateCharacter::usage="ConjugateCharacter[\[Chi]] returns the character \[Tau] obtained by pointwise complex conjugation. In other words, \[Chi]\[Tau] is real.";
CharacterOrder::usage="CharacterOrder[\[Chi]] returns the least positive integer n with \!\(\*SuperscriptBox[\(\[Chi]\), \(n\)]\) a principal character. \
CharacterOrder[\[Chi],{\!\(\*SubscriptBox[\(a\),\(1\)]\),...,\!\(\*SubscriptBox[\(a\),\(k\)]\)}] returns the least positive integer n with \!\(\*SuperscriptBox[\(\[Chi]\), \(n\)]\) in the set {\!\(\*SubscriptBox[\(a\), \(1\)]\),...,\!\(\*SubscriptBox[\(a\), \(k\)]\)}, which must be a list of characters with same modulus as \[Chi].";
FactorCharacter::usage="FactorCharacter[\[Chi]] returns a list of characters whose product is \[Chi], given in the form DC[q,i]. Each character in the list is primitive, has a modulus that is a power of a prime, and has an order that is a power of a prime, except that a prime p that divides the modulus of \[Chi] but not its conductor contributes the principal character DC[p,1]. \
The list is ordered by the prime dividing the modulus, and then by the prime dividing the order, and there is only one such list. Times@@FactorCharacter[\[Chi]]==\[Chi] is always True.";
LiftCharacter::usage="LiftCharacter[\[Chi],Q] returns a character \[Tau] with modulus Q and \[Chi]*DC[Q,1] = \[Tau].";

GaussSum::usage="GaussSum[\[Chi]] returns the Gauss sum of the character \[Chi], given in the form DC[q,i], which is the sum of \[Chi](a) Exp[2 \[Pi] I a/q] over a modulo q. \
GaussSum[\[Chi],n] returns the sum of \[Chi](a) Exp[2 \[Pi] I a n/q] over a modulo q. \
The result is exact, and is the product of a rational number, a square root, a root of unity, and a sum for each prime p for which the factor of the inducing character at p is primitive with modulus p and is not real. Everything else is evaluated in closed form. \
With the option WorkingPrecision->k, the result is a number with precision k, and the sums are done numerically. The Gauss sum of the zero function is 0.";
RootNumber::usage="RootNumber[\[Chi]] returns the root number of the character \[Chi], given in the form DC[q,i], which is the number of absolute value 1 in the functional equation of its L-function. It is the Gauss sum of the primitive character that induces \[Chi], divided by Sqrt[d] if that character is even and by I Sqrt[d] if it is odd, where d is the conductor. \
The result is exact, unless the option WorkingPrecision->k is given.";
JacobiSum::usage="JacobiSum[\[Chi],\[Psi]] returns the Jacobi sum of \[Chi] and \[Psi], given in the form DC[q,i], which is the sum of \[Chi](a) \[Psi](1-a) over a modulo the least common multiple of the two moduli. \
The result is exact, and is a combination of roots of unity with integer coefficients, unless the option WorkingPrecision->k is given. The Jacobi sum with the zero function is 0.";
CharacterDecomposition::usage="CharacterDecomposition[{\!\(\*SubscriptBox[\(z\), \(1\)]\),\!\(\*SubscriptBox[\(z\), \(2\)]\),...,\!\(\*SubscriptBox[\(z\), \(q\)]\)}] returns {{\!\(\*SubscriptBox[\(c\), \(1\)]\),...,\!\(\*SubscriptBox[\(c\), \(k\)]\)},{\!\(\*SubscriptBox[\(\[Chi]\), \(1\)]\),...,\!\(\*SubscriptBox[\(\[Chi]\), \(k\)]\)}}, where the \!\(\*SubscriptBox[\(\[Chi]\), \(i\)]\) are characters with modulus q and the \!\(\*SubscriptBox[\(c\), \(i\)]\) are nonzero numbers, and the sum of the \!\(\*SubscriptBox[\(c\), \(i\)]\)\!\(\*SubscriptBox[\(\[Chi]\), \(i\)]\) is the function with period q that takes the value \!\(\*SubscriptBox[\(z\), \(x\)]\) at x (so that \!\(\*SubscriptBox[\(z\), \(q\)]\) is the value at 0). \
There is such a combination exactly if \!\(\*SubscriptBox[\(z\), \(x\)]\) is 0 whenever x and q have a common factor, and otherwise $Failed is returned. If every \!\(\*SubscriptBox[\(z\), \(x\)]\) is 0, then {{0},{DC[q,1]}} is returned. \
Exact input gives exact coefficients. Approximate input gives approximate coefficients, and a coefficient that is less than \!\(\*SuperscriptBox[\(10\), \(-10\)]\) times the largest value is taken to be 0.";

LFunctionXi::usage="LFunctionXi[\[Chi],t] returns a symmetrized form of the Dirichlet L-series for the character \[Chi], given in the form DC[q,i], evaluated at t.";
LFunctionZeros::usage="LFunctionZeros[\[Chi],T] returns the sorted list of the heights in T of the zeros of the L-series of the character \[Chi], given in the form DC[q,i]. T is given in the form Interval[{\!\(\*SubscriptBox[\(a\), \(1\)]\),\!\(\*SubscriptBox[\(b\), \(1\)]\)},{\!\(\*SubscriptBox[\(a\), \(2\)]\),\!\(\*SubscriptBox[\(b\), \(2\)]\)},...]. \
The zeros are those of the primitive character that induces \[Chi]. The table of rigorously computed zeros (correct to within 2*10^-12) is used for the part of T that it covers. \
In the rest of T, the zeros on the critical line are located by sign changes (without proof, to about 10 decimal places), and a warning is given if the number found is different from CountLZeros[\[Chi],T]. \
LFunctionZeros[\[Chi],T,stepsize] starts the search for sign changes with points at most stepsize apart.";
CountLZeros::usage="CountLZeros[\[Chi],T] returns the number of zeros \[Beta]+i\[Gamma] of the L-series of the character \[Chi], given in the form DC[q,i], with 0<\[Beta]<1 and \[Gamma] in T, counted with multiplicity. T is given in the form Interval[{\!\(\*SubscriptBox[\(a\), \(1\)]\),\!\(\*SubscriptBox[\(b\), \(1\)]\)},{\!\(\*SubscriptBox[\(a\), \(2\)]\),\!\(\*SubscriptBox[\(b\), \(2\)]\)},...]. \
The count is made for the primitive character that induces \[Chi], whose L-series has the same zeros in the open critical strip. \
The table of rigorously computed zeros is used for the part of T that it covers, and the argument principle is applied numerically (and without proof) to the rest of T. \
The count may be off by 1 for each endpoint of T that is very close to the height of a zero: the computation cannot be trusted there, and in any case there are different conventions for counting a zero whose height is an endpoint.";
CountLZerosBound::usage="CountLZerosBound[\[Chi],T] returns Interval[{m,M}], where m and M are the least and greatest integers that the number of zeros of the L-series of the character \[Chi], given in the form DC[q,i], with height in T could be. Unlike CountLZeros, it uses only what has been proved. T is given in the form Interval[{\!\(\*SubscriptBox[\(a\), \(1\)]\),\!\(\*SubscriptBox[\(b\), \(1\)]\)},{\!\(\*SubscriptBox[\(a\), \(2\)]\),\!\(\*SubscriptBox[\(b\), \(2\)]\)},...]. \
The zeros in the part of T that is covered by the table of rigorously computed zeros are counted exactly, so that m=M if the table covers T. \
The rest of T is handled by a theorem of the form |N([U,V],\[Chi]) - main term| <= L/(2 log L) + 1.79 L/\!\(\*SuperscriptBox[\(log\), \(2\)]\)L, where L = log(q \!\(\*SqrtBox[\((1 + |U|) (1 + |V|)\)]\)) and q is the conductor of \[Chi]. \
The bounds also use that the count is a nonnegative integer, that it is even if \[Chi] is real and T is symmetric about 0, and that the Riemann zeta function has no zeros with height between -14 and 14.";
NTchi::usage="NTchi is deprecated, and is kept so that code written for earlier versions still works. Use CountLZeros instead: NTchi[\[Chi],T] returns CountLZeros[\[Chi],T].";
LSeriesZeros::usage="LSeriesZeros is deprecated, and is kept so that code written for earlier versions still works. Use LFunctionZeros instead: LSeriesZeros[\[Chi],T] returns LFunctionZeros[\[Chi],T], and LSeriesZeros[\[Chi],T,stepsize] returns LFunctionZeros[\[Chi],T,stepsize].";

LFunctionZeroHeights::usage="LFunctionZeroHeights[\[Chi]] returns {maxheight, zeros}, where zeros is the list of the heights of all of the zeros of the L-series of the character \[Chi], given in the form DC[q,i], whose height is between -maxheight and maxheight. \
The zeros are those of the primitive character that induces \[Chi]. They were computed with gp/pari, and rigorously confirmed with Arb to be correct to within 2*10^-12, and are extracted from a table as needed. \
Returns {0,{}} if the conductor of \[Chi] is more than 933.";

CharacterData::usage="CharacterData is an association storing data, including zeros of the L-series, for the primitive characters with conductor at most 933. Only one character from each pair of conjugate characters is a key. It is loaded from the file dataset.mx when needed.";


Begin["`Private`"]


(* ::Subsection::Closed:: *)
(*Interacting with the data structure: *)
(*CharacterQ, ConreyIndex, CharacterModulus, DCValue, *)
(*CharacterIndices, IdentifyCharacter,*)
(*ConreyIndexToMathematicaIndex, ConreyIndexFromMathematicaIndex, Generators*)


CharacterModulus[DC[q_,m_]]:=q;
ConreyIndex[DC[q_,m_]]:=Mod[m,q,1];
CharacterQ[\[Chi]_]:=(Head[\[Chi]]==DC)&&Length[\[Chi]]==2&&IntegerQ[First[\[Chi]]]&&Positive[First[\[Chi]]]&&IntegerQ[Last[\[Chi]]]&&GCD[First[\[Chi]],Last[\[Chi]]]==1;


(* ::Subsubsection:: *)
(*Checking input*)


(* ::Text:: *)
(*If q and m are not relatively prime, then DC[q,m] is the zero function. It is not a character, but it is a perfectly good function, and it does come up. Commands that only need a function (evaluation, multiplication, powers, equality, conjugation, Sign, EvenQ, OddQ, DirichletL) accept it. The commands that answer a yes-or-no question about characters return False for it. Every other command needs a character, and gives a message.*)


zeroFunctionQ[DC[q_Integer?Positive,m_Integer]]:=Not[CoprimeQ[q,m]];
zeroFunctionQ[_]:=False;

$CommandsNeedingCharacter={ConreyIndexToMathematicaIndex,LMFDBLink,InducedModuli,Conductor,InducingCharacter,CharacterOrder,
	LiftCharacter,FactorCharacter,ConjugateCharacter,RootNumber,LFunctionXi,LFunctionZeroHeights,CountLZeros,CountLZerosBound,LFunctionZeros};
$CommandsNeedingModulus={Generators,CharacterIndices,CharacterGroup,PrimitiveCharacters,NumberOfPrimitiveCharacters,
	CharacterTable,ConreyIndexFromMathematicaIndex};

Scan[
	Function[f,
		f::zerofn="`1` is the zero function, and not a Dirichlet character.";
		f::notchar="`1` is not a Dirichlet character. A character has the form DC[q,i] with q a positive integer and i an integer that is relatively prime to q."],
	$CommandsNeedingCharacter];
Scan[
	Function[f,
		f::modulus="`1` is not a positive integer, and so it cannot be a modulus."],
	$CommandsNeedingModulus];

(* Issues a message and returns True if \[Chi] is not a character, and returns False if it is. *)
characterProblem[f_Symbol,\[Chi]_]:=
	Which[
		zeroFunctionQ[\[Chi]], Message[MessageName[f,"zerofn"],\[Chi]]; True,
		Not[TrueQ[CharacterQ[\[Chi]]]], Message[MessageName[f,"notchar"],\[Chi]]; True,
		True, False];

(* These are called when no definition of f applies to args, to say what is wrong with the first argument or with the number of arguments. *)
complainAboutCharacter[f_Symbol,args_List,nmin_,nmax_]:=
	If[nmin<=Length[args]<=nmax,
		characterProblem[f,First[args]],
		ArgumentCountQ[f,Length[args],nmin,nmax]];

complainAboutModulus[f_Symbol,args_List,nmin_,nmax_]:=
	If[nmin<=Length[args]<=nmax,
		If[Not[TrueQ[IntegerQ[First[args]]&&First[args]>0]],Message[MessageName[f,"modulus"],First[args]]],
		ArgumentCountQ[f,Length[args],nmin,nmax]];


DC[q_Integer?Positive,m_Integer][n_Integer] :=
		Module[
			{bm=Mod[m,q,-1],bn=Mod[n,q,-1]},
			Which[
				Or[Not[CoprimeQ[q,bn]],Not[CoprimeQ[q,bm]]],
					0,
				bm==1||bn==1,
					1,
				bn==-1,
					Module[
						{evenexponent=0,oddpart=q,evencontribution,oddcontribution},
						While[EvenQ[oddpart],evenexponent++;oddpart/=2];
						evencontribution=If[evenexponent<=1,1,(-1)^Boole[Divisible[bm+1,4]]];
						oddcontribution=Product[JacobiSymbol[bm,prime],{prime,First/@FactorInteger[oddpart]}];
						evencontribution*oddcontribution
					],
				bm==-1,
					DC[q,bn][bm],
				EvenQ[q],
					Module[{qe2=IntegerExponent[q,2],evencontribution,oddcontribution},
					  evencontribution=Which[
						qe2==1,  1,
						qe2==2,  If[Mod[bm,4]==1||Mod[bn,4]==1,1,-1],
						qe2>=3,  
							Module[{a,b,\[Epsilon]m,\[Epsilon]n},
								If[IntegerQ[a=MultiplicativeOrder[5,2^qe2,{bm}]],
									\[Epsilon]m=1,
									a=MultiplicativeOrder[5,2^qe2,{-bm}];\[Epsilon]m=-1];
								If[IntegerQ[b=MultiplicativeOrder[5,2^qe2,{bn}]],
									\[Epsilon]n=1,
									b=MultiplicativeOrder[5,2^qe2,{-bn}];\[Epsilon]n=-1];
								Exp[2\[Pi] I((a b)/2^(qe2-2))]*(-1)^Boole[And[\[Epsilon]n === -1,\[Epsilon]m === -1]]
						]];
						oddcontribution=DC[q/2^qe2,bm][bn];
						evencontribution*oddcontribution],
				OddQ[q],
					Module[{gList,mList,bList,factorlist,philist},
						factorlist=FactorInteger[q];
						gList=factorlist/.{p_Integer,e_}:>{p,e,PrimitiveRoot[p^2,1]};
						mList=gList/.{p_Integer,e_,g_}:>MultiplicativeOrder[g,p^e,{bm}];
						philist=factorlist/.{p_Integer,e_}:>(p-1) p^(e-1);
						bList=gList/. {p_Integer,e_,g_}:>MultiplicativeOrder[g,p^e,{bn}];
						Exp[2\[Pi] I Mod[(mList . (bList/philist)),1]]
					]
			]];
			
DC[q_Integer?Positive,m_Integer][List[n___Integer]] := Map[DC[q,m],{n}];
(*SAD: Evaluation recomputes the stuff related to q and m for each value of n. One frequently computes it on Range[q].*)		


Generators[1]={};
Generators[q_Integer?Positive]:=
	Module[{factorlist=FactorInteger[q],g,gens={},CRinputs},
		g[p_]:=g[p]=PrimitiveRoot[p^2,1];
		If[Length[factorlist]==1,
			p=factorlist[[1,1]];
			gens=If[p==2,Which[q==2,{},q==4,{3},True,Union[Mod[{-1,5},q]]],{g[p]}];
		Return[gens]];

	If[EvenQ[q],
		CRinputs=Transpose[factorlist/.{{2,e_}:>{-1,2^e},{p_Integer?(#>=3&),e_Integer}:>{1,p^e}}];
		AppendTo[gens,ChineseRemainder@@CRinputs];
		CRinputs=Transpose[factorlist/.{{2,e_Integer}:>{5,2^e},{p_Integer?(#>=3&),e_Integer}:>{1,p^e}}];
		AppendTo[gens,ChineseRemainder@@CRinputs]];

	gens=Select[gens,#>1&];

	Do[
		CRinputs=Transpose[Append[Drop[factorlist,{k}]/.{{2,e_Integer}:>{1,2^e},{p_Integer,e_Integer}:>{1,p^e}},factorlist[[k]]/.{p_,e_}:>{g[p],p^e}]];
		AppendTo[gens,ChineseRemainder@@CRinputs],
	{k,1+Boole[EvenQ[q]],Length[factorlist]}];

	Union[gens]];


CharacterIndices[q_Integer?Positive]:=CharacterIndices[q]=Select[Range[q],GCD[#,q]===1&];

CharacterGroup[q_Integer?Positive]:=Map[DC[q,#]&,CharacterIndices[q]];


IdentifyCharacter::vals = "`1` is not a list of numbers, and it is not an association whose keys are integers and whose values are numbers.";


(* ::Text:: *)
(*A value of a character is 0 or a root of unity. A root of unity is recorded as the rational number f with value Exp[2 \[Pi] I f], and 0 is recorded as zeroValue. Anything else cannot be the value of a character.*)


valuePhase[z_]:=
	Module[
		{zn=N[z],f},
		Which[
			Abs[zn]<10^-8, zeroValue,
			Abs[Abs[zn]-1]>10^-8, $Failed,
			True,
				f=Rationalize[Arg[zn]/(2\[Pi]),10^-9];
				If[Abs[zn-Exp[2\[Pi]*I*f]]<10^-8,Mod[f,1],$Failed]]];


(* ::Text:: *)
(*The values at integers that are relatively prime to the modulus are the values of a homomorphism on the multiplicative group that those integers generate. So the values at r1, r2, ... have to respect every multiplicative relation between the r's: if the product of the rk^ak is 1, then the product of the zk^ak has to be 1. The relations form a lattice, which is found from the prime factorizations (with -1 treated as a prime of order 2) by a Hermite decomposition. If the values respect the relations, then some character has those values.*)


relationsRespectedQ[rs_List,phases_List]:=
	Module[
		{primes,exponents,U,H},
		If[rs==={},Return[True]];
		primes=Union[Flatten[Map[First,Map[FactorInteger,Abs[rs]],{2}]]];
		exponents=Table[Append[Map[IntegerExponent[r,#]&,DeleteCases[primes,1]],Boole[r<0]],{r,rs}];
		{U,H}=HermiteDecomposition[Append[exponents,Append[ConstantArray[0,Length[First[exponents]]-1],2]]];
		AllTrue[
			Pick[U,Map[AllTrue[#,#==0&]&,H]],
			IntegerQ[Most[#] . phases]&]];


(* The least index m for which DC[q,m] takes the value Exp[2 \[Pi] I fs[[k]]] at rs[[k]] for every k, or None if there is no such index. 
For fixed r, the value of DC[q,m] at r is a homomorphism in m. So the values of DC[q,g] at the r's, for generators g of the units modulo q, 
give the values of every DC[q,m], and no further character needs to be evaluated. Values are EulerPhi[q]-th roots of unity, and their exponents are kept modulo EulerPhi[q]. *)
firstIndexWithPhases[q_Integer,rs_List,fs_List]:=
	Module[
		{phi=EulerPhi[q],gens=Generators[q],target,ords,onGens,exponents,hits},
		target=Mod[fs*phi,phi];
		Which[
			Not[VectorQ[target,IntegerQ]], None,
			rs==={}, 1,
			gens==={}, If[AllTrue[target,#==0&],1,None],
			True,
				ords=Map[MultiplicativeOrder[#,q]&,gens];
				onGens=Table[Mod[Round[phi*Arg[N[DC[q,g][r]]]/(2\[Pi])],phi],{g,gens},{r,rs}];
				exponents=Tuples[Map[Range[0,#-1]&,ords]];
				hits=Pick[exponents,Map[#===target&,Mod[exponents . onGens,phi]]];
				If[hits==={},None,Min[Map[Mod[Times@@PowerMod[gens,#,q],q]&,hits]]]]];


(* The first character, by modulus and then by index, that takes the value zs[[k]] at the integer rs[[k]] for every k, or $Failed if there is none. *)
identifyFromConstraints[rs_List,zs_List]:=
	Module[
		{phases=Map[valuePhase,zs],unit,zero,rUnit,fUnit,rZero,primesUnit,orders,q=0,m,found=$Failed},
		If[MemberQ[phases,$Failed],Return[$Failed]];
		unit=Flatten[Position[phases,_Rational|_Integer,{1},Heads->False]];
		zero=Flatten[Position[phases,zeroValue,{1},Heads->False]];
		{rUnit,fUnit,rZero}={rs[[unit]],phases[[unit]],rs[[zero]]};

		(* Only the trivial character is not 0 at 0, and it is 1 everywhere. *)
		If[MemberQ[rUnit,0],
			Return[If[rZero==={}&&AllTrue[fUnit,#==0&],DC[1,1],$Failed]]];
		(* A character is 0 at r exactly if r and the modulus have a common prime factor, and such a prime cannot divide any r where the character is not 0. *)
		primesUnit=DeleteCases[Union[Flatten[Map[First,Map[FactorInteger,Abs[rUnit]],{2}]]],1];
		If[AnyTrue[rZero,#!=0&&Complement[DeleteCases[Map[First,FactorInteger[Abs[#]]],1],primesUnit]==={}&],Return[$Failed]];
		If[Not[relationsRespectedQ[rUnit,fUnit]],Return[$Failed]];

		(* The values are consistent, so there is a character. Look for it by increasing modulus. 
		The order of the value at r has to divide the multiplicative order of r, which rules out most moduli quickly. *)
		orders=Map[Denominator,fUnit];
		While[found===$Failed,
			q++;
			If[
				AllTrue[rUnit,CoprimeQ[#,q]&]&&
				NoneTrue[rZero,CoprimeQ[#,q]&]&&
				If[q==1,
					AllTrue[orders,#==1&],
					AllTrue[Range[Length[rUnit]],Divisible[MultiplicativeOrder[Mod[rUnit[[#]],q],q],orders[[#]]]&]],

				m=firstIndexWithPhases[q,rUnit,fUnit];
				If[IntegerQ[m],found=DC[q,m]]]];
		found];


(* A list of values at 1, 2, ..., n. A character is completely multiplicative, so after checking that the list is, 
only the values at the primes are needed. *)
identifyFromList[zs_List]:=
	Module[
		{n=Length[zs],zn=N[zs],primes},
		primes=Select[Range[n],PrimeQ];
		If[n>=1&&Abs[zn[[1]]-1]>10^-8,Return[$Failed]];
		If[AnyTrue[Range[2,n],Abs[zn[[#]]-Product[zn[[pe[[1]]]]^pe[[2]],{pe,FactorInteger[#]}]]>10^-8&],Return[$Failed]];
		identifyFromConstraints[primes,zs[[primes]]]];


IdentifyCharacter[zs_List]/;VectorQ[zs,NumericQ]:=identifyFromList[zs];

IdentifyCharacter[constraints_Association]/;VectorQ[Keys[constraints],IntegerQ]&&VectorQ[Values[constraints],NumericQ]:=
	identifyFromConstraints[Keys[constraints],Values[constraints]];

IdentifyCharacter[args___]:=Null/;(identifyCharacterComplaint[args];False);

identifyCharacterComplaint[x_]:=Message[IdentifyCharacter::vals,x];
identifyCharacterComplaint[args___]:=ArgumentCountQ[IdentifyCharacter,Length[{args}],1,1];
(*SAD: IdentifyCharacter tries every modulus in turn, although most are ruled out quickly.*)


ConreyIndexToMathematicaIndex[\[Chi]_DC?CharacterQ]:=ConreyIndexToMathematicaIndex[\[Chi]]=
    Module[{q=CharacterModulus[\[Chi]],gens,onGens,j=1},
        gens=Generators[q];
        onGens=\[Chi][gens];
        While[onGens != Map[DirichletCharacter[q,j,#]&,gens],j++];
        List[q,j]];
(*SAD: ConreyIndexToMathematicaIndex is not aware of the structure in Mathematica's notation. Neither am I.*)

ConreyIndexFromMathematicaIndex::index = "`2` is not an integer between 1 and EulerPhi[`1`], and so it is not the index of a character with modulus `1` in Mathematica's numbering.";

ConreyIndexFromMathematicaIndex[q_Integer?Positive,j_]:=
	Null/;(Not[TrueQ[IntegerQ[j]&&0<j<=EulerPhi[q]]]&&(Message[ConreyIndexFromMathematicaIndex::index,q,j];False));

ConreyIndexFromMathematicaIndex[q_Integer?Positive,j_Integer]:=
	(ConreyIndexFromMathematicaIndex[q,j]=
			Module[{onGens,m=1,gens=Generators[q]},
              onGens=Map[DirichletCharacter[q,j,#]&,gens];
              m=Select[CharacterIndices[q],DC[q,#][gens]==onGens&,1];
              DC[q,First[m]]] 
              )/; 0<j<=EulerPhi[q];
(*SAD: ConreyIndexFromMathematicaIndex is not aware of the structure in Mathematica's notation. Nobody knows Mathematica's notation.*)


(* ::Subsection::Closed:: *)
(*Links to the External LMFDB database: *)
(*LMFDBLink*)


LMFDBLink[\[Chi]_DC?CharacterQ]:=
	{
	Hyperlink[
		"LMFDB link to character",
		"http://www.lmfdb.org/Character/Dirichlet/"<>ToString[CharacterModulus[\[Chi]]]<>"/"<>ToString[ConreyIndex[\[Chi]]]],
	If[PrimitiveCharacterQ[\[Chi]],
		Hyperlink[
			"LMFDB link to L-series",
			"http://www.lmfdb.org/L/Character/Dirichlet/"<>ToString[CharacterModulus[\[Chi]]]<>"/"<>ToString[ConreyIndex[\[Chi]]]],
		"non-primitive character; L-series not in the LMFDB"]
		}


(* ::Subsection::Closed:: *)
(*Properties of Characters: *)
(*TrivialCharacterQ, PrincipalCharacterQ, RealCharacterQ, Sign, EvenQ, OddQ, PrimitiveCharacterQ*)


TrivialCharacterQ[\[Chi]_DC?CharacterQ]:=CharacterModulus[\[Chi]]==1;
TrivialCharacterQ[_]:=False;

PrincipalCharacterQ[\[Chi]_DC?CharacterQ]:=ConreyIndex[\[Chi]]==1;
PrincipalCharacterQ[DC[1,1]] = True;
PrincipalCharacterQ[_]:=False;

RealCharacterQ[\[Chi]_DC?CharacterQ]:=Divisible[ConreyIndex[\[Chi]]^2-1,CharacterModulus[\[Chi]]];
RealCharacterQ[DC[1,1]] = True;
RealCharacterQ[_]:=False;

DC/:Sign[\[Chi]_DC?CharacterQ]:=\[Chi][-1];

(* The zero function takes the value 0 at -1, and is both even and odd. *)
DC/:Sign[\[Chi]_DC?zeroFunctionQ]:=0;
DC/:EvenQ[\[Chi]_DC?zeroFunctionQ]:=True;
DC/:OddQ[\[Chi]_DC?zeroFunctionQ]:=True;


DC/:EvenQ[\[Chi]_DC?CharacterQ]:= (Sign[\[Chi]] == 1);
DC/:OddQ[\[Chi]_DC?CharacterQ]:= (Sign[\[Chi]] == -1);

(* A character is primitive if it induces itself. *)
PrimitiveCharacterQ[\[Chi]_DC?CharacterQ]:=CharacterModulus[InducingCharacter[\[Chi]]]==CharacterModulus[\[Chi]];
PrimitiveCharacterQ[_]:=False;



(* ::Subsection::Closed:: *)
(*Induced Moduli: *)
(*InducedModulusQ, InducedModuli, Conductor, InducingCharacter*)


InducedModulusQ[\[Chi]_DC?CharacterQ,d_Integer]:=
  Module[
	  {q=CharacterModulus[\[Chi]]},
	Which[
		(* q is always an induced modulus *)
		d==q, True, 
		(*By definition, induced modulus must be a positive divisor of q *)
		Not[d>0 && Divisible[q,d]], False,
		(* using definition on page 187 (Section 8.7) of Apostol *)
		True, AllTrue[ Range[d+1,q,d], GCD[#,q]>1||\[Chi][#]==1&]
			]
		];	

InducedModulusQ[_,_]:=False;

(* Sadly does not use that if d is an induced modulus and d|Subscript[d, 2]|q, then Subscript[d, 2] is an induced modulus *)
InducedModuli[\[Chi]_DC?CharacterQ]:=Select[Divisors[CharacterModulus[\[Chi]]],InducedModulusQ[\[Chi],#]&];

(* The conductor is the modulus of the inducing character. InducedModulusQ and InducedModuli still work directly from the definition. *)
Conductor[\[Chi]_DC?CharacterQ]:=CharacterModulus[InducingCharacter[\[Chi]]];

(* The inducing character is found one prime power at a time, as characters factor over the prime powers dividing the modulus.
For an odd prime p with primitive root g and m=g^a modulo p^e, the character DC[p^e,m] takes g^b to Exp[2\[Pi] I a b/EulerPhi[p^e]]. 
If p^k is the power of p dividing a (and m is not 1), then this depends only on b modulo EulerPhi[p^(e-k)], so the conductor is p^(e-k),
and the inducing character has index g^(a/p^k). 
For p=2 and e>=3, with m=\[PlusMinus]5^a modulo 2^e, the same holds with 5 in place of g: if a is not 0 the conductor is 2^(e-k) and the index is \[PlusMinus]5^(a/2^k).
If a is 0, then the character is trivial (m=1) or is the character modulo 4 (m=-1).
Returns {conductor, index} for the factor of the character at p^e. *)
inducingPrimePower[{2,e_Integer},m_Integer]:=
	Module[
		{sign=If[Mod[m,4]==1||e==1,1,-1],r,a,k},
		r=Mod[sign*m,2^e];
		If[r==1,
			If[sign==1,{1,1},{4,3}],
			a=MultiplicativeOrder[5,2^e,{r}];
			k=IntegerExponent[a,2];
			{2^(e-k),Mod[sign*PowerMod[5,a/2^k,2^(e-k)],2^(e-k)]}]];

inducingPrimePower[{p_Integer,e_Integer},m_Integer]:=
	Module[
		{r=Mod[m,p^e],g,a,k},
		If[r==1,
			{1,1},
			g=PrimitiveRoot[p^2,1];
			a=MultiplicativeOrder[g,p^e,{r}];
			k=IntegerExponent[a,p];
			{p^(e-k),PowerMod[g,a/p^k,p^(e-k)]}]];

InducingCharacter[\[Chi]_DC?CharacterQ]:=
	Module[
		{q=CharacterModulus[\[Chi]],m=ConreyIndex[\[Chi]],parts},
		parts=DeleteCases[Map[inducingPrimePower[#,m]&,If[q==1,{},FactorInteger[q]]],{1,_}];
		If[parts==={},
			DC[1,1],
			DC[Times@@Map[First,parts],ChineseRemainder[Map[Last,parts],Map[First,parts]]]]];


(* ::Subsection::Closed:: *)
(*Primitive Characters:*)
(*NumberOfPrimitiveCharacters, PrimitiveCharacters*)


NumberOfPrimitiveCharacters[q_Integer?Positive]:=
	Module[
		{factorization=FactorInteger[q],term},
		term=factorization/.{{1,1}->1,{p_,1}:>(1-2/p),{p_,e_/;e>1}:>(1-1/p)^2};
		q*(Times@@term)];
NumberOfPrimitiveCharacters::parity = "`1` is not 0 (for even characters) or 1 (for odd characters).";

NumberOfPrimitiveCharacters[q_Integer?Positive,a_]:=
	Null/;(Not[MatchQ[a,0|1]]&&(Message[NumberOfPrimitiveCharacters::parity,a];False));

NumberOfPrimitiveCharacters[q_Integer?Positive,a:(0|1)]:=
	1/2 (NumberOfPrimitiveCharacters[q]+(-1)^a*
		Which[
			OddQ[q],MoebiusMu[q],
			OddQ[q/2],0,
			OddQ[q/4],-MoebiusMu[q/4],
			True,0]);

PrimitiveCharacters[q_Integer?Positive]:=Map[DC[q,#]&,Select[CharacterIndices[q],PrimitiveCharacterQ[DC[q,#]]&]];


(* ::Subsection::Closed:: *)
(*Character Table:*)
(*CharacterTable*)


Options[CharacterTable]={Method->List};
CharacterTable[q_Integer?Positive,OptionsPattern[]]:=
	Module[{PHI,ct},
		PHI=CharacterIndices[q];
		ct=Table[DC[q,m][PHI],{m,PHI}];
		Which[
			OptionValue[Method]===TableForm,
				TableForm[ct,TableHeadings->{"DC["<>ToString[q]<>","<>ToString[#]<>"]"&/@PHI,PHI}],
			OptionValue[Method]===List,
				ct,
			True,
				OptionValue[Method][ct]
		]
	];
(*SAD: CharacterTable doesn't take advantage of symmetry.*)


(* ::Subsection::Closed:: *)
(*Character Arithmetic:*)
(*ConjugateCharacter, CharacterOrder, Times, Equal, LiftCharacter, FactorCharacter*)


ConjugateCharacter[\[Chi]_DC?CharacterQ]:=Module[
	{inverse},
	inverse=PowerMod[ConreyIndex[\[Chi]],-1,CharacterModulus[\[Chi]]];
	DC[CharacterModulus[\[Chi]],inverse]];
ConjugateCharacter[DC[1,1]]=DC[1,1];
(* The conjugate of the zero function is the zero function. *)
ConjugateCharacter[\[Chi]_DC?zeroFunctionQ]:=\[Chi];

CharacterOrder[\[Chi]_DC?CharacterQ]:=MultiplicativeOrder[ConreyIndex[\[Chi]],CharacterModulus[\[Chi]]];
CharacterOrder::list = "`1` is not a nonempty list of Dirichlet characters with the same modulus as `2`.";

sameModulusListQ[\[Chi]_,A_]:=MatchQ[A,{__DC}]&&AllTrue[A,TrueQ[CharacterQ[#]]&&CharacterModulus[#]==CharacterModulus[\[Chi]]&];

CharacterOrder[\[Chi]_DC?CharacterQ,A_List]/;sameModulusListQ[\[Chi],A]:=MultiplicativeOrder[ConreyIndex[\[Chi]],CharacterModulus[\[Chi]],Map[ConreyIndex,A]];

CharacterOrder[\[Chi]_DC?CharacterQ,A_]:=
	Null/;(Not[sameModulusListQ[\[Chi],A]]&&(Message[CharacterOrder::list,A,\[Chi]];False));


LiftCharacter::mult = "`1` is not a positive integer that is a multiple of the modulus of `2`.";

liftModulusQ[\[Chi]_,NewQ_]:=TrueQ[IntegerQ[NewQ]&&NewQ>0&&Divisible[NewQ,CharacterModulus[\[Chi]]]];

LiftCharacter[\[Chi]_DC?CharacterQ,NewQ_]:=
	Null/;(Not[liftModulusQ[\[Chi],NewQ]]&&(Message[LiftCharacter::mult,NewQ,\[Chi]];False));

(* Nothing to do if the modulus does not change. This also covers the modulus 1, which has no prime factors. *)
LiftCharacter[\[Chi]_DC?CharacterQ,NewQ_Integer?Positive]/;NewQ==CharacterModulus[\[Chi]]:=DC[NewQ,ConreyIndex[\[Chi]]];

LiftCharacter[\[Chi]_DC?CharacterQ,NewQ_Integer?Positive]/;liftModulusQ[\[Chi],NewQ]:=Module[
	{q=CharacterModulus[\[Chi]],
	m=ConreyIndex[\[Chi]],
	F=FactorInteger[NewQ],
	residues,
	moduli,
	twoRule,
	pRule},
	
	twoRule={2,e_Integer}:>
		Which[
			IntegerExponent[q,2]==0,1,
			IntegerExponent[q,2]==e,m,
			True,If[Mod[Mod[m,2^IntegerExponent[q,2]],4]==1,1,-1]*PowerMod[m,2^(e-IntegerExponent[q,2]),2^e]];
	pRule={p_Integer,e_Integer}:>If[IntegerExponent[q,p]==0,1,Mod[PowerMod[m,p^(e-IntegerExponent[q,p]),p^e],p^e]];
	
	residues=F/.{twoRule,pRule};
	moduli=F/.{p_Integer,e_Integer}:>p^e;
	DC[NewQ,ChineseRemainder[residues,moduli]]];


(* ::Text:: *)
(*A character with modulus q is, in exactly one way, a product of characters whose moduli are the prime powers in the factorization of q: the factor of DC[q,m] at p^e is DC[p^e,m] (with m reduced modulo p^e). A character of order n is, in exactly one way, a product of characters whose orders are the prime powers in the factorization of n, and each of them is a power of the character. FactorCharacter does the first and then the second, and then replaces each factor by the primitive character that induces it, which is the same function because the modulus is still a power of the same prime. A factor at p^e that is principal becomes DC[p,1].*)


(* The factors of DC[pe,r], where pe is a power of the prime p. The exponent c is 1 modulo the prime power dividing the order and 0 modulo the rest of the order. *)
factorPrimePower[pe_Integer,p_Integer,r_Integer]:=
	Module[
		{n=MultiplicativeOrder[r,pe],primePowers},
		If[n==1,
			{DC[p,1]},
			primePowers=Map[#[[1]]^#[[2]]&,FactorInteger[n]];
			Map[
				Function[lk,
					With[{c=If[lk==n,1,ChineseRemainder[{1,0},{lk,n/lk}]]},
						InducingCharacter[DC[pe,PowerMod[r,c,pe]]]]],
				primePowers]]];

(* The product of no characters is 1, which is not DC[1,1], so the trivial character is its own factorization. *)
FactorCharacter[\[Chi]_DC?CharacterQ]:=
	Module[
		{q=CharacterModulus[\[Chi]],m=ConreyIndex[\[Chi]]},
		If[q==1,
			{DC[1,1]},
			Flatten[Map[factorPrimePower[#[[1]]^#[[2]],#[[1]],Mod[m,#[[1]]^#[[2]]]]&,FactorInteger[q]]]]];


DC::zeropow = "`1` is the zero function, and it cannot be raised to the power `2`.";

(* A positive power of the zero function is the zero function. *)
DC/:Power[\[Chi]_DC?zeroFunctionQ,exponent_Integer?Positive]:=\[Chi];
DC/:Power[\[Chi]_DC?zeroFunctionQ,exponent_Integer?NonPositive]:=Null/;(Message[DC::zeropow,\[Chi],exponent];False);

DC/:Power[\[Chi]_DC?CharacterQ,exponent_Integer]:=Module[
	{q=CharacterModulus[\[Chi]],
	m=ConreyIndex[\[Chi]]},
	DC[q,Mod[PowerMod[m,exponent,q],q,1]]];


DC/:Equal[DC[q1_Integer,m1_Integer],DC[q2_Integer,m2_Integer]]:=
Module[{g1,g2,f1,f2,p,e1,e2,M},
	{g1,g2}={CoprimeQ[q1,m1],CoprimeQ[q2,m2]};
	If[Not[g1]||Not[g2],Return[g1==g2]];
	(* we know: neither DC is 0 *)

	If[q1>q2,Return[DC[q2,m2]==DC[q1,m1]]];
	(* we know: q1 \[LessEqual] q2 *)

	If[q1==q2,Return[Mod[m1,q1]==Mod[m2,q1]]];
	(* we know: q1 < q2 *)

	{f1,f2}=Map[FactorInteger,{q1,q2}];
	(*Are they zero in the same places?*)
	If[Not[(First/@f1)==(First/@f2)],Return[False]];
	(* we know: f1 and f2 have the same length *)

	(*Prime powers are the base case*)
	If[Length[f1]==1,
		{p,e1}=f1[[1]];
		{p,e2}=f2[[1]];
		If[p==2,
			M=Mod[m1,q1];Mod[If[Mod[M,4]==1,1,-1]*m2,q2]==PowerMod[M,2^(e2-e1),q2],
			Mod[m2,q2]==PowerMod[m1,p^(e2-e1),q2]],

	AllTrue[Table[{DC[f1[[k,1]]^f1[[k,2]],m1],DC[f2[[k,1]]^f2[[k,2]],m2]},{k,Length[f1]}],Equal@@#&]
	]
];


(* A product with the zero function as a factor is the zero function. *)
DC/:Times[DC[q1_Integer?Positive,m1_Integer],DC[q2_Integer?Positive,m2_Integer],othercharacters___]:=
Which[
Not[CoprimeQ[q1,m1]&&CoprimeQ[q2,m2]],
Times[DC[LCM[q1,q2],0],othercharacters],

q1==q2,
Times[DC[q1,Mod[m1 m2,q1,1]],othercharacters],

CoprimeQ[q1,q2],
Times[DC[q1 q2,Mod[ChineseRemainder[{m1,m2},{q1,q2}],q1 q2,1]],othercharacters],

True,
Block[
{Q=LCM[q1,q2]},
Times[DC[Q,Mod[ConreyIndex[LiftCharacter[DC[q1,m1],Q]]*ConreyIndex[LiftCharacter[DC[q2,m2],Q]],Q,1]],othercharacters]
]
];


(* ::Subsection:: *)
(*Zeros of L-Series:*)
(*DirichletL, LFunctionXi, CharacterData, LFunctionZeroHeights, CountLZeros, CountLZerosBound, LFunctionZeros, and the deprecated names NTchi and LSeriesZeros*)


DC/:DirichletL[\[Chi]_DC?CharacterQ,s_]:=Module[{q,m},{q,m}=ConreyIndexToMathematicaIndex[\[Chi]];DirichletL[q,m,s]];
(* The L-series of the zero function is 0. *)
DC/:DirichletL[\[Chi]_DC?zeroFunctionQ,s_]:=0;


(* See http://arxiv.org/pdf/1102.2680v1.pdf for details and symmetries of Xi. *)
LFunctionXi[\[Chi]_DC?CharacterQ,t_]:=
	Module[
		{s=1/2+t I,b=Boole[OddQ[\[Chi]]],q,m},
		
		{q,m}=ConreyIndexToMathematicaIndex[\[Chi]];
		(\[Pi]/q)^(-(s+b)/2) Gamma[(s+b)/2]DirichletL[q,m,s]];


$ZeroDataFile = FileNameJoin[{$UserBaseDirectory,"ApplicationData","DirichletCharacters","dataset.mx"}];
$ZeroDataMaxModulus = 933;

CharacterData := CharacterData = Normal[Import[$ZeroDataFile]];


LFunctionZeroHeights[chi_DC?CharacterQ]:=LFunctionZeroHeights[chi]=
	Module[{primchar,conjchar,q,index,data,zeros,maxq=934},
		primchar=InducingCharacter[chi];
		q=CharacterModulus[primchar];
		If[
			q <= maxq,
			
			conjchar=ConjugateCharacter[primchar];
			index=Min[ConreyIndex[primchar],ConreyIndex[conjchar]];
			data = CharacterData[DC[q,index]];
			zeros = Which[
				RealCharacterQ[DC[q,index]], Union[data[[Key["zeros"]]],-data[[Key["zeros"]]]],
				index==ConreyIndex[primchar], data[[Key["zeros"]]],
				True, -data[[Key["zeros"]]]];
			{data[[Key["maxheight"]]],
			 SetAccuracy[zeros,11]
			},
			
			{0, {}}
		]
	];


(* ::Subsubsection:: *)
(*CountLZeros*)


(* ::Text:: *)
(*Let \[Chi] be primitive with modulus q, let a be 0 or 1 according to whether \[Chi] is even or odd, and let \[CapitalLambda](s)=(q/\[Pi])^((s+a)/2) \[CapitalGamma]((s+a)/2) L(s,\[Chi]) (times s(s-1) if q=1). The functional equation takes \[CapitalLambda](s,\[Chi]) to a multiple of the conjugate of \[CapitalLambda](1-Conjugate[s],\[Chi]), and so the number of zeros with height in the open interval (t1,t2) is F(t2)-F(t1), where \[Pi] F(t) is the argument of \[CapitalLambda](1/2+i t), defined by continuous variation along the segment from 2+i t to 1/2+i t, starting from the principal value of the logarithm at 2+i t. The gamma factor is handled by LogGamma, and Re[L(2+i t,\[Chi])]>0.*)


CountLZeros::intv = LFunctionZeros::intv = CountLZerosBound::intv = "`1` is not a bounded interval of heights. The heights should be given in the form Interval[{a1,b1},{a2,b2},...] with every endpoint a finite real number.";
CountLZeros::nodata = "The table of zeros was not found at `1`. All zeros will be counted numerically.";
CountLZeros::acc = "The numerical count of the zeros for `1` with height between `2` and `3` came to `4`, which is not close to an integer. An endpoint is probably very close to the height of a zero, and the number returned may be off by one.";


(* The variation of the argument of L(s,\[Chi]) along the segment from 2+i t to 1/2+i t, starting from the principal
argument at 2+i t. This is Im of the integral of L'/L along that segment, but L' is far slower than L in Mathematica,
so the argument is followed directly: a step is bisected until the argument changes by at most \[Pi]/6 across it.
Returns {argument, suspect}, with suspect True if L vanishes at a sample point or the bisection does not settle. *)
argLOnCriticalLine[{q_Integer,j_Integer},t_Real]:=
	Module[
		{f,sigmas,values,step,suspect=False,total},
		f[sigma_]:=DirichletL[q,j,sigma+I t];
		sigmas=Reverse[0.5+1.5*(Range[0,12]/12.)^2]; (* from 2 down to 1/2, finer near 1/2 *)
		values=Map[f,sigmas];
		step[s1_,v1_,s2_,v2_,depth_]:=
			Which[
				v1==0||v2==0, suspect=True; 0.,
				Abs[Arg[v2/v1]]<=\[Pi]/6, Arg[v2/v1],
				depth>=40, suspect=True; Arg[v2/v1],
				True,
					With[{sm=(s1+s2)/2},
						With[{vm=f[sm]},
							step[s1,v1,sm,vm,depth+1]+step[sm,vm,s2,v2,depth+1]]]];
		total=Arg[First[values]]+
			Total[MapThread[step[#1,#2,#3,#4,0]&,{Most[sigmas],Most[values],Rest[sigmas],Rest[values]}]];
		{total,suspect}];


(* The function F(t) described above, for a primitive character. Returns {F(t), suspect}.
The zeta function has no zeros with height below 14, and for it F(t)=0 for |t|<14; this sidesteps the pole at s=1. *)
completedLArgument[prim_DC,t_Real]:=completedLArgument[prim,t]=
	Module[
		{q=CharacterModulus[prim],a,argL,suspect},
		If[q==1&&Abs[t]<14,
			{0.,False},
			a=Boole[OddQ[prim]];
			{argL,suspect}=argLOnCriticalLine[ConreyIndexToMathematicaIndex[prim],t];
			{(Im[LogGamma[(1/2+a+I t)/2]]+t/2*Log[q/\[Pi]]+If[q==1,\[Pi]*Sign[t],0]+argL)/\[Pi],suspect}]];


(* The number of zeros of L(s,prim) with height strictly between t1 and t2, by the argument principle. *)
numericalZeroCount[prim_DC,t1_Real,t2_Real]:=
	If[t1>=t2,
		0,
		Module[
			{F1,F2,suspect1,suspect2,count},
			{F1,suspect1}=completedLArgument[prim,t1];
			{F2,suspect2}=completedLArgument[prim,t2];
			count=Round[F2-F1];
			If[suspect1||suspect2||Abs[F2-F1-count]>0.1,
				Message[CountLZeros::acc,prim,t1,t2,F2-F1]];
			count]];


(* Returns {H, zeros}, where zeros contains the height of every zero of L(s,prim) whose height is at most H in absolute value.
Returns {0,{}} if nothing is tabulated for prim, or if the table is not installed. *)
tabulatedZeros[prim_DC]:=
	Which[
		CharacterModulus[prim]>$ZeroDataMaxModulus,
			{0,{}},
		Not[FileExistsQ[$ZeroDataFile]],
			If[Not[TrueQ[$ZeroDataWarned]],$ZeroDataWarned=True;Message[CountLZeros::nodata,$ZeroDataFile]];
			{0,{}},
		True,
			LFunctionZeroHeights[prim]];


(* The number of zeros with height in the closed interval [a,b]: the table for heights in [-H,H], numerics outside. *)
countZerosOnSegment[prim_DC,H_,zeros_List,{a_Real,b_Real}]:=
	If[H==0,
		numericalZeroCount[prim,a,b],
		Count[zeros,z_/;Max[a,-H]<=z<=Min[b,H]]
			+If[a<-H,numericalZeroCount[prim,a,Min[b,-H]],0]
			+If[b>H,numericalZeroCount[prim,Max[a,H],b],0]];


heightIntervalQ[T_]:=MatchQ[T,_Interval]&&MatchQ[N[List@@T],{{_Real,_Real}...}];


CountLZeros[\[Chi]_DC?CharacterQ,T_Interval?heightIntervalQ]:=
	Module[
		{prim=InducingCharacter[\[Chi]],H,zeros},
		{H,zeros}=tabulatedZeros[prim];
		Total[Map[countZerosOnSegment[prim,H,zeros,#]&,N[List@@T]]]];

(* Anything else is a mistake: say what is wrong, and return unevaluated. *)
CountLZeros[args___]:=Null/;(countLZerosComplaint[args];False);

countLZerosComplaint[\[Chi]_,T_]:=zeroArgumentsComplaint[CountLZeros,\[Chi],T];
countLZerosComplaint[args___]:=ArgumentCountQ[CountLZeros,Length[{args}],2,2];

(* Used by CountLZeros and by LFunctionZeros. Returns True if both arguments are fine, and otherwise issues a message and returns False. *)
zeroArgumentsComplaint[f_Symbol,\[Chi]_,T_]:=
	Which[
		characterProblem[f,\[Chi]], False,
		Not[heightIntervalQ[T]], Message[MessageName[f,"intv"],T]; False,
		True, True];


(* ::Subsubsection:: *)
(*NTchi*)


(* The old names. *)
NTchi[args___]:=CountLZeros[args];
LSeriesZeros[args___]:=LFunctionZeros[args];


(* ::Subsubsection:: *)
(*CountLZerosBound*)


(* ::Text:: *)
(*For primitive \[Chi] with modulus q and parity a, and real U<=V (with |U|,|V|>=2 if q=1), the number N([U,V],\[Chi]) of zeros with height in [U,V] satisfies*)
(*|N([U,V],\[Chi]) - M*(q;U,V,a)| <= L/(2 log L) + 1.79 L/log^2 L,*)
(*where L = log(q Sqrt[(1+|U|)(1+|V|)]), and M*(q;U,V,a) is 1/(2\[Pi]) times the integral from U to V of F(t) = log(q/\[Pi]) + Re \[Psi](1/4+a/2+i t/2).*)


(* The main term M*(q;U,V,a). The integral of Re \[Psi](1/4+a/2+i t/2) is 2 Im LogGamma[1/4+a/2+i t/2]. *)
zeroCountMainTerm[q_,a_,{U_,V_}]:=
	(V-U)/(2\[Pi])*Log[q/\[Pi]]+(Im[LogGamma[1/4+a/2+I V/2]]-Im[LogGamma[1/4+a/2+I U/2]])/\[Pi];

zeroCountErrorTerm[q_,{U_,V_}]:=
	With[{L=Log[q*Sqrt[(1+Abs[U])*(1+Abs[V])]]},
		L/(2*Log[L])+1.79*L/Log[L]^2];

(* {m,M}: the least and greatest integers allowed by the theorem for the number of zeros with height in [U,V]. 
The 10^-9 guards against the rounding of machine arithmetic excluding an integer that the theorem allows. *)
zeroCountTheoremBound[q_,a_,{U_Real,V_Real}]:=
	With[{main=zeroCountMainTerm[q,a,{U,V}],error=zeroCountErrorTerm[q,{U,V}]},
		{Max[0,Ceiling[main-error-10^-9]],Floor[main+error+10^-9]}];

(* The theorem needs |U|,|V|>=2 if q=1. The Riemann zeta function has no zeros with height between -14 and 14, 
so an endpoint there can be moved to -14 or 14 without changing the count. *)
zeroCountTheoremBound[1,a_,{U_Real,V_Real}]/;Abs[U]<14||Abs[V]<14:=
	With[{u=If[Abs[U]<14,14.,U],v=If[Abs[V]<14,-14.,V]},
		If[u<=v,zeroCountTheoremBound[1,a,{u,v}],{0,0}]];

(* {m,M} for the closed interval [U,V]: an exact count from the table for heights in [-H,H], and the theorem outside. *)
zeroCountBoundOnSegment[q_,a_,H_,zeros_List,{U_Real,V_Real}]:=
	If[H==0,
		zeroCountTheoremBound[q,a,{U,V}],
		{1,1}*Count[zeros,z_/;Max[U,-H]<=z<=Min[V,H]]
			+If[U<-H,zeroCountTheoremBound[q,a,{U,Min[V,-H]}],{0,0}]
			+If[V>H,zeroCountTheoremBound[q,a,{Max[U,H],V}],{0,0}]];

symmetricPiecesQ[pieces_List]:=pieces==Reverse[-Map[Reverse,pieces]];


CountLZerosBound[\[Chi]_DC?CharacterQ,T_Interval?heightIntervalQ]:=
	Module[
		{prim=InducingCharacter[\[Chi]],pieces=N[List@@T],q,a,H,zeros,m,M},
		q=CharacterModulus[prim];
		a=Boole[OddQ[prim]];
		{H,zeros}=tabulatedZeros[prim];
		{m,M}=If[pieces==={},{0,0},Total[Map[zeroCountBoundOnSegment[q,a,H,zeros,#]&,pieces]]];
		(* The zeros of a real character are symmetric about the real axis. This does not need L(1/2,\[Chi]) to be nonzero: 
		the root number of a real primitive character is 1, so the completed L-series is symmetric about 1/2 and a zero there has even multiplicity. *)
		If[RealCharacterQ[prim]&&symmetricPiecesQ[pieces],
			m=2*Ceiling[m/2];
			M=2*Floor[M/2]];
		Interval[{m,M}]];

(* Anything else is a mistake: say what is wrong, and return unevaluated. *)
CountLZerosBound[args___]:=Null/;(countLZerosBoundComplaint[args];False);

countLZerosBoundComplaint[\[Chi]_,T_]:=zeroArgumentsComplaint[CountLZerosBound,\[Chi],T];
countLZerosBoundComplaint[args___]:=ArgumentCountQ[CountLZerosBound,Length[{args}],2,2];


(* ::Subsubsection:: *)
(*LFunctionZeros*)


LFunctionZeros::step = "`1` is not a positive step size.";
LFunctionZeros::missing = "Found `1` sign changes, but there are `2` zeros for `3` with height between `4` and `5`. The zeros returned for that range are not reliable: zeros may be missing, or may be multiple or very close together.";


(* The heights, strictly between t1 and t2, of the zeros of L(s,prim) on the critical line, by sign changes.
With \[CurlyTheta](t) the argument of the gamma factor, Exp[I \[CurlyTheta](t)] L(1/2+i t) is a real function of t times a constant of modulus 1,
and completedLArgument gives the argument of that constant. The grid is refined until there are as many sign changes
as there are zeros, and then each zero is located by Brent's method. *)
searchForZeros[prim_DC,t1_Real,t2_Real,stepsize_]:=
	Module[
		{count=numericalZeroCount[prim,t1,t2],q,j,a,phase,Z,x,ts,vals,mids,changes,halvings=0},
		If[count==0,
			{},
			{q,j}=ConreyIndexToMathematicaIndex[prim];
			a=Boole[OddQ[prim]];
			phase=\[Pi]*First[completedLArgument[prim,t1]];
			Z[t_?NumericQ]:=Re[Exp[I*(Im[LogGamma[(1/2+a+I t)/2]]+t/2*Log[q/\[Pi]]-phase)]*DirichletL[q,j,1/2+I t]];
			changes[]:=Flatten[Position[Most[vals]*Rest[vals],_?Negative]];
			ts=Subdivide[t1,t2,Ceiling[(t2-t1)/Min[stepsize/.Automatic->Infinity,(t2-t1)/(4*count)]]];
			vals=Map[Z,ts];
			While[Length[changes[]]<count&&halvings<8,
				mids=MovingAverage[ts,2];
				ts=Riffle[ts,mids];
				vals=Riffle[vals,Map[Z,mids]];
				halvings++];
			If[Length[changes[]]!=count,
				Message[LFunctionZeros::missing,Length[changes[]],count,prim,t1,t2]];
			Table[
				x/.FindRoot[Z[x],{x,ts[[k]],ts[[k+1]]},Method->"Brent",AccuracyGoal->10,PrecisionGoal->10],
				{k,changes[]}]]];


(* The zeros with height in the closed interval [a,b]: the table for heights in [-H,H], a search outside. *)
zerosOnSegment[prim_DC,H_,zeros_List,{a_Real,b_Real},stepsize_]:=
	If[H==0,
		searchForZeros[prim,a,b,stepsize],
		Join[
			If[a<-H,searchForZeros[prim,a,Min[b,-H],stepsize],{}],
			Sort[N[Select[zeros,Max[a,-H]<=#<=Min[b,H]&]]],
			If[b>H,searchForZeros[prim,Max[a,H],b,stepsize],{}]]];


LFunctionZeros[\[Chi]_DC?CharacterQ,T_Interval?heightIntervalQ,stepsize:(Automatic|_?Positive):Automatic]:=
	Module[
		{prim=InducingCharacter[\[Chi]],H,zeros},
		{H,zeros}=tabulatedZeros[prim];
		Join@@Map[zerosOnSegment[prim,H,zeros,#,N[stepsize]]&,N[List@@T]]];

(* Anything else is a mistake: say what is wrong, and return unevaluated. *)
LFunctionZeros[args___]:=Null/;(lFunctionZerosComplaint[args];False);

lFunctionZerosComplaint[\[Chi]_,T_]:=zeroArgumentsComplaint[LFunctionZeros,\[Chi],T];
lFunctionZerosComplaint[\[Chi]_,T_,stepsize_]:=
	If[zeroArgumentsComplaint[LFunctionZeros,\[Chi],T],
		Message[LFunctionZeros::step,stepsize]];
lFunctionZerosComplaint[args___]:=ArgumentCountQ[LFunctionZeros,Length[{args}],2,3];

(*SAD: LFunctionZeros does not take advantage of symmetry of real characters when it searches.*)
(*SAD: LFunctionZeros does not go to arbitrary precision.*)
(*SAD: LFunctionZeros does not use Compile for the function whose sign changes it looks for.*)
(*SAD: LFunctionZeros only finds zeros on the critical line. A zero off the line, or a multiple zero, results in a warning.*)
(*SAD: LFunctionZeros refines the whole grid when a sign change is missing, rather than only where it is missing.*)


(* ::Subsection::Closed:: *)
(*Linear combinations of characters:*)
(*CharacterDecomposition*)


(* ::Text:: *)
(*The characters with modulus q are a basis for the functions on the integers that have period q and are 0 at every integer that has a common factor with q. For such a function f, the coefficient of \[Chi] is the sum of f(x) Conjugate[\[Chi](x)] over the units x modulo q, divided by EulerPhi[q].*)


CharacterDecomposition::vals = "`1` is not a nonempty list of numbers.";


(* The value of DC[q,m] at x is multiplicative in m and in x, so the values of the characters DC[q,g] at h, 
for generators g and h of the units modulo q, give all of the values of all of the characters with modulus q.
Returns {units, A, onGens}. Here units is CharacterIndices[q]. The i-th unit is the product of the generators raised to the powers A[[i]]. 
And DC[q,g] takes the value Exp[2 \[Pi] I onGens[[j,l]]/EulerPhi[q]] at h, for the j-th generator g and the l-th generator h. *)
unitCoordinates[q_Integer?Positive]:=
	Module[
		{phi=EulerPhi[q],units=CharacterIndices[q],gens=Generators[q],ords,tuples,coordinates},
		If[gens==={},
			{units,{{}},{}},
			ords=Map[MultiplicativeOrder[#,q]&,gens];
			tuples=Tuples[Map[Range[0,#-1]&,ords]];
			coordinates=AssociationThread[Map[Mod[Times@@PowerMod[gens,#,q],q]&,tuples],tuples];
			{units,
			 Map[coordinates,units],
			 Table[Mod[Round[phi*Arg[N[DC[q,g][h]]]/(2\[Pi])],phi],{g,gens},{h,gens}]}]];

(* A list of integers k, one for each unit x modulo q in increasing order, with DC[q,m] taking the value Exp[2 \[Pi] I k/EulerPhi[q]] at x. *)
characterExponents[q_Integer?Positive,m_Integer,{units_List,A_List,onGens_List}]:=
	If[onGens==={},
		{0},
		Mod[A . (A[[First[FirstPosition[units,Mod[m,q,1]]]]] . onGens),EulerPhi[q]]];
characterExponents[q_Integer?Positive,m_Integer]:=characterExponents[q,m,unitCoordinates[q]];

(* Returns {units, P}, where P is a matrix of integers with DC[q,units[[i]]] taking the value Exp[2 \[Pi] I P[[i,j]]/EulerPhi[q]] at units[[j]]. *)
characterPhaseTable[q_Integer?Positive]:=
	Module[
		{units,A,onGens},
		{units,A,onGens}=unitCoordinates[q];
		{units,If[onGens==={},{{0}},Mod[A . onGens . Transpose[A],EulerPhi[q]]]}];


(* Exact input gets exact coefficients, and a coefficient that is an ordinary or Gaussian rational number is returned as one. *)
tidyCoefficient[c_]:=
	With[{r=RootReduce[c]},
		If[FreeQ[r,_Root|_AlgebraicNumber],r,Simplify[c]]];


CharacterDecomposition[zs_List]/;zs=!={}&&VectorQ[zs,NumericQ]:=
	Module[
		{q=Length[zs],exact=(Precision[zs]===Infinity),phi,units,P,zeroQ,scale,values,coefficients,keep},
		phi=EulerPhi[q];
		scale=Max[Abs[N[zs]]];
		zeroQ=If[exact,PossibleZeroQ,Abs[#]<=10^-10*scale&];
		Which[
			(* the function has to be 0 away from the units *)
			q>1&&Not[AllTrue[Delete[zs,Map[List,CharacterIndices[q]]],zeroQ]],
				$Failed,
			True,
				{units,P}=characterPhaseTable[q];
				values=zs[[units]];
				coefficients=
					If[exact,
						Map[tidyCoefficient,(Exp[-2\[Pi]*I*P/phi] . values)/phi],
						(Exp[-2.*\[Pi]*I*P/phi] . N[values])/phi];
				keep=Flatten[Position[coefficients,c_/;Not[zeroQ[c]],{1},Heads->False]];
				If[keep==={},
					(* the zero function is 0 times the principal character *)
					{{If[exact,0,0.]},{DC[q,1]}},
					{If[exact,coefficients[[keep]],Chop[coefficients[[keep]],10^-10*scale]],Map[DC[q,#]&,units[[keep]]]}]]];

CharacterDecomposition[args___]:=Null/;(characterDecompositionComplaint[args];False);

characterDecompositionComplaint[x_]:=Message[CharacterDecomposition::vals,x];
characterDecompositionComplaint[args___]:=ArgumentCountQ[CharacterDecomposition,Length[{args}],1,1];


(* ::Subsection::Closed:: *)
(*Gauss sums:*)
(*GaussSum, RootNumber, JacobiSum*)


(* ::Text:: *)
(*The Gauss sum G(n,\[Chi]) of a function \[Chi] with period q is the sum of \[Chi](a) Exp[2 \[Pi] I a n/q] over a modulo q, and \[Tau](\[Chi])=G(1,\[Chi]). Four facts reduce every Gauss sum of a character to Gauss sums of primitive characters with prime modulus and order more than 2, which are the only ones that are computed as sums.*)
(*1. If \[Chi] has modulus q and is induced by the primitive character \[Psi] with modulus d, and r=q/GCD[q,n], then G(n,\[Chi]) is 0 unless d divides r, and then it is Conjugate[\[Psi](n/GCD[q,n])] \[Psi](r/d) MoebiusMu[r/d] EulerPhi[q]/EulerPhi[r] \[Tau](\[Psi]).*)
(*2. If \[Psi] is the product of characters \[Psi]i whose moduli qi are the prime powers in the factorization of d, then \[Tau](\[Psi]) is the product of the \[Psi]i(d/qi) \[Tau](\[Psi]i).*)
(*3. The primitive real character with modulus an odd prime p has \[Tau] equal to Sqrt[p] if p is 1 modulo 4, and I Sqrt[p] if p is 3 modulo 4.*)
(*4. A primitive character with modulus p^e and e>=2 has an explicit \[Tau], which is Sqrt[p^e] times a root of unity. See gaussPrimePower.*)
(*Roots of unity are kept as rational numbers f, standing for Exp[2 \[Pi] I f], so that they multiply exactly.*)


(* f with DC[q,m] taking the value Exp[2 \[Pi] I f] at x, or None if the value is 0. *)
characterPhase[DC[q_Integer,m_Integer],x_Integer]:=
	With[{value=DC[q,m][x],phi=EulerPhi[q]},
		If[value===0,
			None,
			Mod[Round[phi*Arg[N[value,30+Ceiling[Log[10,phi+1]]]]/(2\[Pi])],phi]/phi]];


(* A sum of roots of unity Exp[2 \[Pi] I f], done exactly, or numerically with the given precision. *)
sumOfRootsOfUnity[phases_List,precision_]:=
	Which[
		precision===Infinity, Total[Exp[2\[Pi]*I*phases]],
		precision===MachinePrecision, Total[Exp[2.*\[Pi]*I*N[phases]]],
		True, Total[Exp[2\[Pi]*I*N[phases,precision+10]]]];

toPrecision[x_,precision_]:=
	Which[
		precision===Infinity, x,
		precision===MachinePrecision, N[x],
		True, N[x,precision]];

precisionQ[precision_]:=precision===Infinity||precision===MachinePrecision||TrueQ[precision>0];


(* The sum of DC[q,m](a) Exp[2 \[Pi] I a/q] over the units a, with no cleverness. *)
gaussSumDirectly[q_Integer,m_Integer,precision_]:=
	Module[
		{coordinates=unitCoordinates[q]},
		sumOfRootsOfUnity[characterExponents[q,m,coordinates]/EulerPhi[q]+First[coordinates]/q,precision]];


(* ::Text:: *)
(*Let \[Chi] be primitive with modulus p^e, e>=2, and \[Alpha]=Floor[e/2]. On the integers 1+p^(e-\[Alpha])t the character is additive in t, and so \[Chi](1+p^(e-\[Alpha])t)=Exp[2 \[Pi] I c t/p^\[Alpha]] for an integer c. Writing a=u(1+p^(e-\[Alpha])t) in the Gauss sum and summing over t first leaves only the u that are -c modulo p^\[Alpha].*)
(*If e is even, there is one such u modulo p^\[Alpha], and \[Tau](\[Chi])=p^\[Alpha] \[Chi](u) Exp[2 \[Pi] I u/p^e].*)
(*If e is odd, there are p of them modulo p^(\[Alpha]+1), namely u0+p^\[Alpha]v, and \[Tau](\[Chi])=p^\[Alpha] times the sum over v of g(v)=\[Chi](u0+p^\[Alpha]v) Exp[2 \[Pi] I (u0+p^\[Alpha]v)/p^e]. For p=2 the two terms differ by a factor of I or -I. For odd p, g(v)/g(0) is Exp[2 \[Pi] I (b1 v+b2 v^2)/p], and the sum is a quadratic Gauss sum.*)
(*Returns {f, n, sums}, meaning \[Tau](\[Chi])=Exp[2 \[Pi] I f] Sqrt[n] times the product of the second parts of the pairs in sums, which is a list of pairs {modulus, value of a Gauss sum that had to be added up}.*)


gaussPrimePower[p_Integer,e_Integer,m_Integer,precision_]:=
	Module[
		{pe=p^e,alpha=Floor[e/2],chi,c,u0,g,f1,k1,k2,b1,b2,result=$Failed},
		chi=DC[pe,m];
		Which[
			e==1&&Mod[m,p]==p-1,
				result={If[Mod[p,4]==3,1/4,0],p,{}},
			e==1,
				result={0,1,{{p,gaussSumDirectly[p,m,precision]}}},
			True,
				c=p^alpha*characterPhase[chi,1+p^(e-alpha)];
				If[IntegerQ[c]&&CoprimeQ[c,p],
					u0=Mod[-c,p^alpha];
					g[v_]:=characterPhase[chi,u0+p^alpha*v]+(u0+p^alpha*v)/pe;
					Which[
						EvenQ[e],
							result={g[0],pe,{}},
						p==2,
							f1=Mod[g[1]-g[0],1];
							If[f1==1/4||f1==3/4,
								result={g[0]+If[f1==1/4,1/8,-1/8],pe,{}}],
						True,
							k1=p*Mod[g[1]-g[0],1];
							k2=p*Mod[g[2]-g[0],1];
							If[IntegerQ[k1]&&IntegerQ[k2],
								b2=Mod[(k2-2*k1)*PowerMod[2,-1,p],p];
								b1=Mod[k1-b2,p];
								If[b2!=0,
									result={g[0]-b1^2*PowerMod[4*b2,-1,p]/p+If[JacobiSymbol[b2,p]==-1,1/2,0]+If[Mod[p,4]==3,1/4,0],pe,{}}]]]]];
		(* This should not happen. If it does, the sum is still right. *)
		If[result===$Failed,result={0,1,{{pe,gaussSumDirectly[pe,m,precision]}}}];
		result];


(* \[Tau] of a primitive character, in the same form {f, n, sums}. *)
gaussPrimitive[DC[d_Integer,m_Integer],precision_]:=
	Module[
		{f=0,n=1,sums={},qi,mi,fi,ni,si},
		If[d>1,
			Do[
				qi=pe[[1]]^pe[[2]];
				mi=Mod[m,qi];
				{fi,ni,si}=gaussPrimePower[pe[[1]],pe[[2]],mi,precision];
				f+=fi+characterPhase[DC[qi,mi],d/qi];
				n*=ni;
				sums=Join[sums,si],
				{pe,FactorInteger[d]}]];
		{Mod[f,1],n,sums}];


(* G(n,\[Chi]) for a character, or 0 for the zero function. *)
gaussSumValue[\[Chi]_DC,n_Integer,precision_]:=
	Module[
		{q=CharacterModulus[\[Chi]],prim,d,r,f1,f2,f,size,sums},
		If[zeroFunctionQ[\[Chi]],Return[0]];
		prim=InducingCharacter[\[Chi]];
		d=CharacterModulus[prim];
		r=q/GCD[q,n];
		If[Not[Divisible[r,d]]||MoebiusMu[r/d]==0,Return[0]];
		f1=characterPhase[prim,n/GCD[q,n]];
		f2=characterPhase[prim,r/d];
		If[f1===None||f2===None,Return[0]];
		{f,size,sums}=gaussPrimitive[prim,precision];
		toPrecision[
			EulerPhi[q]/EulerPhi[r]*Sqrt[size]*Exp[2\[Pi]*I*Mod[f-f1+f2+If[MoebiusMu[r/d]==-1,1/2,0],1]]*Apply[Times,Map[Last,sums]],
			precision]];


dcFunctionQ[\[Chi]_]:=TrueQ[CharacterQ[\[Chi]]]||zeroFunctionQ[\[Chi]];

Options[GaussSum]={WorkingPrecision->Infinity};
Options[RootNumber]={WorkingPrecision->Infinity};
Options[JacobiSum]={WorkingPrecision->Infinity};

GaussSum::notchar = JacobiSum::notchar = "`1` is not a Dirichlet character. A character has the form DC[q,i] with q a positive integer and i an integer that is relatively prime to q.";
GaussSum::int = "`1` is not an integer.";
GaussSum::wprec = RootNumber::wprec = JacobiSum::wprec = "`1` is not a valid value for WorkingPrecision. It should be Infinity, MachinePrecision, or a positive number.";


GaussSum[\[Chi]_DC?dcFunctionQ,opts:OptionsPattern[]]:=GaussSum[\[Chi],1,opts];

GaussSum[\[Chi]_DC?dcFunctionQ,n_Integer,opts:OptionsPattern[]]:=
	With[{precision=OptionValue[WorkingPrecision]},
		gaussSumValue[\[Chi],n,precision]/;precisionQ[precision]];

GaussSum[args___]:=Null/;(gaussSumComplaint[args];False);

gaussSumComplaint[args___]:=
	Module[
		{positional=DeleteCases[{args},_Rule|_RuleDelayed],precision=WorkingPrecision/.Cases[{args},_Rule|_RuleDelayed]/.WorkingPrecision->Infinity},
		Which[
			Not[1<=Length[positional]<=2], ArgumentCountQ[GaussSum,Length[positional],1,2],
			Not[dcFunctionQ[First[positional]]], Message[GaussSum::notchar,First[positional]],
			Length[positional]==2&&Not[IntegerQ[Last[positional]]], Message[GaussSum::int,Last[positional]],
			Not[precisionQ[precision]], Message[GaussSum::wprec,precision]]];


(* The root number is for the primitive character that induces \[Chi]. *)
rootNumberValue[\[Chi]_DC,precision_]:=
	Module[
		{prim=InducingCharacter[\[Chi]],f,size,sums},
		{f,size,sums}=gaussPrimitive[prim,precision];
		toPrecision[
			Exp[2\[Pi]*I*Mod[f-Boole[OddQ[prim]]/4,1]]*Apply[Times,Map[Last[#]/Sqrt[First[#]]&,sums]],
			precision]];

RootNumber[\[Chi]_DC?CharacterQ,opts:OptionsPattern[]]:=
	With[{precision=OptionValue[WorkingPrecision]},
		rootNumberValue[\[Chi],precision]/;precisionQ[precision]];

RootNumber[args___]:=Null/;(rootNumberComplaint[args];False);

rootNumberComplaint[args___]:=
	Module[
		{positional=DeleteCases[{args},_Rule|_RuleDelayed],precision=WorkingPrecision/.Cases[{args},_Rule|_RuleDelayed]/.WorkingPrecision->Infinity},
		Which[
			Length[positional]!=1, ArgumentCountQ[RootNumber,Length[positional],1,1],
			characterProblem[RootNumber,First[positional]], Null,
			Not[precisionQ[precision]], Message[RootNumber::wprec,precision]]];


(* ::Text:: *)
(*The Jacobi sum of two functions with periods q1 and q2 is the sum of \[Chi](a) \[Psi](1-a) over a modulo LCM[q1,q2]. Every term is 0 or a root of unity, so the terms are counted by their value, and the sum is returned as a combination of roots of unity with integer coefficients.*)


(* The sum of n Exp[2 \[Pi] I f] over the pairs {f,n}, written in terms of the powers of one root of unity that are a basis, 
so that the result is the same however the sum was first written. In particular, a rational number comes out as a rational number. *)
rootsOfUnityCombination[counts_List]:=
	If[counts==={},
		0,
		Module[
			{order=Apply[LCM,Map[Denominator[First[#]]&,counts]],x,coefficients},
			coefficients=CoefficientList[
				PolynomialRemainder[Total[Map[Last[#]*x^(order*First[#])&,counts]],Cyclotomic[order,x],x],
				x];
			coefficients . Table[Exp[2\[Pi]*I*k/order],{k,0,Length[coefficients]-1}]]];

jacobiSumValue[\[Chi]_DC,\[Psi]_DC,precision_]:=
	Module[
		{q1=CharacterModulus[\[Chi]],q2=CharacterModulus[\[Psi]],first,second,phases},
		If[zeroFunctionQ[\[Chi]]||zeroFunctionQ[\[Psi]],Return[0]];
		(* the phases of the two characters at the units for their own moduli; a lookup of anything else is Missing *)
		first=AssociationThread[CharacterIndices[q1],characterExponents[q1,ConreyIndex[\[Chi]]]/EulerPhi[q1]];
		second=AssociationThread[CharacterIndices[q2],characterExponents[q2,ConreyIndex[\[Psi]]]/EulerPhi[q2]];
		phases=Table[
			With[{f=first[Mod[a,q1,1]],g=second[Mod[1-a,q2,1]]},
				If[MissingQ[f]||MissingQ[g],Nothing,Mod[f+g,1]]],
			{a,1,LCM[q1,q2]}];
		toPrecision[rootsOfUnityCombination[Tally[phases]],precision]];

JacobiSum[\[Chi]_DC?dcFunctionQ,\[Psi]_DC?dcFunctionQ,opts:OptionsPattern[]]:=
	With[{precision=OptionValue[WorkingPrecision]},
		jacobiSumValue[\[Chi],\[Psi],precision]/;precisionQ[precision]];

JacobiSum[args___]:=Null/;(jacobiSumComplaint[args];False);

jacobiSumComplaint[args___]:=
	Module[
		{positional=DeleteCases[{args},_Rule|_RuleDelayed],precision=WorkingPrecision/.Cases[{args},_Rule|_RuleDelayed]/.WorkingPrecision->Infinity},
		Which[
			Length[positional]!=2, ArgumentCountQ[JacobiSum,Length[positional],2,2],
			Not[dcFunctionQ[First[positional]]], Message[JacobiSum::notchar,First[positional]],
			Not[dcFunctionQ[Last[positional]]], Message[JacobiSum::notchar,Last[positional]],
			Not[precisionQ[precision]], Message[JacobiSum::wprec,precision]]];


(* ::Subsection::Closed:: *)
(*Messages for bad input*)


(* ::Text:: *)
(*These definitions are the least specific ones, so they are used only when nothing above applies. Each gives a message about the first argument, or about the number of arguments, and then leaves the input unevaluated. CountLZeros, CountLZerosBound, LFunctionZeros and IdentifyCharacter have their own versions above.*)


Scan[
	Function[{f,nmin,nmax},
		f[args___]:=Null/;(complainAboutCharacter[f,{args},nmin,nmax];False)]@@#&,
	{{ConreyIndexToMathematicaIndex,1,1},{LMFDBLink,1,1},{InducedModuli,1,1},{Conductor,1,1},{InducingCharacter,1,1},
	 {CharacterOrder,1,2},{LiftCharacter,2,2},{FactorCharacter,1,1},{ConjugateCharacter,1,1},{LFunctionXi,2,2},{LFunctionZeroHeights,1,1}}];

Scan[
	Function[{f,nmin,nmax},
		f[args___]:=Null/;(complainAboutModulus[f,{args},nmin,nmax];False)]@@#&,
	{{Generators,1,1},{CharacterIndices,1,1},{CharacterGroup,1,1},{PrimitiveCharacters,1,1},{NumberOfPrimitiveCharacters,1,2},
	 {CharacterTable,1,Infinity},{ConreyIndexFromMathematicaIndex,2,2}}];


(* ::Subsection::Closed:: *)
(*End the package*)


End[]
EndPackage[]
