\documentclass{article}

%{{{ header
\usepackage[hmargin=20mm,top=12mm,bottom=20mm]{geometry}

% unicode stuff
\usepackage[utf8x]{inputenc}
\usepackage{ucs}

%% to do :: https://news.ycombinator.com/item?id=1939396

\usepackage{multicol}
\usepackage[round]{natbib} % replaces {harvard}
\usepackage{etex}

\usepackage{hyperref}

%{{{ control sequences for lhs2TeX

%include agda.fmt

\newcommand{\textSigma}{$\Sigma$}
\newcommand{\textlambda}{$\lambda$}
\newcommand{\textalpha}{$\alpha$}
\renewcommand{\textbeta}{$\beta$}
%}}}

\begin{document}
\centerline{\sc \large Notes on Monads}
\vspace{.5pc}
\centerline{\sc Musa Alhassy}
\centerline{\it (rough draft)}
\vspace{2pc}
These rough notes are what I am learning about monads in Haskell,
C\#, and category theory.
\tableofcontents
%}}}

%%% READ ME: copy this, open (git / mingw32) terminal, right-click window top fram, edit -> paste.
%%%
%%% NAME=Monads ; lhs2TeX --agda $NAME.lagda > $NAME.tex && pdflatex $NAME.tex
%%% C-\  :: toggle (Agda) input method, ie turns \ active/passive.

\section{Syq as a GC}

\begin{verbatim}
\forall y,q \withspot y \leq U(q) \equiv L(y) \leq' q
where
* for fixed, arbitrary, s
* L     = \lamnbda y \withpot (s \over y, s \fcmp y \converse)
* U     = \lambda x \withspot x \fcmp s
* \leq  = \sqsubseteq, (OCC ordering)
* \leq' = \lambda x , y \withspot y \leq proj1 x \land proj2 x \leq y

This works since \leq' is the product of orders and so is a pointwise ordering
Moreover, with access to residuals, we find that
            L(y) \leq' q
\equiv  (s \over y, s \fcmp y \converse) \leq q'
\equiv   q \leq  s \over y \land  s \fcmp y \converse \leq q
\equiv   q \fcmp y \leq s  \land y \fcmp s \converse \leq q \converse
\end{verbatim}

The symmetric quotient, characterized by
|∀ q,s,y • y ⊑ q ⨾ s ≡ q ⨾ y ⊑ s ∧ y ⨾ s ˘ ⊑ q ˘|,
can be expressed as a Galois connection:
\begin{spec}
  ? ⊣ (⨾ s) 
\end{spec}
where the lower adoint can be calculated as follows,
\begin{spec}
  q ⨾ y ⊑ s  ∧  y ⨾ s ˘ ⊑ q ˘
≡⟨ residuals and converses ⟩
  q ⊑ s / y  ∧  s ⨾ y ˘ ⊑ q
≡⟨ converse ordering ⟩
  s / y ⊑˘ q  ∧ s ⨾ y ˘ ⊑ q
≡⟨ product ordering ⟩
  ⟨ s / y , s ⨾ y ˘ ⟩ ⊑˘×⊑ ⟨q , q⟩
≡⟨ define L = λ y • ⟨ s / y , s ⨾ y ˘⟩ ; define I = λ q • ⟨ q , q ⟩ ⟩
  (L y) ⊑˘×⊑ I q
≡⟨ relations ⟩
  L y ((⊑˘ × ⊑) ⨾ I ˘) q
\end{spec}
Hence,
\begin{spec}
   y ⊑ q ⨾ s
≡  ⟨ s / y , s ⨾ y ˘⟩ ((⊑˘ × ⊑) ⨾ I ˘) q
\end{spec}
That is,
\begin{spec}
  (λ y • ⟨s / y , s ⨾ y ˘⟩) ⊣ (⨾ s)
\end{spec}

\section{?}

\url{https://monadmadness.wordpress.com/2015/01/02/monoids-functors-applicatives-and-monads-10-main-ideas/}

\url{http://blog.sigfpe.com/2008/11/from-monoids-to-monads.html}

\url{http://www.michael-noll.com/blog/2013/12/02/twitter-algebird-monoid-monad-for-large-scala-data-analytics/}

\href{http://andrew.gibiansky.com/blog/haskell/haskell-abstractions/}{Abstraction in Haskell (Monoids, Functors, Monads)}

\section{Introduction}
Sets, with propositonal equality, rather than setoids will be used
for ease... In fact, we could go to an arbitrary category if we want
to be oh so general.

Rather, from \url{http://cs.ioc.ee/~james/papers/Assisted_Monads.pdf},
\begin{quote}
Previous efforts have centred around using setoids (sets equipped with an
equivalence relation) to encode equality [8, 5, 10]. For categories, this means that a homset would be coded
as a setoid, with morphism equality as the equivalence relation of the setoid. In our opinion the main
problem with this approach is that the setoids clutter up the the development: very soon all one can see are
setoids and the category theory becomes buried; we must spend most of our effort showing that operations
respect equivalence relations instead of reasoning about category theory.
\end{quote}
It would be nice `` to provide the power of setoid constructions without the technical burden on the user''.

\begin{code}
open import Level

-- propositonal (`reference' / normal-form) equality
open import RATH.PropositionalEquality

-- dependent pairs : |Σ x ∶ A • B| is essentially |{x ∶ A ∣∙ (x, B x) }|
open import RATH.Data.Product using (_,_ ; proj₁ ; proj₂ ; Σ∶• ; _×_)

-- to talk of monoids
open import Algebra.Structures using (IsMonoid ; module IsMonoid)
-- open import Algebra using (Monoid ; module Monoid)

-- pointwise equality for functions
open import Relation.Binary.PropositionalEquality using() renaming (_≗_ to _≈_)

-- usual functional combinators
open import Function using (_∘_ ; id)

module Monads where
\end{code}

%{{{ IsFunctor
\section{IsFunctor}

\url{https://www.fpcomplete.com/user/bartosz/understanding-algebras}

\url{http://math.stackexchange.com/questions/605563/how-does-this-definition-capture-the-intuitive-notion-of-an-algebra}
has an interesting example of Banach spaces ;)

\href{https://gist.github.com/CodaFi/5a4a76da87beaf8447c2}{monands wtf}

\href{http://people.inf.elte.hu/divip/AgdaTutorial/Index.html}{interactive agda tutorial}

\href{http://web.cecs.pdx.edu/~mpj/pubs/RR-1004.pdf}{composing monads ; with comprehension notation}

\url{http://stackoverflow.com/questions/44965/what-is-a-monad}
has an application of async programming via monads ;)

A functor is nothing more than a pair of mappings |(F, map)|
that map objects to objects and arrows to arrows such that
the arrow structure is preserved: all finite compositions are
preserved (including the empty composition, ie identity arrow).

\begin{code}
record IsFunctor {ℓ : Level} (F : Set ℓ → Set ℓ) : Set (suc ℓ) where
  field
   map    : ∀{a b} → (a → b) → (F a → F b)
   map-id : ∀{a : Set ℓ} → map {a} id ≈ id
   map-∘  : ∀{a b c}{f : b → c}{g : a → b} → map f ∘ map g ≈ map (f ∘ g)
\end{code}

%{{{ Comprehension notation for map
\subsection{Comprehension notation for map}
\begin{code}
  [|←] : ∀{a b} → (a → b) → F a → F b
  [|←] {a} {b} f e = map {a} {b} f e

  infix -666 [|←]
  syntax [|←] (\x → exp) e = [ exp ∣ x ← e ]

  -- All `packagables' are expressible as comprehensions; cf |{ x ∣ x ∈ X } = x|.
  extensionality : ∀{a}{e : F a} → [ x ∣ x ← e ] ≡ e
  extensionality {a}{e} = map-id e

  -- We may trade a function from the range to the body
  trading : ∀{a b c}{e : F a}{f : b → c}{g : a → b}
        → [ f x ∣ x ← map g e ] ≡ [ f (g x) ∣ x ← e ]
  trading {a} {b} {c} {e} =  map-∘ e
\end{code}
%% \verb+use \| for ∣+

\begin{code}
  -- `comprehension body congruence'
  []-≡-cong₁ : ∀{a b}{e : F a}{exp exp′ : b}
           → exp ≡ exp′ → [ exp ∣ x ← e ] ≡ [ exp′ ∣ x ← e ]
  []-≡-cong₁ ≡-refl = ≡-refl

  []-≡-cong₁2 : ∀{a b}{e : F a}{exp exp′ : b}
           → exp ≡ exp′ → [ exp ∣ x ← e ] ≡ [ exp′ ∣ x ← e ]
  []-≡-cong₁2 ≡-refl = ≡-refl

  -- `comprehension range congruence'
  []-≡-cong₂ : ∀{a b}{e e′ : F a}{exp : b}
           → e ≡ e′ → [ exp ∣ x ← e ] ≡ [ exp ∣ x ← e′ ]
  []-≡-cong₂ ≡-refl = ≡-refl
\end{code}
%}}}


\href{http://hackage.haskell.org/package/base-4.2.0.1/docs/Control-Monad-Instances.html}{Monad examples}

\href{http://www.stephendiehl.com/posts/adjunctions.html}{from adjunctions to monads via string-diagrams and haskell code}

\href{http://covariant.me/notes/rep-functors.html#examples-1}{maybe is not representable!}
%{{{ Maybe
\subsection{Maybe}
\begin{code}
data Maybe {ℓ : Level} (A : Set ℓ) : Set ℓ where
  Nothing : Maybe A
  Just    : A → Maybe A

Maybe⟨_,_⟩ : ∀{ℓ ℓ′ } {A : Set ℓ} {B : Set ℓ′ } → B → (A → B) → Maybe A → B
Maybe⟨ b , f ⟩ Nothing = b
Maybe⟨ b , f ⟩ (Just x) = f x

Maybe-≡-cong⟨_,_⟩ : ∀{ℓ ℓ′ } {A : Set ℓ } { B : Set ℓ′ } {a b : B} {f g : A → B} → a ≡ b → f ≈ g → Maybe⟨ a , f ⟩ ≈ Maybe⟨ b , g ⟩
Maybe-≡-cong⟨ a≡b , f≈g ⟩ Nothing = a≡b
Maybe-≡-cong⟨ a≡b , f≈g ⟩ (Just x) = f≈g x
\end{code}

\begin{code}
MaybeIsFunctor : {ℓ : Level} → IsFunctor {ℓ} Maybe
MaybeIsFunctor {ℓ} = record { map = map ; map-id =  map-id ; map-∘ = map-∘ }
  where
  map : ∀{A B} → (A → B) → Maybe A → Maybe B
  map f = Maybe⟨ Nothing , Just ∘ f ⟩

  map-id : ∀ {a} (x : Maybe a) → map id x ≡ x
  map-id Nothing  = ≡-refl
  map-id (Just x) = ≡-refl
  -- by definition unfolding

  map-∘ : ∀{A B C}{f : B → C}{g : A → B} (x : Maybe A) → map f (map g x) ≡ map(f ∘ g) x
  map-∘ {A}{B}{C}{f}{g} Nothing = ≡-refl
  map-∘ {A}{B}{C}{f}{g} (Just x) = ≡-refl
  -- by definition unfolding
\end{code}
%}}}

%{{{ Pairs induce functors
\subsection{Pairs induce functors}
A pair |(s,x)| can be construed as saying element |x| has state |s|.
For example, consider the states to be health condition and elements to be people
in the world. Another example is the states to be even-odd and elements to be
integers.

No surprise, by leaving the state can changing only the element under consideration,
we obtain a functor:
\begin{code}
PairIsFunctor : ∀{ℓ} → (S : Set ℓ) → IsFunctor {ℓ} (λ X → S × X)
PairIsFunctor {ℓ} S = record { map = λ{a b} f s,a → proj₁ s,a , f (proj₂ s,a)
  ; map-id = λ{a} s,x → ≡-refl
  ; map-∘ = λ{a b c f g} s,a → ≡-refl}
\end{code}

\subsubsection{Projection combinators}
For convenience, especially in the section about monads induced by pairs,
we introduce some combinations of projections.

\begin{code}
proj₂₁ : ∀{c₁ c₂ c₃} {A : Set c₁} {B : Set c₂ } {D : A → B → Set c₃}
  → Σ x ∶ A • (Σ y ∶ B • D x y) → B
proj₂₁ = λ e → proj₁( proj₂ e )

proj₂₂ : ∀{c₁ c₂ c₃} {A : Set c₁} {B : Set c₂ } {D : A → B → Set c₃}
  → (tuple : Σ x ∶ A • (Σ y ∶ B • D x y)) → D (proj₁ tuple) (proj₂₁ tuple)
proj₂₂ = proj₂ ∘ proj₂

proj₂₂₁ : ∀{c₁ c₂ c₃ c₄ } {A : Set c₁} {B : Set c₂ } {C : Set c₃} {D : A → B → C → Set c₄}
  → Σ x ∶ A • (Σ y ∶ B • (Σ z ∶ C • (D x y z))) → C
proj₂₂₁ e = proj₁ (proj₂₂ e)

proj₂₂₂ : ∀{c₁ c₂ c₃ c₄ } {A : Set c₁} {B : Set c₂ } {C : Set c₃} {D : A → B → C → Set c₄}
  → (t : Σ x ∶ A • (Σ y ∶ B • (Σ z ∶ C • (D x y z))))
  → D (proj₁ t) (proj₂₁ t) (proj₂₂₁ t)
proj₂₂₂ e = proj₂ (proj₂₂ e)
\end{code}
%}}}

%{{{ Reader
\section{Reader}
A function |E → X| can be thought of reading a property or attribute,
of type |X|, from an environment |E|.
An ``X-component of an E-context''.

\begin{code}
Reader : {ℓ ℓ′ : Level} (E : Set ℓ)(X : Set ℓ′ ) → Set (ℓ′ ⊔ ℓ)
Reader E X = E → X

ReaderIsFunctor : {ℓ : Level} (E : Set ℓ) → IsFunctor {ℓ} (Reader E)
ReaderIsFunctor {ℓ} E = record
  { map = λ f v → f ∘ v ; map-id = λ _ → ≡-refl ; map-∘ = λ _ → ≡-refl }
\end{code}
%}}}

\begin{code}
record Functor (ℓ : Level) : Set (suc ℓ) where
  field
    F : Set ℓ → Set ℓ
    isFunctor : IsFunctor {ℓ} F

  open IsFunctor isFunctor
  
  Algebra : Set (suc ℓ)
  Algebra = Σ X ∶ Set ℓ • (F X → X)

  -- homomorphism
  _⟶_ : Algebra → Algebra → Set ℓ
  (X , α) ⟶ (Y , β) = Σ f ∶ ( X → Y ) • f ∘ α ≈ β ∘ map f
  {- paths are identical:
    F X ---α---> X
    |            |
    |            |
   F f           f
    |            |
    |            |
    v            v
    F Y ---β---> Y
  -}

  -- To do : move this to pairing section
  _₁ : {a b : Level} {A : Set a} {B : A → Set b} → Σ x ∶ A • B x → A
  (x , bx)₁ = x

  _₂ : {a b : Level} {A : Set a} {B : A → Set b} → (p : Σ x ∶ A • B x) → B (p ₁)
  (x , bx)₂ = bx

  record InitialAlgebra : Set (suc ℓ) where
    field
      T : Set ℓ
      α : F T → T
      cata : (β : Algebra) → (T , α) ⟶ β
      unique : (β : Algebra) → (f : (T , α) ⟶ β) → f ₁ ≈ (cata β)₁ 
\end{code}

\url{http://stackoverflow.com/questions/6221531/how-to-convert-a-free-monad-into-a-functor}

\url{https://www.fpcomplete.com/user/dolio/many-roads-to-free-monads}

Now what is the inital algebra of, say, the maybe monad?
\begin{code}
module _ {ℓ : Level} where
  open Functor (record { F = Maybe ; isFunctor = MaybeIsFunctor {ℓ} })

  -- note that |Fix| is the desired inital algebra
  data ℕ : Set ℓ where Fix : Maybe ℕ → ℕ

  Zero : ℕ
  Zero = Fix Nothing

  Suc : ℕ → ℕ
  Suc = Fix ∘ Just

  Maybeℕ→ℕ : Maybe ℕ → ℕ
  Maybeℕ→ℕ = Maybe⟨ Zero , Suc ⟩

-- Note |Algebra ≅ ∀{S} → S × (S → S)|
  -- Nothing -> S ; Just -> S → S
  -- That is |Algebra ≅ Maybe⟨_,_⟩|

  -- |(If n ≡ 0 then e else βⁿ) where algebra ≅ (e , β)|
  Maybe→Algebra : (β : Algebra) → ℕ → β ₁
  Maybe→Algebra β (Fix x) = Maybe⟨ (β ₂) Nothing , (β ₂) ∘ Just ∘ (Maybe→Algebra β) ⟩ x

\end{code}
\begin{spec}

  -- fusion
  ∘-Maybe : ∀{X Y Z : Set ℓ} → {e : Y} → {f : X → Y} → (h : Y → Z) → h ∘ Maybe⟨ e , f ⟩ ≈ Maybe⟨ h e , h ∘ f ⟩
  ∘-Maybe h Nothing = ≡-refl
  ∘-Maybe h (Just x) = ≡-refl

  MaybeInitial : InitialAlgebra
  MaybeInitial = record { T = ℕ ; α = Maybeℕ→ℕ
    ; cata = λ β → (λ n → Maybe→Algebra β n) , (λ x →  ≡-begin
      Maybe→Algebra β (Maybeℕ→ℕ x)
     ≡⟨⟩
       Maybe→Algebra β (Maybe⟨ Zero , Suc ⟩ x)
     ≡⟨ ∘-Maybe (Maybe→Algebra β) x ⟩
       Maybe⟨ Maybe→Algebra β Zero , Maybe→Algebra β ∘ Suc ⟩ x
     ≡⟨ Maybe-≡-cong⟨ ≡-refl , (λ _ → ≡-refl) ⟩ x ⟩
       Maybe⟨ (β ₂) Nothing , β ₂ ∘ Just ∘ (Maybe→Algebra β) ⟩ x 
     ≡˘⟨ ∘-Maybe (β ₂) x ⟩
      (β ₂) (Maybe⟨ Nothing , Just ∘ (Maybe→Algebra β) ⟩ x)
    ≡∎)
    ; unique = λ β f → λ x → ≡-sym( ≡-begin
      Maybe→Algebra β x
     ≡⟨ {!!} ⟩
       proj₁ f x
    ≡∎) }
\end{spec}
%}}}


%{{{ IsPremonad
\section{IsPremonad}
Premonad iff functor with unit
\begin{code}
record IsPremonad (ℓ : Level) (M : Set ℓ → Set ℓ) : Set (suc ℓ) where
  field
   isFunctor : IsFunctor M
   unit      : ∀{a} → a → M a

  open IsFunctor isFunctor
  field map-unit : ∀{a b}{f : a → b} → map f ∘ unit ≈ unit ∘ f 
\end{code}

%{{{ Comprehension notation for unit
\subsection{Comprehension notation for unit}
\begin{code}
  [] : ∀{a} → a → M a
  [] = unit

  infix -666 []
  syntax [] exp = [ exp ]

  one-point-rule : ∀{a b}{f : a → b}{e : a} → [ f x ∣ x ← unit e ] ≡ [ f e ]
  one-point-rule = \ {a b f e} → map-unit e
\end{code}
%}}}

%{{{ Maybe
\subsection{Maybe}
\begin{code}
MaybeIsPremonad : {ℓ : Level} → IsPremonad ℓ Maybe
MaybeIsPremonad {ℓ} = record { isFunctor = MaybeIsFunctor ; unit = Just ; map-unit = \ e → ≡-refl }
  where
  open IsFunctor {ℓ} MaybeIsFunctor
  map-unit : ∀{A B}{f : A → B} (x : A) → map f (Just x) ≡ Just (f x)
  map-unit x = ≡-refl
\end{code}
The purpose of the |where| clause is merely to express the type of |map-unit|,
as |≡-refl| seems suspicous on its own.
%}}}

%{{{ Pairing with a pointed set induces a premonad
\subsection{Pairing with a pointed set induces a premonad}
What is the default state of an element? Well that depends on
the states in consideration and whether they even have a notion
of `default'.

\begin{code}
PointedSetPairIsPremonad : ∀{ℓ} → (S : Set ℓ) → (point : S) → IsPremonad ℓ (λ X → S × X)
PointedSetPairIsPremonad {ℓ} S point =  record {
    isFunctor = PairIsFunctor S
  ; unit = λ x → (point , x)
  ; map-unit = λ{a b f} x → ≡-refl }
\end{code}

Note that we could have packaedg a pointed set as, say, a record
but then the premonad proof type would have a bit too much of overhead:
\begin{spec}
record PointedSet (ℓ : Level) : Set (ℓsuc ℓ) where
  field
    Carrier : Set ℓ
    Point   : Carrier

PointedSetPairIsPremonad : ∀{ℓ} → (PS : PointedSet ℓ)
  → let open PointedSet PS in IsPremonad ℓ (λ X → Carrier × X)
PointedSetPairIsPremonad = …
\end{spec}
%}}}

\subsection{Reader}
What is the simplest way to view an item in an arbitrary environment?
Just ignore the context, environment, and look at the item.

\begin{code}
ReaderIsPremonad : {ℓ : Level} → (E : Set ℓ) → IsPremonad ℓ (λ X → E → X)
ReaderIsPremonad {ℓ} E = record
  { isFunctor = ReaderIsFunctor E ; unit = λ x _ → x ; map-unit = λ _ → ≡-refl }
\end{code}
%}}}


\url{http://blog.cs-syd.eu/monads-by-example/}
\href{http://web.cecs.pdx.edu/~antoy/Courses/TPFLP/lectures/MONADS/Noel/research/monads.html}{monads via db}

\url{https://wiki.haskell.org/All_About_Monads}

\href{http://www.cs.ox.ac.uk/files/3404/PRG82.pdf}{Chapter 9, improving querues (via comprehension calculus)}

\href{http://link.springer.com/chapter/10.1007%2FBFb0026993}{A calculus for collections and aggregates}

{\bf THE papers!
\href{Comprehending Monads}{http://ncatlab.org/nlab/files/WadlerMonads.pdf}

\href{http://dl.acm.org/citation.cfm?doid=1291201.1291209}{Comprehensive comprehensions}

}


\href{http://www.cs.ox.ac.uk/jeremy.gibbons/publications/mr.pdf}{Just do It:
Simple Monadic Equational Reasoning}

\url{https://karczmarczuk.users.greyc.fr/matrs/Fuprog/Doc/CombiningMonads.pdf}

\href{http://citeseerx.ist.psu.edu/viewdoc/download?doi=10.1.1.46.6959&rep=rep1&type=pdf}{Solving Optimisation Problems
with Catamorphisms} ; 
\url{http://stackoverflow.com/questions/196294/what-is-a-catamorphism-and-can-it-be-implemented-in-c-sharp-3-0}

\href{http://db.inf.uni-tuebingen.de/staticfiles/publications/haskell2011.pdf}{Bringing Back Monad Comprehensions}

%{{{ IsMonad
\section{IsMonad}
Monad iff premonad with join
\begin{code}
record IsMonad (ℓ : Level) (M : Set ℓ → Set ℓ) : Set (suc ℓ) where
\end{code}
\begin{spec}
  field
   isPremonad : IsPremonad ℓ M

--  open IsPremonad isPremonad
--  open IsFunctor  isFunctor

  infixr 7 _⋄_
  field
  -- forward composition
   _⋄_     : ∀{a b c} → (a → M b) → (b → M c) → (a → M c) -- |≈ λ f g x → [ z ∣ y ← f x , z ← g y]|
   -- remincient of relation composition!! |x (f ⋄ g) z ⇔ ∃ y • x f y ∧ y g z|
   -- In the case |M = ℙ|, this is true ---power operator!--- : |(a ↔ b) ≅ (a → ℙ b)|
   -- hence |a → M b| can be construed as a collection of relations wrt to monad M! :-)
   unit    : ∀{a} → a → M a
   leftId  : ∀{a b} {f : a → M b} → unit ⋄ f    ≈ f
   rightId : ∀{a b} {f : a → M b} → f    ⋄ unit ≈ f
   assoc   : ∀{a b c d} {f : a → M b} {g : b → M c} {h : c → M d}
           → (f ⋄ g) ⋄ h ≈ f ⋄ (g ⋄ h)
           -- ie |[z ∣ y ← (f ⋄ g)(x) , z ← h y] ≈ [z ∣ y ← f x , z ← (g ⋄ h) y]|
           -- to do, expand inner diamonds in terms of comprehensions

  -leap = λ f x → ≡-begin
      f x
     ≡⟨ {!!} ⟩
       
      {!!}
    ≡∎


  --
  leap = λ {a b c d} {f : a → M b} {g : b → M c} {h : d → a} x → ≡-begin
      (f ⋄ g) (h x) -- |≈ [ z ∣ y ← f(h x) , z ← g y ]|
    ≡⟨ {!!} ⟩
      ((f ∘ h) ⋄ g) x
    ≡∎

  -- bind
  _▷_ : ∀{a b} → M a → (a → M b) → M b
  ma ▷ f = (id ⋄ f) ma -- |≈ [ z ∣ x ← ma , z ← f x ] |
  -- | λ x → (x ▷ f) ≈  (λ x → x) ⋄ f|

  meee : ∀ f h → (λ x → h x ▷ f) ≈ h ⋄ f
  meee f h x = {!!}

  ▷-leap = λ g h x → ≡-begin
      (id ⋄ g) (h x) -- |≈ [ z ∣ y ← f(h x) , z ← g y ]|
    ≡⟨ ≡-refl ⟩
      (h x) ▷ g
    ≡⟨ {!!} ⟩
      {!!} 
    ≡⟨ {!!} ⟩
      (h ⋄ g) x
    ≡∎


  map : ∀{a b} → (a → b) → (M a → M b)
  map {a} {b} f = id ⋄ (unit ∘ f)

  isFunctor : IsFunctor {ℓ} M
  isFunctor = record { map = map ; map-id = rightId ; map-∘ = λ{a b c f g} ma → ≡-begin
      (id ⋄ (unit ∘ f)) ( (id ⋄ (unit ∘ g)) ma  )
    ≡⟨ {!!} ⟩
      (id ⋄ (unit ∘ f ∘ g)) ma
    ≡∎ }

{-  join : ∀{a} → M(M a) → M a
  join {a} = id ⋄ id -- no other possibilities, really.

  join-map-map : ∀{a b}{f : a → b} → join ∘ map (map f) ≈ map f ∘ join
  join-map-map {a} {b} {f} = λ mma → ≡-begin
      (id ⋄ id) (map (map f) mma)
    ≡⟨ {!!} ⟩
      map f ((id ⋄ id) mma)
    ≡∎
   join-unit     : ∀{a} → join {a} ∘ unit ≈ id -- inverse
   join-map-unit : ∀{a} → join {a} ∘ map unit ≈ id
   join-map-join : ∀{a} → join {a} ∘ map join ≈ join ∘ join
-}
\end{spec}

%{{{ Comprehension notation for join
\subsection{Comprehension notation for join}
\begin{spec}
  [|←,←] : ∀{a b c} → (f : b → c) → (g : M a → M b) → (e : M (M a)) → M c
  [|←,←] = \{a b} f g e → join ([ [ f x ∣ x ← g z ] ∣ z ← e ])
  -- Sadly, Mixfix binders with multi-variable lambdas do not parse
  -- https://code.google.com/p/agda/issues/detail?id=394
  -- Hence, |f : b → M a → c| cannot be used, for now;
  -- ie the body cannot refer to z; but it technically can!
  infix -666 [|←,←]
  syntax [|←,←] (\ x → xexp) (\ z → zexp) e = [ xexp ∣ z ← e , x ← zexp ]

  join-unfolding : ∀{a b}{e : M (M a)}{f : a → b}
             → [ f x ∣ x ← join e ] ≡ [ f x ∣ z ← e , x ← z ]
  join-unfolding = \{a b e f} → ≡-sym(join-map-map e)
  -- In particular …
  join-as-[] : ∀{a}{e : M(M a)} → join e ≡ [ x ∣ z ← e , x ← z ]
  join-as-[] {a}{e} = ≡-begin
      join e
    ≡˘⟨ extensionality ⟩
      [ x ∣ x ← join e ]
    ≡⟨ join-unfolding ⟩
      [ x ∣ z ← e , x ← z ]
    ≡∎

  -- cf |{x ∣ x ∈ z ∈ {e}} = {x ∣ x ∈ e} = e|
  join-unit₁ : ∀{a}{e : M a} → [ x ∣ z ← unit e , x ← z ] ≡ e
  join-unit₁ = \{a e} → ≡-begin
      [ x ∣ z ← unit e , x ← z ]
    ≡⟨⟩ -- syntax defn
      join ([ [ x ∣ x ← z ] ∣ z ← unit e ])
    ≡⟨ ≡-cong join one-point-rule ⟩
      join ([ [ x ∣ x ← e ] ])
    ≡⟨ ≡-cong join (≡-cong [] extensionality) ⟩
      join ([ e ])
    ≡⟨ join-unit e ⟩
      e
    ≡∎

-- More general, but inexpressible as such: [ h x y | x ← map f u , y ← map g v ]  ≡ [ h (f x ) (g y) | x ← u , y ← v ]
-- See remark above by comprehension syntax declaration.
  trading′ : ∀{a b c d} {u : M(M a)} {v : M b} {g : b → c} {h : c → d}
    → [ h x ∣ z ← u , x ← map g v ] ≡ [ h (g x) ∣ z ← u , x ← v ]
  trading′ =  \{a b c d u v g h} → ≡-begin
      [ h x ∣ z ← u , x ← map g v ]
    ≡⟨⟩ -- syntax defn
      join ([ [ h x ∣ x ← map g v ] ∣ z ← u ])
    ≡⟨ ≡-cong join ([]-≡-cong₁ trading) ⟩
      join ([ [ h (g x) ∣ x ← v ] ∣ z ← u ])
    ≡⟨⟩ -- syntax defn
      [ h (g x) ∣ z ← u , x ← v ]
    ≡∎ 
\end{spec}

The more general
| ∀{a b c d} {u : M(M a)} {f : M a → M b} {g : b → c} {h : c → d}
  → [ h x ∣ z ← u , x ← map g (f z) ] ≡ [ h (g x) ∣ z ← u , x ← f z ] |
needs(?) |_≡_| to be extensional, and it is not.

\begin{spec}
-- Better name? `map-elim'
  range-shift : ∀{a b c} {n : M (M a)} {g : M a → M b} {f : b → c}
    → [ f x ∣ m ← map g n , x ← m ] ≡ [ f x ∣ m ← n , x ← g m ]
  range-shift = \{a b c n g f} → ≡-begin
      [ f x ∣ m ← map g n , x ← m ]
    ≡⟨ ≡-cong join (map-∘ n) ⟩
      [ f x ∣ m ← n , x ← g m ]
    ≡∎

-- cf |{x ∣ x ∈ z ∈ {e}} = {x ∣ x ∈ e} = e|
  join-unit₂ : ∀{a}{e : M (M a)} → [ x ∣ z ← e , x ← unit z ] ≡ e
  join-unit₂ = \{a e} → ≡-begin
       [ x ∣ z ← e , x ← unit z ]
     ≡˘⟨ range-shift ⟩
       [ x ∣ z ← map unit e , x ← z ]
     ≡⟨⟩ -- syntax defn
       [ x ∣ z ← [ unit x ∣ x ← e ] , x ← z ]
     ≡˘⟨ join-as-[] ⟩
     join [ unit x ∣ x ← e ]
     ≡⟨ ≡-cong join ≡-refl ⟩ -- syntax defn
     (join ∘ map unit) e
     ≡⟨ join-map-unit e ⟩
     e
     ≡∎
  -- We need(?) both join-unit₁ and join-unit₂ since
  -- we are not guarentted |[f x y | x ← u , y ← v] ≡ [f x y | y ← v , x ← u]|
  -- ie not guarentted: |[ [ f x y ∣ y ← v ] ∣ x ← u ] ≡ [ [ f x y ∣ y ← v ] ∣ x ← u ]|
  -- When this does hold, we have a `commutative monad'.

-- Last joint law,   (join-map-join : ∀{a} → join {a} ∘ map join ≈ join ∘ join)
--- Cf |{x ∣ x ∈ z ∈ {⋃Z ∣ Z ∈ E} } = {x ∣ x ∈ z ∈ ⋃E }|
--- where |E : ℙℙℙ S|, ie |E| is a family of families.
  jjj = \{a e} → ≡-begin
      [ x ∣ z ← map join e , x ← z ]
    ≡˘⟨ join-as-[] ⟩
      (join {a} ∘ map join) e
    ≡⟨ join-map-join e ⟩
      join(join e )
    ≡⟨ join-as-[] ⟩
      [ x ∣ z ← join e , x ← z ]
    ≡∎
\end{spec}
%}}}

%{{{ Maybe
\subsection{Maybe}
\begin{spec}
MaybeIsMonad : {ℓ : Level} → IsMonad {ℓ} Maybe
MaybeIsMonad {ℓ} = record
  { isPremonad = MaybeIsPremonad
   ; join = Maybe⟨ Nothing , id ⟩
   ; join-map-map = join-map-map
    ; join-unit = \ x → ≡-refl
    ; join-map-unit = \ x → {!Maybe-≡-cong⟨ ? , ? ⟩!}
    ; join-map-join = {!\{a} → Maybe-≡-cong⟨ ? , ? ⟩ !}
    }
    where
    open IsFunctor MaybeIsFunctor
    join-map-map : ∀{a b}{f : a → b} → Maybe⟨ Nothing , id ⟩ ∘ map (map f) ≈ map f ∘ Maybe⟨ Nothing , id ⟩
    join-map-map Nothing = ≡-refl
    join-map-map (Just x) = ≡-refl
\end{spec}
%}}}

%{{{ The Writer Monad, or pairing with a monoid induces a monad
If a element is in two states at the same time, what does it mean
to combine those states? Such a combination, that satisfies the monad
laws, follows if the collection of states is a monoid.
--- associativity is used for the |join-map-join| proof,
and the monoid idenity laws are used for the |join-unit| laws.

\begin{spec}
record ≡-Monoid ℓ : Set (suc ℓ) where
  infixl 7 _⊕_
  field
    Carrier  : Set ℓ
    _⊕_      : Carrier → Carrier → Carrier
    ε        : Carrier
    isMonoid : IsMonoid _≡_ _⊕_ ε

  open IsMonoid isMonoid public

MonoidPairIsMonad : ∀{ℓ} → (M : ≡-Monoid ℓ) → let open ≡-Monoid M in
  IsMonad ℓ (λ X → Carrier × X)
MonoidPairIsMonad {ℓ} M = let open ≡-Monoid M in record
  { isPremonad = PointedSetPairIsPremonad Carrier ε
  ; join = λ s,t,x → (proj₁ s,t,x) ⊕ (proj₂₁ s,t,x) , (proj₂₂ s,t,x)
  ; join-map-map = λ{a b f} s,t,x → ≡-refl
  ; join-unit = λ s,x → ≡-cong (λ t → (t , proj₂ s,x)) ((proj₁ identity) (proj₁ s,x))
  ; join-map-unit = λ s,x → ≡-cong (λ t → (t , proj₂ s,x)) ((proj₂ identity) (proj₁ s,x))
  ; join-map-join = λ s,t,u,x → ≡-cong (λ v → (v ,  proj₂₂₂ s,t,u,x))
    (≡-sym(assoc (proj₁ s,t,u,x) (proj₂₁ s,t,u,x) (proj₂₂₁ s,t,u,x)))
  }
\end{spec}

The Haskell libraries refer to this in a curried form as |Control.Monad.Writer s x|,
with the idea that output |x| is carried along with an annotation or ``log'' of type
|s|, which |s| is a monoid.

%}}}


%{{{ Reader
\subsection{Reader}
begin{code}

end{code}
%}}}

%}}}

%{{{ IsMonadZero
\section{IsMonadZero}
\begin{code}
record IsMonadZero {ℓ : Level} (M : Set ℓ → Set ℓ) : Set (suc ℓ) where
  field
   isMonad : IsMonad ℓ M

  open IsMonad isMonad
\end{code}

there is an additonal operator
|mzero : ∀{a} → M a| such that |join mzero = mzero|, ie
|[exp ∣ x ← mzero] = mzero|
-- cf |{exp ∣ x ∈ ∅} = ∅|.

In the presence of |mzero|, comprehensions include predicates!
\begin{spec}
[ exp ∣ b ] = if b then return exp else mzero
\end{spec}
Then, for example, |[e] ≈ [e ∣ true]|! Awesome.

What should |[e ∣ false]| be? It should be |mzero|, so the set
comprehension for it would be |[]|. Neato :-)

In summary,
\begin{spec}
[] ≈ mzero
[e ∣ x ← []] ≈ []
[e ∣ true] ≈ [e]
[e ∣ false] ≈ []
\end{spec}


%}}}


%{{{ IsMonadPlus
\section{IsMonadPlus}
\begin{code}
record IsMonadPlus {ℓ : Level} (M : Set ℓ → Set ℓ) : Set (suc ℓ) where
  field
   isMonad : IsMonad ℓ M

  open IsMonad isMonad
\end{code}

there is an additonal operator
|_⊎_: ∀{a} → M a → M a → M a|
such that |join (d ⊎ e) = join d ⊎ join e|, ie
|[exp ∣ x ← d ⊎ e, q] = [exp ∣ x ← d, q] ⊎ [exp ∣ x ← e, q]|
-- cf |{f x ∣ x ∈ A ∪ B} = {f x ∣ x ∈ A} ∪ {f x ∣ x ∈ B}|

%}}}

%{{{ IsRingad
\section{IsRingad}
\begin{code}
record IsRingad {ℓ : Level} (M : Set ℓ → Set ℓ) : Set (suc ℓ) where
  field
   isMonadZero : IsMonadZero M
   isMonadPlus : IsMonadPlus M

  open IsMonadZero isMonadZero public
  open IsMonadPlus isMonadPlus public hiding (isMonad)
\end{code}

a monad that has both a zero and a plus.
\\ Examples:
\begin{itemize}
\item sets:
 direct image, singleton, family union, empty set, binary union
\item lists: fmap, wrap, fmap concat, empty list, concat
\item trees: fmap, leaf, ?, empty tree, ?
\end{itemize}

Note that if the union of a ringad is
\begin{itemize}
\item associative, then it behaves like list.
\item associative and commutative, then it behaves like bag.
\item associative, commutative, and idempotent, then it
behaves like set.
\end{itemize}
---cf Richard Bird's `Boom Hierarchy'.

\subsection{Algebras}
An algebra for a monad |M| is just a pair
|(A, k : F A → A)| with |k ∘ return ≈ id| and
|k ∘ join ≈ k ∘ map k|.
%% ; ie
%% |α [ e ] ≈ e| and
%% |α [x ∣ z ← e, x ← z] ≈ α [α x ∣ x ← e]|

%% A homomorphism of two such algebras |α, β|
%% is a map |h| on the carriers with |h ∘ α ≈ β ∘ F h|.


\href{http://ncatlab.org/nlab/show/algebra+for+an+endofunctor}%
{Relationship between functor algebras and monad algebras.}


In particular, |join| is itself a monad algebra with carrier
being |M a|; since it is typed |∀{a} → M(M a) → M a|.
(( Check  that |join| is just the fold over mzero and |⊎| ; awesome ))

Excercise: if M is a ringad, then
|∀ k algebra • ∃ ⊕ • k(m ⊎ n) ≈ k m ⊕ k n|.
Then |k| is determined by |⊕| and is commonly called
\emph{the aggreate/fold/reduction of |⊕|. }
::
Moreover, such |⊕| inherits the properties of |⊎|,
such as associtivity, commutativitiy, and idempodentcey.
Moreover, |0 := ⊕/mzero| is necessairly the unit of |⊕|.
::
To do in Agda ;)

Let's write |⊕/m| to denote the aggregation of |m| wrt |⊕|.
Then we find,  since |⊕/| is a monad algebra,
\begin{itemize}
\item |⊕/[e] ≈ e|
\item |⊕/[exp ∣ gs, hs] ≈ ⊕/[ ⊕/[exp ∣ hs] ∣ gs]|
\item |⊕/[exp ∣ b] ≈ if b then exp else 0|
\end{itemize}

%}}}


In dependent type theory, the choice of monads as endofunctors is unnatural.
See the introductory \href{http://cs.ioc.ee/~james/papers/AssistedMonads2.pdf}%
{Relative monads formalised}.

\part{nonsense}%Algebra}

{\bf Free algebra}
\begin{itemize}
\item
Given a set S, construe its elements as varaibles.
Then a free algebra generated by S can be thought of as
expressions over the language of that algebra with varaible
symbols from S.

More concretely,
let's consider F-algebras, for some functor F.
Then we may define,
\begin{code}
module _ {ℓ : Level} {F : Set ℓ → Set ℓ}
  (isFunctor : IsFunctor {ℓ} F) where

  -- an F-algebra is a set X with a map from FX to X.
  data Free {ℓ : Level} (S : Set ℓ) : Set (suc ℓ) where
    Var : S → Free S
    -- should be inital F-algebra???
    -- there should be a constructor for each operator in the language.
    -- eg groups have signature (Carrier, () → Carrier, Carrier → Carrier, Carrier → Carrier → Carrier)
    -- and so such a Free would have three opeartors, say, |nop , uop_, _bop_|.

  join : ∀{ℓ}{S : Set ℓ} → Free( Free S) → Free S
  join (Var f) = f

  -- now Var and join make Free into a monad
  -- so far this looks like the identity monad, but named differently...
\end{code}

\item it is the algebra A such that there's some
|i : S → A| and for any |f : S → A′|, there is a homomorphism
|f′ : A ⟶  A′| with |f ≈ i ⨾ f′|.

The definition can be thought of as a method of constructing homos:
|f′| can be thought of as the algebra-extension of
the set-map |f|. That is, to define a homomorphism from a free algebra,
it suffices to define a set-map from the underlying set
---then we are guanrteed an extension.

Moreover, such a FREE operator, over a fixed signature, is
actually a monad!

\begin{spec}
∀ a. p(a) :≡ (∃ x ∶ S → a • true)

∀ a,b ∣ p(a) ∧ p(b) •  a ≤ b :≡ ∃ z ∶ a ⟶ b • y ≈ x ⨾ z
where x : S → a , y : S → b


If ∃ x : S → a then
  a ≤ a
≡ ∃ z • x ≈ x ⨾ z
⇐ x ≈ x ⨾ id
⇐ true


  a ≤ b ≤ c
≡ ∃ i : a → b , j ∶ b → c
  • y ≈ x ⨾ i ∧ z ≈ y ⨾ j
  ⇒ z ≈ x ⨾ i ⨾ j
⇒ ∃ k : a → c • z ≈ x ⨾ k
≡ a ≤ c

Hence we have a preorder. --and an order if we consider the induced equivalence.
Now,

      A is free algebra for S
    ≡ ∃ x ∶ s → a • ∀ b • ∀ y ∶ s → b • ∃ z ∶ a ⟶ b • y ≈ x ⨾ z  
(*) ≡ ∃ x ∶ s → a • ∀ b • ∀ y ∶ s → b • a ≤ b
    ~ p(a) ∧  ∀ b • p(b) ⇒ a ≤ b

:: a is free for s iff
p(a) ∧ ∀ b ∣ p(b) • a ≤ b
i.e.; a is the `least' algebra (satisfying p.)

\end{spec}

\end{itemize}

\part{Applications}

\href{http://wisnesky.net/wir11.pdf}{Collection Processing with Constraints, Monads, and Folds}

\href{http://research.microsoft.com/en-us/events/dcp2014/cheney.pdf}{Language-integrated query using comprehension syntax:
state of the art, open problems, and work in progress}

\href{http://www.inf.uni-konstanz.de/dbis/publications/download/monad-comprehensions.pdf}{Monad Comprehensions:
A Versatile Representation for Queries}

\href{http://ftp.cse.buffalo.edu/users/azhang/disc/disc01/cd1/out/papers/tods/p457-fegaras.pdf}{Optimizing Object Queries Using an
Effective Calculus}

\url{http://www.haskellforall.com/2012/08/the-category-design-pattern.html}

Motivating Kleisli:\url{https://www.fpcomplete.com/user/Lkey/kleisli}

\href{http://debasishg.blogspot.com/2010/11/domain-modeling-in-haskell-applicative.html}{Domain Modeling in Haskell - Applicative Functors for Expressive Business Rules}

The notion of a catamorphism is sufficient to embrace the functionality of
database query languages, such as SQL. Monad comprehensions express these
mappings in a style similar, but more expressive, than that of relational caculus.

Since bags constitute a monad with zero, we can state the usual SQL query
|select r from r,s where p| as |[ x ∣ x ← r , y ← s, p]| (wrt bag monad).


\section{Further reading}
\href{http://www.cs.rit.edu/~swm/cs561/All_About_Monads.pdf}{All About Monads}
provides an introductory approach and a \emph{catalog} of standard monads,
along with their motivations.

\end{document}

% Local Variables:
% folded-file: t
% eval: (fold-set-marks "%{{{ " "%}}}")
% eval: (fold-whole-buffer)
% fold-internal-margins: 0
% end:
