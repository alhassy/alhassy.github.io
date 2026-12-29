/////////////////////////
// Musa Al-hassy       //
// Winter 2018         //
// McMaster University //
/////////////////////////

/*
* This header is for an embedded domain specific language: 
* Dijkstra's Guarded Command Language, (GCL).
*
* In doubt, run
*
*                  gcc -E myfile.c 
*
* and look at the offending line to find out what's wrong!
*
* See here for a quick and accessible introduction to the C preprocessor:
* http://www.cprogramming.com/tutorial/cpreprocessor.html
*
* Example usage: This little program sorts 3 integers.
*
          int a = 6, b = 4, c = 2;
          printf("a,b,c = %d, %d, %d\n", a, b,c);
          DO
            guard b < a has swap(a, b);
            guard c < b has swap(b, c);
          OD
          printf("Sorting by looping yields a,b,c = %d, %d,%d\n", a,b,c);           
*
* For a *nondeterministic* implementation of IF-FI and DO-OD,
* see https://alhassy.com/GCL-nondeterministic.h
* Needless to say, using both headers at the same time will not work.
*
* The final section of this file are some helpful Frama-C axiomatics and
* implementations, including a `pow` function, an array `sum` & `min`, and a generic `swap`.
*/

#include <stdlib.h>  // to use exit(n)
#include <stdbool.h> 

////////////////////////////////////////////////////////////////////////////////
///SKIP is the identity of sequencing///////////////////////////////////////////

#define SKIP ;

////////////////////////////////////////////////////////////////////////////////
///ABORT is the zero of sequencing//////////////////////////////////////////////

#define ABORT exit(EXIT_FAILURE);

////////////////////////////////////////////////////////////////////////////////
///IF..FI///////////////////////////////////////////////////////////////////////

/* With the following sequential implementation of guarded choice,
 * 
 *    IF c₁ → S₁ ❙ ⋯ ❙ cₙ → Sₙ Fi
 *  ≈ if(false) SKIP   else if(c₁){ S₁; }  ⋯ else if(cₙ){ Sₙ; }   else ABORT
 *  ≈ IF guard c₁  has S₁ ⋯ guard cₙ  has Sₙ  FI
 *
 * A syntactic definition is not too difficult to find.
 */

#define BEGIN_BLOCK  {
#define END_BLOCK    }
#define TERMINATOR   ;

// "guard C has S"  ↦  " } else if (B) {S "
#define guard TERMINATOR END_BLOCK else if (
#define has  ) BEGIN_BLOCK

#define IF if (false) BEGIN_BLOCK
#define FI TERMINATOR END_BLOCK else ABORT
// Terminate the most-recent clause and end its {..} block, then end the IF.

/*
 * Notice that ending the IF means we insert an abortion if none of the guards
 * are true, as is the specification of the guarded choice.
 *
 * Also notice that in the concrete GCL syntax we do not require any 
 * trailing/terminating semicolons at the end of statements, thereby treating
 * semicolon as a sequencing operation.
 */

////////////////////////////////////////////////////////////////////////////////
///DO..OD///////////////////////////////////////////////////////////////////////

/* Since guarded iteration can be defined using guarded choice,
 * 
 *    DO c₁ → S₁ ❙ ⋯ ❙ cₙ → Sₙ OD
 *  ≈ DO c₁ ∨ ⋯ ∨ cₙ ⟶ IF c₁ → S₁ ❙ ⋯ ❙ cₙ → Sₙ FI OD
 *
 *  ( This is not true for our syntax! )
 *
 *  A syntactic definition is not too difficult to find,
 *
 *    DO guard c₁  has S₁ ⋯ guard cₙ  has Sₙ DO
 *  ≈ while(true){ if(false) SKIP else if(c₁){ S₁; }  ⋯ else if(cₙ){ Sₙ; }   else break; } 
 * 
 */

#define DO while(true) BEGIN_BLOCK IF
#define OD TERMINATOR END_BLOCK else break; END_BLOCK
// Close-off the previous guard, end the IF by exiting the loop, then end the loop body.

//////////////////////////////////////////////////////////////////////////////
///swap///////////////////////////////////////////////////////////////////////

// type agnostic swap operation
#define swap(x, y) { typeof(x) temp = x; x = y; y = temp; }

////////////////////////////////////////////////////////////////////////////////
///becomes of length 2//////////////////////////////////////////////////////////

/*
 * The expression `x , y ≔ E, F` is executed by evaluating E and F simultaneously, 
 * then assigning their values to x and y, respectively.
 *
 * Example: swap(x, y) ≈ becomes(x,y , y,x)
 *
 * This construct assumes that E and F do not have state-altering effects, otherwise
 * order matters and it is no longer concurrent assignment.
 */

#define becomes(x, y , exp1, exp2) \
  { typeof(x) temp1 = exp1; typeof(y) temp2 = exp2; x = temp1; y = temp2; }

////////////////////////////////////////////////////////////////////////////////
///Display Combinators//////////////////////////////////////////////////////////

/*
 * When playing around with code, it is occasionally pleasant to look at an
 * expression E and its value, call it v, in the shape "E = v".
 * If E is an expression of a primitive C-numeric type, which includes chars, 
 * then we accomplish this with: show(E);
 *
 * E.g., show(x + y)  ↦  printf("Showing: %s = %d\n", "x + y", x + y)
 *
 * Alternatively, we may want to quickly see the effects of some operation `op`.
 * This is accomplished by: showEffect(op);
 *
 * E.g.,  use:  int x = 5, y = 6; showEffect( becomes(x,y, y,x) , x, y);
 * instead of:  
                int x = 5, y = 6;
                printf("Pre: x,y = %d,%d\n", x, y);
                becomes(x,y , y,x);
                printf("Post: x,y = %d,%d\n", x, y);  
 *
 * See http://stackoverflow.com/questions/479207/function-overloading-in-c
 * for mimicking overloading using compile-time operator `_Generic`.
 */

// Gets Format Specifier for printf
#define gfs(x) _Generic(x, int:'d', char*: 's', double: 'f', float: 'f')

// For ease of quick printing: ints, strings, and doubles/floats only; otherwise complier error.
#define show(x)                                                          \
  { char msg[18] = "Showing: %s = %?\n";				 \
    msg[15] = _Generic(x, int:'d', char*: 's', double: 'f', float: 'f'); \
    printf(msg, #x, x);                                                  \
  }

#define RunShow(op) op ; printf("Executed operation: %s\n", #op);

// Display the effect of nullary `op` with respect to variables `x, y`.
#define showEffect(op, x, y) \
  { char pre[20]  = "Pre: %s,%s = %?,%?\n"; pre[14] = gfs(x) ; pre[17] = gfs(y) ;    \
    char post[21] = "Post: %s,%s = %?,%?\n"; post[15] = gfs(x) ; post[18] = gfs(y) ; \
    printf(pre, #x, #y, x, y);						             \
    op ; printf("Executed operation: %s\n", #op);                                    \
    printf(post, #x, #y, x, y);						             \
  }

// Display the effect of nullary `op` with respect to variables `x` only.
#define showEffect1(op, x) \
  { char pre[15]  = "Pre: %s = %?\n"; pre[11] = gfs(x) ;   \
    char post[16] = "Post: %s = %?\n"; post[12] = gfs(x) ; \
    printf(pre, #x, x);					   \
    op ; printf("Executed operation: %s\n", #op);          \
    printf(post, #x, x);				   \
  }

// Display the effect of nullary `op` with respect to variables `x` only.
#define showEffect0(op, _type)	  			                \
  { char msg[35]  = "Executed operation %s yielding %?\n";              \
    _type _temp = op; msg[32] = gfs(_temp) ;				\
    printf(msg, #op, _temp);						\
  }

////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////

/*@ axiomatic Sum {
  @   // sum(t,i,j) denotes t[i]+...+t[j-1]
  @   logic integer sum{L}(int *t, integer i, integer j)
  @        reads i,j,t, t[..] ;
  @
  @   axiom sumEmptyRange{L} :
  @     \forall int *t, integer i, j; i >= j ==> sum(t,i,j) == 0;
  @
  @   axiom sumSplitOffTerm{L} :
  @     \forall int *t, integer i, j; i <= j ==>
  @       sum(t,i,j+1) == sum(t,i,j) + t[j];
  @
  @   axiom sumMonotonicity{L} :
  @     \forall int *t, integer a, b,c; a <= b <= c ==>
  @       sum(t, a, b) <= sum(t, a, c);
  @ }
  @*/

#define minOp(x,y) (x <= y ? x : y)
/*@ axiomatic Min {
  @   // min(t,i,j) denotes `t[i] ↓ ⋯ ↓ t[j-1]`
  @   logic integer min{L}(int *t, integer i, integer j)
  @        reads i,j,t, t[..] ;
  @
  @   axiom minEmptyRange{L} :
  @     \forall int *t, integer i, j; i >= j ==> min(t,i,j) == INT_MAX; // Essentially `+∞`.
  @
  @   axiom minSplitOffTerm{L} :
  @     \forall int *t, integer i, j; i <= j ==>
  @       min(t,i,j+1) == minOp( min(t,i,j) , t[j] );
  @
  @   axiom minAntitonicity{L} :
  @     \forall int *t, integer a, b,c; a <= b <= c ==>
  @       min(t, a, b) >= min(t, a, c);
  @ }
  @*/

/*@ axiomatic Power {
  @   logic integer pow{L}(integer i, integer j)
  @        reads i,j ;
  @   axiom powEmptyRange{L} :
  @     \forall integer i, j; 0 >= j ==> pow(i,j) == 1;
  @   axiom powSplitOffTerm{L} :
  @     \forall integer i, j; 0 <= j ==>
  @       pow(i,j+1) == pow(i,j) * i;
  @   axiom powStrictMonotonicity{L} :
  @     \forall integer i, j, k; 0 <= j < k ==>
  @       pow(i,j) < pow(i,k);
  @   axiom powHomomorphism{L} :
  @     \forall integer i, j, k; 0 <= j && 0 <= k ==>
  @       pow(i,j+k) == pow(i,j) * pow(i,k);
  @ }
  @*/

/* Strict monotonicity is necessary for variant conditions. 
 * Using non-strict monotonicity leaves the possibility
 * that /pos/ is stationary, like a constant function, and so variants involving it
 * are not necessary decreasing!
 **/

/*@ requires 0 <= j && INT_MIN <= pow(i,j) <= INT_MAX;
  @ assigns \nothing;
  @ ensures \result == pow(i, j);
 */
int pow(int i, int j)
{
  int power = 1;
  /*@ loop assigns power, x;
    @ loop invariant 0 <= x <= j;
    @ loop invariant power * pow(i, j-x) == pow(i, j);
    @ loop invariant power == pow(i, x);
    @ loop invariant x != j ==> INT_MIN <= power * i <= INT_MAX;
    @ loop variant j - x;
  */
  for(int x = 0; x != j; x++)
    power *= i;
  
  return power;
}

// Type agnostic array printing
#define PrintArray(A, N)            \
  { printf(#A " : ");		    \
    for (int i = 0; i < N; i++)     \
      printf("%d ", A[i]);          \
                                    \
    printf("\n");                   \ 
  }

////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////

/* Below are short commands for executing C programs or checking their Frama-C specifications.
 *
 * Shell command to execute file: NAME=yourFileNameHere ; gcc $NAME.c -o $NAME.exe ; ./$NAME.exe
 * 
 * Checking specifications: NAME=yourFileNameHere ; frama-c-gui -wp $NAME.c
 */
