#include "fricas"

-- The domains come before the category of their arguments.

LatePair(A : LateCat, B : LateCat) : LateCat with {

    lpair : Integer -> %;

} == add {

    Rep == Integer;

    import from Integer;

    lpair(n : Integer) : % == per n;

    lval(x : %) : Integer == rep x;

    (a : %) = (b : %) : Boolean == rep a = rep b;

    coerce(x : %) : OutputForm == coerce(rep(x));

}

LateInt : LateCat with {

    lint : Integer -> %;

} == add {

    Rep == Integer;

    import from Integer;

    lint(n : Integer) : % == per n;

    lval(x : %) : Integer == rep x;

    (a : %) = (b : %) : Boolean == rep a = rep b;

    coerce(x : %) : OutputForm == coerce(rep(x));

}

LateCat : Category == SetCategory with {

    lval : % -> Integer;

}
