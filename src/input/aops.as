#include "fricas"

-- Exports given by 'with { ... }' only.

AOpsPkg : with {

    asq : Integer -> Integer;

} == add {

    asq(n : Integer) : Integer == n*n;

}

AOpsDom : SetCategory with {

    adom : Integer -> %;

    aval : % -> Integer;

} == add {

    Rep == Integer;

    import from Integer;

    adom(n : Integer) : % == per n;

    aval(x : %) : Integer == rep x;

    (a : %) = (b : %) : Boolean == rep a = rep b;

    coerce(x : %) : OutputForm == coerce(rep(x));

}

AOpsPar(R : Ring) : with {

    atwice : R -> R;

    if R has Field then ahalf : R -> R;

} == add {

    atwice(r : R) : R == r + r;

    if R has Field then ahalf(r : R) : R == r / (1 + 1);

}
