#include "fricas"
#library SplitCatLib "lcat.ao"

import from SplitCatLib;

SplitInt : SplitCat == add {

    Rep == Integer;

    import from Integer;

    sval(x : %) : Integer == rep x;

    (a : %) = (b : %) : Boolean == rep a = rep b;

    coerce(x : %) : OutputForm == coerce(rep(x));

}

SplitPair(A : SplitCat, B : SplitCat) : SplitCat with {

    spair : Integer -> %;

} == add {

    Rep == Integer;

    import from Integer;

    spair(n : Integer) : % == per n;

    sval(x : %) : Integer == rep x;

    (a : %) = (b : %) : Boolean == rep a = rep b;

    coerce(x : %) : OutputForm == coerce(rep(x));

}
