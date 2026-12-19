#include "fricas"

MapCategory : Category == with {

    f : Integer -> Integer;

    g : Integer -> Integer;

    default {
        g(n : Integer) : Integer == f(n) + 1;
    }

}

BoxCategory(R : Ring) : Category == CoercibleTo OutputForm with {

    box : R -> %;

    unbox : % -> R;

    twice : % -> %;

    default {
        twice(x : %) : % == {
            import from R;
            box(unbox(x) + unbox(x));
        }
    }

}

SquareMap : MapCategory == add {

    f(n : Integer) : Integer == n*n;

}

RingBox(R : Ring) : BoxCategory(R) == add {

    Rep == R;

    import from Rep;

    box(r : R) : % == per r;

    unbox(x : %) : R == rep x;

    coerce(x : %) : OutputForm == coerce(rep(x));

}
