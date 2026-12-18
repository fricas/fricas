#include "fricas"

-- Element access of Matrix from Aldor, and FriCAS packages with
-- a Matrix parameter instantiated from Aldor.

MatrixAccess : with {

    get : (Matrix Integer, Integer, Integer) -> Integer;

    get2 : (Matrix Integer, Integer, Integer) -> Integer;

    put : (Matrix Integer, Integer, Integer, Integer) -> Matrix Integer;

    trace2 : Matrix Integer -> Integer;

    rankAug : (Matrix Fraction Integer, Vector Fraction Integer) ->
                  NonNegativeInteger;

} == add {

    import from Integer, Matrix Integer;

    get(m : Matrix Integer, i : Integer, j : Integer) : Integer == m(i, j);

    get2(m : Matrix Integer, i : Integer, j : Integer) : Integer ==
        qelt(m, i, j);

    put(m : Matrix Integer, i : Integer, j : Integer, v : Integer) :
        Matrix Integer == {
            m(i, j) := v;
            m
    }

    trace2(m : Matrix Integer) : Integer == m(1, 1) + m(2, 2);

    rankAug(m : Matrix Fraction Integer, v : Vector Fraction Integer) :
        NonNegativeInteger == {
            Q ==> Fraction Integer;
            rank(m, v)$LinearSystemMatrixPackage(Q, Vector Q, Vector Q,
                                                 Matrix Q);
    }

}
