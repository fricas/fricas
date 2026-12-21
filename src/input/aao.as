#include "fricas"

AaoPkg : with {

    acube : Integer -> Integer;

} == add {

    acube(n : Integer) : Integer == n*n*n;

}
