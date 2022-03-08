# mtmod

*MTMOD*

Fortran module(s) for Mersenne twister random number generators. Originally from [http://www.math.sci.hiroshima-u.ac.jp/m-mat/MT/VERSIONS/FORTRAN/fortran.html](http://www.math.sci.hiroshima-u.ac.jp/m-mat/MT/VERSIONS/FORTRAN/fortran.html).

Note that now function `grnd()` in module `mtmod` (in file mtfortf90.f90) *never* returns excatly 1.0, ie., it returns a uniformly distributed random number in the *half-open* interval [0,1).]
