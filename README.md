# mtmod

*MTMOD*

Fortran module(s) for Mersenne twister random number generators (RNGs). Originally from [http://www.math.sci.hiroshima-u.ac.jp/m-mat/MT/VERSIONS/FORTRAN/fortran.html](http://www.math.sci.hiroshima-u.ac.jp/m-mat/MT/VERSIONS/FORTRAN/fortran.html).

Note that now function `grnd()` in module `mtmod` (in file mtfortf90.f90) *never* returns excatly 1.0, ie., it returns a uniformly distributed random number in the *half-open* interval [0,1).

| File                    | Content                                                     |
| ----------------------- | ----------------------------------------------------------- |
| mtfort90.f90            | RNG module itself                                           |
| mtmod_test.f90          | Main program to print uniform, Gaussian and integer RNs     |
| mtmod_hist.f90          | Main program to generate a histogram of integer RNs         |
| mtmod_exp.f90           | A simple main program to calculate distribution of exp(rn)  |
| original                | The original package from the web page above                |
| 64bit                   | Version for 64 bit, haven't properly tested it yet          |


Compilation example: 
```
gfortran -O2 mtfort90.f90 mtmod_hist.f90
```
