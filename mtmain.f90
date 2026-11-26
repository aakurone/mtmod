program mtmain
  use mtdefs,only : rk
  use mtmod
  implicit none
  
  integer :: seed=98723,i
  real(rk) :: x,g

  call sgrnd(seed)
  x=grnd()
  g=gaussrnd()
  i=igrnd(0,100)
  
  print *,x,g,i
  
end program mtmain
