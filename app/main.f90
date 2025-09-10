program main
  use numeros_primos, only: primos
  implicit none
  integer limite
  
  print*, "Ingresa el limite de numeros primos"
  read(*,*) limite
  
  call primos(limite)
end program main
