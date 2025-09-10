module numeros_primos
  implicit none
  private

  public :: primos
contains
subroutine primos(limite)
    implicit none
    integer, intent(in) :: limite
    logical, allocatable :: es_primo(:)
    integer :: i, j
    
    allocate(es_primo(limite))
    es_primo = .true.
    
    if (limite >= 1) es_primo(1) = .false.
    
    do i = 2, int(sqrt(real(limite)))
      if (es_primo(i)) then
        do j = i*i, limite, i
          es_primo(j) = .false.
        end do
      end if
    end do
    
    print *, "Números primos hasta ", limite, ":"
    do i = 2, limite
      if (es_primo(i)) then
        print *, i
      end if
    end do
    
    deallocate(es_primo)
  end subroutine primos
end module numeros_primos
