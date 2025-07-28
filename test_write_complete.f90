program test_write_complete
    integer :: i, j
    real :: x
    i = 42
    j = 100
    x = 3.14
    
    ! Test list-directed output
    write(*,*) 'Hello, world!'
    write(*,*) 'i =', i, 'j =', j
    write(*,*) 'x =', x
    
    ! Test formatted output
    write(*,'(A,I3,A,I3)') 'Values: ', i, ' and ', j
    write(*,'(A,F6.2)') 'Real value: ', x
end program test_write_complete