program test_format
    integer :: n
    real :: x
    character(len=20) :: name
    
    n = 42
    x = 3.14159
    name = "Test"
    
    write(*,'(I5,F10.2,A20)') n, x, name
end program test_format