program test_ad_cli
    real function square(x)
        real :: x
        square = x*x
    end function square

    real :: result
    result = square(2.0)
    print *, 'square(2.0) =', result
end program test_ad_cli
