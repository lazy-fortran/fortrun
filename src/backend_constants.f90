module backend_constants
    implicit none
    public

    ! Backend type constants
    integer, parameter :: BACKEND_FORTRAN = 1
    integer, parameter :: BACKEND_MLIR = 2

end module backend_constants
