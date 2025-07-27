module pipeline_orchestrator
    use backend_constants
    implicit none
    private

    ! Export public procedures
    public :: select_backend_from_options
    public :: is_backend_supported

    ! Pipeline options type
    type, public :: pipeline_options_t
        logical :: compile_mode = .false.
        logical :: json_output = .false.
        logical :: run_mode = .false.
        integer :: backend = BACKEND_FORTRAN
    end type pipeline_options_t

contains

    function select_backend_from_options(options) result(backend)
        type(pipeline_options_t), intent(in) :: options
        integer :: backend

        if (options%compile_mode) then
            backend = BACKEND_MLIR
        else
            backend = BACKEND_FORTRAN
        end if
    end function select_backend_from_options

    function is_backend_supported(backend) result(supported)
        integer, intent(in) :: backend
        logical :: supported

        select case (backend)
        case (BACKEND_FORTRAN, BACKEND_MLIR, BACKEND_LLVM, BACKEND_C)
            supported = .true.
        case default
            supported = .false.
        end select
    end function is_backend_supported

end module pipeline_orchestrator
