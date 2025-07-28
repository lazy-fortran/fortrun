program test_compile_object_generation
    use iso_fortran_env, only: error_unit
    use system_utils, only: sys_file_exists, sys_get_temp_dir, sys_remove_file
    implicit none

    logical :: all_tests_passed
    character(len=:), allocatable :: temp_dir, fortran_file, object_file, exe_file
    character(len=1024) :: command, output
    integer :: stat

    print *, "=== CLI --compile Object Generation Tests ==="
    print *

    all_tests_passed = .true.

    ! Create temporary directory for test files
    ! Use process ID for unique directory
    write (command, '(a,i0)') trim(sys_get_temp_dir())//"/fortran_test_", getpid()
    temp_dir = trim(command)
    command = "mkdir -p "//temp_dir
    call execute_command_line(command, exitstat=stat)
    if (stat /= 0) then
        print *, "FAIL: Could not create temp directory"
        stop 1
    end if

    ! Run all tests
    if (.not. test_compile_to_object()) all_tests_passed = .false.
    if (.not. test_compile_to_executable()) all_tests_passed = .false.
    if (.not. test_compile_with_optimization()) all_tests_passed = .false.
    if (.not. test_compile_error_handling()) all_tests_passed = .false.

    ! Cleanup
    command = "rm -rf "//temp_dir
    call execute_command_line(command)

    print *
    if (all_tests_passed) then
        print *, "All compile object generation tests passed!"
        stop 0
    else
        print *, "Some compile object generation tests failed!"
        stop 1
    end if

contains

    function test_compile_to_object() result(passed)
        logical :: passed
        integer :: exit_stat

        passed = .false.

        ! Create a simple Fortran file
        fortran_file = temp_dir//"/simple.f90"
        object_file = temp_dir//"/simple.o"

        ! Write test program
        open (10, file=fortran_file, status='replace')
        write (10, '(a)') 'program simple'
        write (10, '(a)') '    print *, "Hello from compiled Fortran!"'
        write (10, '(a)') 'end program simple'
        close (10)

        ! Test: Compile to object file
   command = 'cd "'//trim(temp_dir)//'" && fortran --compile "'//trim(fortran_file)//'"'
        call execute_command_line(command, exitstat=exit_stat)

        if (exit_stat == 0) then
            ! Check if object file was created
            if (sys_file_exists(object_file)) then
                print *, "PASS: --compile generates object file"
                passed = .true.
            else
                print *, "FAIL: Object file not created at expected location"
                print *, "  Expected: ", trim(object_file)
                ! Check if it was created in current directory
                if (sys_file_exists("simple.o")) then
                    print *, "  Note: Object file found at ./simple.o"
                end if
            end if
        else
            print *, "FAIL: --compile command failed with exit code:", exit_stat
        end if

        ! Cleanup
        call sys_remove_file(fortran_file)
        call sys_remove_file(object_file)
    end function test_compile_to_object

    function test_compile_to_executable() result(passed)
        logical :: passed
        integer :: exit_stat
        character(len=1024) :: run_output

        passed = .false.

        ! Create a simple Fortran file
        fortran_file = temp_dir//"/hello.f90"
        exe_file = temp_dir//"/hello"

        ! Write test program
        open (10, file=fortran_file, status='replace')
        write (10, '(a)') 'program hello'
        write (10, '(a)') '    print *, "Hello, World!"'
        write (10, '(a)') 'end program hello'
        close (10)

        ! Test: Compile to executable
      command = 'fortran --compile -o "'//trim(exe_file)//'" "'//trim(fortran_file)//'"'
        call execute_command_line(command, exitstat=exit_stat)

        if (exit_stat == 0) then
            ! Check if executable was created
            if (sys_file_exists(exe_file)) then
                ! Try to run it and capture output
                command = '"'//trim(exe_file)//'" > "'//trim(temp_dir)//'/output.txt"'
                call execute_command_line(command, exitstat=exit_stat)

                if (exit_stat == 0) then
                    ! Read output
                    open (11, file=temp_dir//'/output.txt', status='old', iostat=stat)
                    if (stat == 0) then
                        read (11, '(a)', iostat=stat) run_output
                        close (11)
                        if (stat == 0 .and. index(run_output, "Hello, World!") > 0) then
                            print *, "PASS: --compile -o generates working executable"
                            passed = .true.
                        else
                            print *, "FAIL: Executable doesn't produce expected output"
                        end if
                    else
                        print *, "FAIL: Could not read executable output"
                    end if
                else
                    print *, "FAIL: Executable doesn't run correctly"
                end if
            else
                print *, "FAIL: Executable not created at expected location"
                print *, "  Expected: ", trim(exe_file)
            end if
        else
            print *, "FAIL: --compile -o command failed with exit code:", exit_stat
        end if

        ! Cleanup
        call sys_remove_file(fortran_file)
        call sys_remove_file(exe_file)
    end function test_compile_to_executable

    function test_compile_with_optimization() result(passed)
        logical :: passed
        integer :: exit_stat

        passed = .false.

        ! Create a simple Fortran file
        fortran_file = temp_dir//"/opt_test.f90"
        object_file = temp_dir//"/opt_test.o"

        ! Write test program with optimization opportunity
        open (10, file=fortran_file, status='replace')
        write (10, '(a)') 'program opt_test'
        write (10, '(a)') '    integer :: i, sum'
        write (10, '(a)') '    sum = 0'
        write (10, '(a)') '    do i = 1, 1000000'
        write (10, '(a)') '        sum = sum + i'
        write (10, '(a)') '    end do'
        write (10, '(a)') '    print *, sum'
        write (10, '(a)') 'end program opt_test'
        close (10)

        ! Test: Compile with optimization
        command = 'fortran --compile -O2 "'//trim(fortran_file)//'"'
        call execute_command_line(command, exitstat=exit_stat)

        if (exit_stat == 0) then
            if (sys_file_exists(object_file)) then
                print *, "PASS: --compile with optimization flags works"
                passed = .true.
            else
                print *, "FAIL: Object file not created with optimization"
            end if
        else
            print *, "FAIL: --compile -O2 failed with exit code:", exit_stat
        end if

        ! Cleanup
        call sys_remove_file(fortran_file)
        call sys_remove_file(object_file)
    end function test_compile_with_optimization

    function test_compile_error_handling() result(passed)
        logical :: passed
        integer :: exit_stat
        character(len=1024) :: error_output

        passed = .false.

        ! Create an invalid Fortran file
        fortran_file = temp_dir//"/invalid.f90"

        ! Write invalid program
        open (10, file=fortran_file, status='replace')
        write (10, '(a)') 'program invalid'
        write (10, '(a)') '    this is not valid fortran syntax'
        write (10, '(a)') 'end program invalid'
        close (10)

        ! Test: Compile should fail gracefully
        command = 'fortran --compile "'//trim(fortran_file)//'" 2>&1'
        call execute_command_line(command, exitstat=exit_stat, cmdmsg=error_output)

        if (exit_stat /= 0) then
            ! Should fail but with meaningful error
        if (index(error_output, "error") > 0 .or. index(error_output, "Error") > 0) then
                print *, "PASS: --compile handles errors gracefully"
                passed = .true.
            else
                print *, "FAIL: No error message provided for invalid code"
            end if
        else
            print *, "FAIL: --compile should have failed for invalid code"
        end if

        ! Cleanup
        call sys_remove_file(fortran_file)
    end function test_compile_error_handling

end program test_compile_object_generation
