program debug_file_read
    implicit none
    integer :: io_unit, stat
    character(len=1024) :: line, temp_line
    
    ! Read the debug_output.txt file
    open (newunit=io_unit, file='debug_output.txt', status='old', iostat=stat)
    if (stat == 0) then
        print *, "File opened successfully"
        ! Read all content
        line = ""
        do
            read (io_unit, '(A)', iostat=stat) temp_line
            if (stat /= 0) exit
            line = line // " " // trim(temp_line)
            print *, "Read line: '", trim(temp_line), "'"
        end do
        close (io_unit)
        print *, "Final content: '", trim(line), "'"
        print *, "Contains 42:", index(line, "42") > 0
        print *, "Contains 99:", index(line, "99") > 0
    else
        print *, "Failed to open file, iostat:", stat
    end if
end program debug_file_read