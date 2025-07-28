program string_debug
    implicit none
    character(len=1024) :: line, temp_line
    
    temp_line = "42"
    print *, "temp_line: '", trim(temp_line), "'"
    
    line = ""
    print *, "Before concat, line: '", trim(line), "'"
    line = trim(line) // " " // trim(temp_line)
    print *, "After first concat: '", trim(line), "'"
    
    temp_line = "99"
    line = trim(line) // " " // trim(temp_line)
    print *, "After second concat: '", trim(line), "'"
end program string_debug