program simple_debug
    implicit none
    character(len=1024) :: line, temp_line
    
    line = ""
    temp_line = "42"
    line = line // " " // trim(temp_line)
    temp_line = "99"  
    line = line // " " // trim(temp_line)
    
    print *, "Final: '", trim(line), "'"
    print *, "Contains 42:", index(line, "42") > 0
    print *, "Contains 99:", index(line, "99") > 0
end program simple_debug