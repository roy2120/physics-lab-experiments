
! C1: Perimeter and area of a triangle (Heron's formula)

program triangle
    implicit none
    real :: a, b, c, s, perimeter, area
    character(len=20) :: str

    write(*,*) 'Perimeter and Area of a Triangle'
    write(*,*) 'Enter the three sides a, b, c:'
    read(*,*) a, b, c

    if (a <= 0.0 .or. b <= 0.0 .or. c <= 0.0 .or. &
        a + b <= c .or. b + c <= a .or. a + c <= b) then
        write(*,*) 'Error: these sides cannot form a valid triangle.'
        stop
    end if

    perimeter = a + b + c
    s = perimeter / 2.0
    area = sqrt(s * (s - a) * (s - b) * (s - c))

    write(*,*) '________________________________________'
    write(str, '(F12.4)') perimeter
    write(*,*) 'Perimeter = ', trim(adjustl(str))
    write(str, '(F12.4)') area
    write(*,*) 'Area      = ', trim(adjustl(str))
    write(*,*) '________________________________________'
end program triangle
