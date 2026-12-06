
! C3: gamma = h1 / (h1 - h2) for 10 data sets, and their average

program gamma_average
    implicit none
    integer, parameter :: n = 10
    real    :: h1(n), h2(n), gam(n), avg
    integer :: i, ios
    character(len=80) :: line
    character(len=20) :: num

    write(*,*) 'gamma = h1/(h1-h2) for 10 data sets'
    write(*,*) 'Enter h1 and h2 for each set (two numbers per set).'

    do i = 1, n
        write(num, '(I0)') i
        write(*,*) 'Set ' // trim(num) // ': enter h1 and h2'
        read(*,*,iostat=ios) h1(i), h2(i)
        if (ios /= 0) then
            write(*,*) 'Error: input missing or invalid. Program ended.'
            stop
        end if
        if (abs(h1(i) - h2(i)) < 1.0e-12) then
            write(*,*) 'Error: h1 and h2 must be different (division by zero).'
            stop
        end if
        gam(i) = h1(i) / (h1(i) - h2(i))
    end do

    avg = sum(gam) / real(n)

    write(*,*) ''
    write(*,*) '__________________________________________'
    write(line, '(A4,2X,A10,2X,A10,2X,A10)') 'Set', 'h1', 'h2', 'gamma'
    write(*,*) trim(line)
    write(*,*) '__________________________________________'
    do i = 1, n
        write(line, '(I4,2X,F10.3,2X,F10.3,2X,F10.4)') i, h1(i), h2(i), gam(i)
        write(*,*) trim(line)
    end do
    write(*,*) '__________________________________________'
    write(num, '(F10.4)') avg
    write(*,*) 'Average value of gamma = ' // trim(adjustl(num))
end program gamma_average
