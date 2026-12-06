
! C5: Nature of roots of a x^2 + b x + c = 0

program quadratic
    implicit none
    real :: a, b, c, d, r1, r2, re, im
    character(len=20) :: s1, s2

    write(*,*) 'Roots of a*x^2 + b*x + c = 0'
    write(*,*) 'Enter a, b, c:'
    read(*,*) a, b, c

    if (a == 0.0) then
        write(*,*) 'a = 0: not a quadratic equation (linear or degenerate).'
        if (b /= 0.0) then
            write(s1, '(F12.4)') -c / b
            write(*,*) 'Single root: x = ', trim(adjustl(s1))
        end if
        stop
    end if

    d = b*b - 4.0*a*c
    write(s1, '(F12.4)') d
    write(*,*) 'Discriminant = ', trim(adjustl(s1))

    if (d > 0.0) then
        r1 = (-b + sqrt(d)) / (2.0*a)
        r2 = (-b - sqrt(d)) / (2.0*a)
        write(*,*) 'Nature: roots are REAL and DISTINCT.'
        write(s1, '(F12.4)') r1
        write(s2, '(F12.4)') r2
        write(*,*) 'x1 = ', trim(adjustl(s1))
        write(*,*) 'x2 = ', trim(adjustl(s2))
    else if (d == 0.0) then
        r1 = -b / (2.0*a)
        write(*,*) 'Nature: roots are REAL and EQUAL.'
        write(s1, '(F12.4)') r1
        write(*,*) 'x1 = x2 = ', trim(adjustl(s1))
    else
        re = -b / (2.0*a)
        im = sqrt(-d) / (2.0*abs(a))
        write(*,*) 'Nature: roots are COMPLEX CONJUGATES.'
        write(s1, '(F12.4)') re
        write(s2, '(F12.4)') im
        write(*,*) 'x1 = ', trim(adjustl(s1)), ' + ', trim(adjustl(s2)), 'i'
        write(*,*) 'x2 = ', trim(adjustl(s1)), ' - ', trim(adjustl(s2)), 'i'
    end if
end program quadratic
