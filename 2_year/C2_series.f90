
! C2: Sum of the series 1 + 1/2 + 1/3 + ... + 1/n

program harmonic_series
    implicit none
    integer :: n, i
    real :: total
    character(len=20) :: str, nstr

    write(*,*) 'Series: 1 + 1/2 + 1/3 + ... + 1/n'
    write(*,*) 'Enter the value of n:'
    read(*,*) n

    if (n < 1) then
        write(*,*) 'Error: n must be a positive integer.'
        stop
    end if

    total = 0.0
    do i = 1, n
        total = total + 1.0 / real(i)
    end do

    write(nstr, '(I0)') n
    write(str, '(F12.)') total
    write(*,*) '________________________________________'
    write(*,*) 'Sum of the series for n = ', trim(nstr), ' is ', trim(adjustl(str))
    write(*,*) '________________________________________'
end program harmonic_series
