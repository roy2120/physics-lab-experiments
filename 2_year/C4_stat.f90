
! C4: Average and standard deviation of 10 given numbers

program statistics
    implicit none
    integer, parameter :: n = 10
    real :: x(n), mean, sd
    integer :: i
    character(len=20) :: str

    write(*,*) 'Average and Standard Deviation of 10 Numbers'
    write(*,*) 'Enter the 10 numbers:'
    read(*,*) (x(i), i = 1, n)

    mean = sum(x) / real(n)
    sd   = sqrt(sum((x - mean)**2) / real(n))

    write(*,*) '_________________________________________'
    write(str, '(F12.4)') mean
    write(*,*) 'Average            = ', trim(adjustl(str))
    write(str, '(F12.4)') sd
    write(*,*) 'Standard deviation = ', trim(adjustl(str))
    write(*,*) '_________________________________________'
end program statistics
