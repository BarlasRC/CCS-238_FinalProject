program matrix_mult
    implicit none
    
    ! Variables
    integer, parameter :: x = 3, y = 3, z = 2
    integer :: A(x, y), B(y, z), C(x, z)
    integer :: i, j, k

    ! Matrix A (2x3)
    A(1, :) = [1, 2, 3]
    A(2, :) = [4, 1, 2]
    A(3, :) = [5, 5, 4]

    ! Matrix B (3x2)
    B(1, :) = [1, 2]
    B(2, :) = [3, 2]
    B(3, :) = [3, 6]

    ! Initialize Result Matrix
    C = 0

    ! 4. Multiplication Loop
    do i = 1, x
        do j = 1, z
            do k = 1, y
                C(i, j) = C(i, j) + A(i, k) * B(k, j)
            end do
        end do
    end do

    ! 5. Print Result
    print *, "--- Calculated Matrix C ---"
    do i = 1, x
        print *, C(i, :)
    end do

end program matrix_mult