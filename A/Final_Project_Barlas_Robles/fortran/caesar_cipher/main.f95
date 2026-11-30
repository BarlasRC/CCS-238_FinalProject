program caesar_cipher
    implicit none
    character(len=256) :: text, encrypted_text, decrypted_text
    integer :: shift

    ! Sample input
    text = "Chicken Jockey"
    shift = 13

    ! Encrypt and decrypt
    encrypted_text = apply_caesar(text, shift)
    decrypted_text = apply_caesar(encrypted_text, -shift)

    ! Display results
    print '(A, A)', "Original:  ", trim(text)
    print '(A, A)', "Encrypted: ", trim(encrypted_text)
    print '(A, A)', "Decrypted: ", trim(decrypted_text)

contains

    function apply_caesar(input_str, key) result(output_str)
        character(len=*), intent(in) :: input_str
        integer, intent(in) :: key
        character(len=len(input_str)) :: output_str
        integer :: i, ascii_val, base

        output_str = input_str

        do i = 1, len_trim(input_str)
            ascii_val = iachar(input_str(i:i))

            if (ascii_val >= iachar('A') .and. ascii_val <= iachar('Z')) then
                base = iachar('A')
                ! modulo() handles negative shifts cleanly in Fortran
                output_str(i:i) = achar(modulo(ascii_val - base + key, 26) + base)
            else if (ascii_val >= iachar('a') .and. ascii_val <= iachar('z')) then
                base = iachar('a')
                output_str(i:i) = achar(modulo(ascii_val - base + key, 26) + base)
            end if
        end do
    end function apply_caesar

end program caesar_cipher