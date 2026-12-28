program summary
    !! summary SUITE ...: counts the verdicts in build/verdicts and writes what is not right to results/SUITE.txt.
    use fortstd_program, only: program_arguments
    use fortstd_string, only: string_list_t, starts_with
    use suite_cases, only: list_cases
    use suite_judge, only: VERDICTS, VERDICT_FOLDER
    use test_tools, only: read_file, write_file
    use fortstd_system, only: file_exists
    implicit none
    character(*), parameter :: LINE_END = new_line('a')
    type(string_list_t) :: suites, names
    character(len=:), allocatable :: text, open_cases, name
    integer :: counts(size(VERDICTS)), i, k, n, not_run

    call program_arguments(suites)
    print '(a12, 2a7, 8a17)', 'suite', 'cases', 'no run', (adjustr('  ' // VERDICTS(k)), k=1, size(VERDICTS))
    do i = 1, suites%n
        call list_cases(suites%items(i)%s, names)
        counts = 0
        not_run = 0
        open_cases = ''
        do n = 1, names%n
            name = VERDICT_FOLDER // suites%items(i)%s // '/' // names%items(n)%s
            if (.not. file_exists(name)) then
                not_run = not_run + 1
                cycle
            end if
            call read_file(name, text)
            do k = 1, size(VERDICTS)
                if (starts_with(text, trim(VERDICTS(k)) // achar(9))) counts(k) = counts(k) + 1
            end do
            if (.not. starts_with(text, trim(VERDICTS(1)) // achar(9))) &
                open_cases = open_cases // names%items(n)%s // achar(9) // text(:index(text, achar(9)) - 1) // LINE_END
        end do
        call write_file('results/' // suites%items(i)%s // '.txt', open_cases)
        print '(a12, 2i7, 8i17)', suites%items(i)%s, names%n, not_run, counts
    end do
end program summary
