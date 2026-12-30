module projects
    !! Builds and tests whole projects with ffc, by the commands in projects.txt.
    use fortstd_string, only: string_list_t, split, starts_with
    use fortstd_system, only: folder_exists
    use suite_judge, only: variable, absolute
    use test_tools, only: begin, finish, fail, read_file, write_file, make_folder, run, run_t, number
    implicit none
    private
    public :: test_projects

    character(*), parameter :: LINE_END = new_line('a'), WORK_FOLDER = 'build/projects'

contains

    subroutine test_projects()
        !! The protocol of fo: names the cases, or runs one.
        type(string_list_t) :: lines
        character(len=:), allocatable :: text, name
        integer :: i, at
        logical :: lists
        lists = variable('FO_TEST_LIST', '') == '1'
        name = variable('FO_TEST_CASE', '')
        if (name == '' .and. .not. lists) call fail('no project named, use sh run.sh projects')
        call read_file('projects.txt', text)
        lines = split(text, LINE_END)
        do i = 1, lines%n
            associate (line => lines%items(i)%s)
                if (len_trim(line) == 0 .or. starts_with(line, '#')) cycle
                at = index(line, ' ')
                if (lists) then
                    print '(2a)', 'fo-case ', line(:at - 1)
                else if (name == line(:at - 1)) then
                    call build(name, line(at + 1:))
                    return
                end if
            end associate
        end do
        if (.not. lists) call fail('projects.txt has no ' // name)
    end subroutine test_projects

    subroutine build(name, commands)
        !! In build/projects/NAME, where the output stays for a look.
        character(*), intent(in) :: name, commands
        character(len=:), allocatable :: folder, compilers, script, last
        type(run_t) :: done
        call begin()
        if (.not. folder_exists('build/sources/' // name)) call fail('sh run.sh fetch')
        folder = absolute(WORK_FOLDER // '/' // name)
        compilers = absolute(variable('FFC', '../ffc/build/ffc/bin'))
        call make_folder(WORK_FOLDER)
        script = folder // '.sh'
        ! The flags of the caller are for gfortran. A pip package gives fypp, if the system has none
        call write_file(script, 'set -e' // LINE_END // 'unset FFLAGS FPM_FFLAGS CFLAGS' // LINE_END // &
            'export OMP_NUM_THREADS=1 FC=' // compilers // '/gfortran CC=' // compilers // '/gcc' // LINE_END // &
            'export PATH=' // absolute('build/python/bin') // ':$PATH' // LINE_END // &
            'rm -rf ' // folder // LINE_END // 'cp -r ' // absolute('build/sources/' // name) // ' ' // folder // LINE_END // &
            'cd ' // folder // LINE_END // 'exec > ' // folder // '.log 2>&1' // LINE_END // commands // LINE_END)
        done = run('sh ' // script, seconds=1400)
        if (done%status /= 0) then
            last = done%error
            done = run('tail -n 15 ' // folder // '.log')
            call fail(name // ': see ' // folder // '.log' // LINE_END // last // done%output)
        end if
        call finish('right')
    end subroutine build

end module projects
