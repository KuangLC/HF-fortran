!   module 名为 Read_File
!   function 名为 Symbol_to_Z
!   含有一个子程序 Read_XYZ
!   用来读取XYZ结构，并有一定的检测功能

module Read_File
    use Constants
    implicit none

contains
    subroutine Read_XYZ(File_Name, Natoms, Charge, Multi, Symbol, XYZ)
        implicit none

        !输入输出参数
        character(len=*), intent(in) :: File_Name    !文件名称
        integer, intent(out) :: Natoms               !原子数
        integer, intent(out) :: Charge               !分子电荷
        integer, intent(out) :: Multi                !自旋多重度
        character(len=2), allocatable, intent(out) :: Symbol(:)    !元素符号
        real(dp), allocatable, intent(out) :: XYZ(:,:)             !原子坐标

        !局部变量参数
        integer :: ios                               !读取文件状态
        character(len=256) :: errmsg                 !读取文件错误信息
        integer :: i                                 !循环变量
        character(len=256) :: extra                  !检查多余行

        open(unit=10, file=trim(File_Name), status='old', action='read', iostat=ios, iomsg=errmsg)
        if (ios /= 0) then
            write(*,*) "打开文件错误！错误信息：", errmsg
            stop
        end if
        read(10, *) natoms                           !读取原子数
        read(10, *) Charge, Multi                    !读取分子电荷和自旋多重度

        allocate( Symbol(natoms) )
        allocate( XYZ(3, natoms) )
        do i = 1, natoms                             !读取元素符号和原子坐标
            read(10, *, iostat=ios, iomsg=errmsg) Symbol(i), XYZ(1, i), XYZ(2, i), XYZ(3, i)
            if (ios /= 0) then
                write(*,*) "读取文件错误！错误信息：", errmsg
                write(*,*) "已经读取的原子数：", i-1
                stop
            end if
        end do
        read(10, '(A)', iostat=ios) extra            !检查是否有多余的行
        if (ios == 0) then
            if (len_trim(extra) > 0) then
                write(*,*) "警告：文件中有多余的行！多余内容：", extra
                stop
            end if
        end if

        close(10)

    end subroutine Read_XYZ

    !将元素符号转换为核电荷数
    function Symbol_to_Z(Symbol) result(Z)
        implicit none

        character(len=2), parameter :: Symbol_Table(118) = [character(len=2) :: &
            "H",  "He", "Li", "Be", "B",  "C",  "N",  "O",  "F",  "Ne", &
            "Na", "Mg", "Al", "Si", "P",  "S",  "Cl", "Ar", "K",  "Ca", &
            "Sc", "Ti", "V",  "Cr", "Mn", "Fe", "Co", "Ni", "Cu", "Zn", &
            "Ga", "Ge", "As", "Se", "Br", "Kr", "Rb", "Sr", "Y",  "Zr", &
            "Nb", "Mo", "Tc", "Ru", "Rh", "Pd", "Ag", "Cd", "In", "Sn", &
            "Sb", "Te", "I",  "Xe", "Cs", "Ba", "La", "Ce", "Pr", "Nd", &
            "Pm", "Sm", "Eu", "Gd", "Tb", "Dy", "Ho", "Er", "Tm", "Yb", &
            "Lu", "Hf", "Ta", "W",  "Re", "Os", "Ir", "Pt", "Au", "Hg", &
            "Tl", "Pb", "Bi", "Po", "At", "Rn", "Fr", "Ra", "Ac", "Th", &
            "Pa", "U",  "Np", "Pu", "Am", "Cm", "Bk", "Cf", "Es", "Fm", &
            "Md", "No", "Lr", "Rf", "Db", "Sg", "Bh", "Hs", "Mt", "Ds", &
            "Rg", "Cn", "Nh", "Fl", "Mc", "Lv", "Ts", "Og"]

        character(len=2), intent(in) :: Symbol(:)    !元素符号
        integer :: Z(size(Symbol))                   !原子序数

        integer :: i, j                              !循环变量

        Z = 0
        
        !这是一个循环，i相当于核电荷数，j是元素符号表的索引
        !如果输入的元素符号和表中的某个符号匹配，就将对应的核电荷数赋值给Z(i)
        do i = 1, size(Symbol)
            do j = 1, size(Symbol_Table)
                if (trim(Symbol(i)) == trim(Symbol_Table(j))) then
                    Z(i) = j
                    exit
                end if
            end do
        end do

        !检测未匹配到的符号错误
        do i = 1, size(Symbol)
            if (Z(i) == 0) then
                write(*,*) "错误：无法识别的元素符号！符号：", Symbol(i)
                stop
            end if
        end do

    end function Symbol_to_Z

end module Read_File