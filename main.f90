program main
    use Constants
    use Read_File
    use Molecule
    implicit none

    character(len=256) :: File_Name = "H2O.xyz"     !文件名
    integer :: Natoms                               !原子数
    integer :: Charge                               !分子电荷
    integer :: Multi                                !自旋多重度
    character(len=2), allocatable :: Symbol(:)      !元素符号
    integer, allocatable :: Z(:)                    !原子序数
    real(dp), allocatable :: XYZ(:,:)               !原子坐标
    real(dp) :: E_nuc                               !核核相互作用能量

    integer :: i                                    !循环变量

    !读取XYZ坐标
    call Read_XYZ(File_Name, Natoms, Charge, Multi, Symbol, XYZ)

    !生成核电荷数数组
    Z = Symbol_to_Z(Symbol)

    !输出坐标（单位A）
    write(*,*) "XYZ 坐标 (单位 A )"
    do i = 1, Natoms
        write(*,'(1X, I2, 1X, A2, 3F16.8)') &
            Z(i), Symbol(i), XYZ(1, i), XYZ(2, i), XYZ(3, i)
    end do
    write(*,*)

    !输出XYZ坐标（单位a.u.）
    XYZ = XYZ * A_to_au
    write(*,*) "XYZ 坐标 (单位 a.u. )"
    do i = 1, Natoms
        write(*,'(1X, I2, 1X, A2, 3F16.8)') &
            Z(i), Symbol(i), XYZ(1, i), XYZ(2, i), XYZ(3, i)
    end do
    write(*,*)

    !从此处起，XYZ坐标均为原子坐标 a.u. 单位  

    call Calculate_E_nuc(Natoms, Z, XYZ, E_nuc)
    write(*,'(1X, A, F16.8)') "核核相互作用能量 (单位 a.u.):", E_nuc
    write(*,*)



    end program main