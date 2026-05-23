!   module 名为 Calculate_E_nuc

module Molecule
    use Constants
    implicit none

contains

    !计算核核相互作用能量
    subroutine Calculate_E_nuc(Natoms, Z, XYZ, E_nuc)
        implicit none

        integer, intent(in) :: Natoms            !原子数
        integer, intent(in) :: Z(:)              !核电荷数
        real(dp), intent(in) :: XYZ(:,:)         !原子坐标
        real(dp), intent(out) :: E_nuc           !核核相互作用能量
        real(dp) :: Energy(Natoms, Natoms)       !原子间能量

        integer :: i, j                          !循环变量

        Energy = 0.0_dp

        !把距离当成一个上三角矩阵来看
        do i = 1, Natoms
            do j = i + 1, Natoms
                Energy(i, j) = real((Z(i) * Z(j)), dp) / &
                    sqrt( (XYZ(1, i) - XYZ(1, j))**2 +   &
                          (XYZ(2, i) - XYZ(2, j))**2 +   &
                          (XYZ(3, i) - XYZ(3, j))**2 )
            end do
        end do
        E_nuc = sum(Energy)

    end subroutine Calculate_E_nuc

end module Molecule