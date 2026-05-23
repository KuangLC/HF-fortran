module Constants
    use iso_fortran_env, only: real64
    implicit none

    integer, parameter :: dp = real64                   ! 双精度命名为dp
    real(dp), parameter :: A_to_au = 1.8897259886_dp    ! A 转化为 a.u.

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
            
end module Constants