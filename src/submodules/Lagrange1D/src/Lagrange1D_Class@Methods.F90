! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBMODULE(Lagrange1D_Class) Methods
USE BaseMethod
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Lagrange1D_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Final
CALL obj%Deallocate()
END PROCEDURE func_Final

!----------------------------------------------------------------------------
!                                                         Lagrange1D@Methods
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate1
REAL(DFP) :: xij(1, SIZE(x))
REAL(DFP), DIMENSION(SIZE(x)) :: coeff
INTEGER(I4B), DIMENSION(SIZE(x)) :: degree
INTEGER(I4B) :: order
!!
xij(1, :) = x
order = SIZE(x) - 1_I4B
degree = arange(0_I4B, order, 1_I4B)
coeff = LagrangeCoeff(order=order, i=i, elemType=Line, xij=xij)
obj = Polynomial1D(coeff=coeff, degree=degree, varname=varname)
!!
END PROCEDURE Initiate1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate2
REAL(DFP), DIMENSION(SIZE(v, 1)) :: coeff
INTEGER(I4B), DIMENSION(SIZE(v, 1)) :: degree
INTEGER(I4B) :: order
!!
order = SIZE(v, 1) - 1_I4B
degree = arange(0_I4B, order, 1_I4B)
coeff = LagrangeCoeff_Line(order=order, i=i, v=v, &
  & isVandermonde=.TRUE.)
obj = Polynomial1D(coeff=coeff, degree=degree, varname=varname)
!!
END PROCEDURE Initiate2

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate3
REAL(DFP), DIMENSION(SIZE(v, 1)) :: coeff
INTEGER(I4B), DIMENSION(SIZE(v, 1)) :: degree
INTEGER(I4B) :: order
!!
order = SIZE(v, 1) - 1_I4B
degree = arange(0_I4B, order, 1_I4B)
coeff = LagrangeCoeff_Line(order=order, i=i, v=v, ipiv=ipiv)
obj = Polynomial1D(coeff=coeff, degree=degree, varname=varname)
END PROCEDURE Initiate3

!----------------------------------------------------------------------------
!                                                         Lagrange1D@Methods
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate4
REAL(DFP) :: xij(1, SIZE(x))
REAL(DFP), DIMENSION(SIZE(x), SIZE(x)) :: coeff
INTEGER(I4B), DIMENSION(SIZE(x)) :: degree
INTEGER(I4B) :: order, ii
!!
xij(1, :) = x
order = SIZE(x) - 1_I4B
degree = arange(0_I4B, order, 1_I4B)
coeff = LagrangeCoeff(order=order, elemType=Line, xij=xij)
DO ii = 1, SIZE(x)
  obj(ii) = Polynomial1D(coeff=coeff(:, ii), degree=degree, varname=varname)
END DO
!!
END PROCEDURE Initiate4

!----------------------------------------------------------------------------
!                                                                Lagrange1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(x) - 1_I4B, myName, &
                  'order must be SIZE(x) - 1')
#endif

CALL ans%Initiate(i=i, x=x, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D1

!----------------------------------------------------------------------------
!                                                                 Lagrange1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(v, 1) - 1_I4B, myName, &
                  'order must be SIZE(v, 1) - 1')
#endif

CALL ans%Initiate(i=i, v=v, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D2

!----------------------------------------------------------------------------
!                                                              Polynomial1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(v, 1) - 1_I4B, myName, &
                  'order must be SIZE(v, 1) - 1')
#endif

CALL ans%Initiate(i=i, v=v, ipiv=ipiv, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D3

!----------------------------------------------------------------------------
!                                                                Lagrange1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D4()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(x) - 1_I4B, myName, &
                  'order must be SIZE(x) - 1')
#endif

CALL Initiate4(obj=ans, x=x, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D4

!----------------------------------------------------------------------------
!                                                                Lagrange1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D_P1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D_P1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(x) - 1_I4B, myName, &
                  'order must be SIZE(x) - 1')
#endif

ALLOCATE (ans)
CALL ans%Initiate(i=i, x=x, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D_P1

!----------------------------------------------------------------------------
!                                                                 Lagrange1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D_P2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D_P2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(v, 1) - 1_I4B, myName, &
                  'order must be SIZE(v, 1) - 1')
#endif

ALLOCATE (ans)
CALL ans%Initiate(i=i, v=v, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D_P2

!----------------------------------------------------------------------------
!                                                               Polynomial1D
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Lagrange1D_P3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Lagrange1D_P3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError2(order, SIZE(v, 1) - 1_I4B, myName, &
                  'order must be SIZE(v, 1) - 1')
#endif

ALLOCATE (ans)
CALL ans%Initiate(i=i, v=v, ipiv=ipiv, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Lagrange1D_P3

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
