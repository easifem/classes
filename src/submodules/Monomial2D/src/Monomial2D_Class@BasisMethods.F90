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

SUBMODULE(Monomial2D_Class) BasisMethods
USE LagrangePolynomialUtility, ONLY: LagrangeDegree

#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Monomial2D_Class@BasisMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               Monomials2D
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Monomials2D
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Monomials2D()"
#endif

INTEGER(I4B) :: n, ii
INTEGER(I4B), ALLOCATABLE :: degree(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

degree = LagrangeDegree(order=order, elemType=elemType)
n = SIZE(degree, 1)
ALLOCATE (ans(n))

DO ii = 1, n
  CALL ans(ii)%Initiate(n1=degree(ii, 1), n2=degree(ii, 2), &
                        varname1=varname1, varname2=varname2)
END DO

DEALLOCATE (degree)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Monomials2D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE BasisMethods
