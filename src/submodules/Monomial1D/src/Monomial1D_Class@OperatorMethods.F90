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

SUBMODULE(Monomial1D_Class) OperatorMethods
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Monomial1D_Class@OperatorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            Multiplication
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Multiplication_obj_obj
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Multiplication_obj_obj()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: degree

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj1%varname%chars() .EQ. obj2%varname%chars()
CALL AssertError1(isok, myName, &
                  'The monomials have different variables: '// &
                  obj1%varname%chars()//' and '//obj2%varname%chars())
#endif

degree = obj1%degree + obj2%degree
ans = Monomial1D(degree=degree, varname=obj1%varname%chars())

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Multiplication_obj_obj

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE OperatorMethods
