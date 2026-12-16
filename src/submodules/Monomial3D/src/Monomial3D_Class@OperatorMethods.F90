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

SUBMODULE(Monomial3D_Class) OperatorMethods
USE BaseMethod
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Monomial3D_Class@OperatorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            Multiplication
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Multiplication_obj_obj
  INTEGER( I4B ) :: n1, n2, n3
  TYPE( String ) :: varname( 3 )
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "func_Multiplication_obj_obj()"
  TYPE(String) :: varname2(3)
  LOGICAL(LGT) :: isok
#endif
  !!
  varname = obj1%GetVarname()
  !!
#ifdef DEBUG_VER
  varname2 = obj2%GetVarname()
  isok = ALL(varname .EQ. varname2)
  CALL AssertError1(isok, myName, &
                    "variable names of obj1 and obj2 are different")
#endif
  !!
  n1 = obj1%n1 + obj2%n1
  n2 = obj1%n2 + obj2%n2
  n3 = obj1%n3 + obj2%n3
  !!
  CALL ans%Initiate( &
    & n1=n1, &
    & n2=n2, &
    & n3=n3, &
    & varname1=varname(1)%chars(), &
    & varname2=varname(2)%chars(), &
    & varname3=varname(3)%chars() )
  !!
END PROCEDURE func_Multiplication_obj_obj

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE OperatorMethods