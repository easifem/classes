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

SUBMODULE(Monomial2D_Class) OperatorMethods
USE BaseMethod
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Monomial2D_Class@OperatorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            Multiplication
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Multiplication_obj_obj
  INTEGER( I4B ) :: n1, n2
  TYPE( String ) :: varname( 2 )

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "func_Multiplication_obj_obj()"
  LOGICAL(LGT) :: isok

  isok = obj1%varname(1)%chars() .EQ. obj2%varname(1)%chars() .AND. &
         obj1%varname(2)%chars() .EQ. obj2%varname(2)%chars()
  IF (.NOT. isok) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: obj1 and obj2 have different '// &
                      'variable names')
  END IF
#endif

  n1 = obj1%n1 + obj2%n1
  n2 = obj1%n2 + obj2%n2
  varname = obj1%GetVarname()
  !! fs
  CALL ans%Initiate( &
    & n1=n1, n2=n2, &
    & varname1=varname(1)%chars(), &
    & varname2=varname(2)%chars() )
  !!
END PROCEDURE func_Multiplication_obj_obj

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE OperatorMethods