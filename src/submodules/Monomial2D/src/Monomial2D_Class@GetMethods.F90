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

! The procedures of this submodule are pure, so they cannot raise the
! [START] and [END] debug messages.

SUBMODULE(Monomial2D_Class) GetMethods
USE PENF, ONLY: STR
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Monomial2D_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                EvalScalar
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_EvalScalar
ans = (x**obj%n1) * (y**obj%n2)
END PROCEDURE obj_EvalScalar

!----------------------------------------------------------------------------
!                                                              EvalGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_EvalGradient
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_EvalGradient()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
! A pure procedure cannot call e%RaiseError
IF (dim .LT. 1_I4B .OR. dim .GT. 2_I4B) THEN
  ERROR STOP modName//'::'//myName//' - '// &
    '[INTERNAL ERROR] :: dim should be 1 or 2'
END IF
#endif

IF (dim .EQ. 1_I4B) THEN
  n = MAX(0_I4B, obj%n1 - 1_I4B)
  ans = obj%n1 * (x**n) * (y**obj%n2)
ELSE
  n = MAX(0_I4B, obj%n2 - 1_I4B)
  ans = obj%n2 * (y**n) * (x**obj%n1)
END IF
END PROCEDURE obj_EvalGradient

!----------------------------------------------------------------------------
!                                                           GetStringForUID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetStringForUID
TYPE(String) :: varname(2)

varname = obj%GetVarname()
ans = varname(1)%chars()//"^"//TRIM(STR(obj%n1))//"*"// &
      varname(2)%chars()//"^"//TRIM(STR(obj%n2))
END PROCEDURE obj_GetStringForUID

!----------------------------------------------------------------------------
!                                                          GetDisplayString
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDisplayString
TYPE(String) :: varname(2)

IF (obj%n1 .EQ. 0_I4B .AND. obj%n2 .EQ. 0_I4B) THEN
  ans = "1"
  RETURN
END IF

varname = obj%GetVarname()
ans = ""

IF (obj%n1 .NE. 0_I4B) THEN
  ans = varname(1)%chars()//"^"//TRIM(STR(obj%n1))
END IF

IF (obj%n2 .NE. 0_I4B) THEN
  IF (obj%n1 .NE. 0_I4B) ans = ans//" "
  ans = ans//varname(2)%chars()//"^"//TRIM(STR(obj%n2))
END IF
END PROCEDURE obj_GetDisplayString

!----------------------------------------------------------------------------
!                                                                 GetDegree
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDegree
ans = [obj%n1, obj%n2]
END PROCEDURE obj_GetDegree

!----------------------------------------------------------------------------
!                                                                  GetCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCoeff
ans = 1.0_DFP
END PROCEDURE obj_GetCoeff

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE GetMethods
