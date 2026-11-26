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

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Get methods of AdditiveVonMisesModel_

SUBMODULE(AdditiveVonMisesModel_Class) GetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AdditiveVonMisesModel_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                         IsOwnInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsOwnInputRequired
ans = indx .EQ. VM_SY
END PROCEDURE obj_IsOwnInputRequired

!----------------------------------------------------------------------------
!                                                           ValidateOwnProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateOwnProps
isok = math%yes
IF (PRESENT(msg)) msg = ""

IF (props(VM_SY) .LE. math%zero) THEN
  isok = math%no
  IF (PRESENT(msg)) msg = "yieldStress should be positive"
  RETURN
END IF

IF (props(VM_HISO) + props(VM_HKIN) .LT. math%zero) THEN
  isok = math%no
  IF (PRESENT(msg)) msg = "softening is not supported"
END IF
END PROCEDURE obj_ValidateOwnProps

!----------------------------------------------------------------------------
!                                                           GetTotalOwnProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalOwnProps
ans = VONMISES_TOTAL_PROPS
END PROCEDURE obj_GetTotalOwnProps

!----------------------------------------------------------------------------
!                                                             GetOwnPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOwnPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetOwnPropName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (VM_SY)
  ans = "yieldStress"
CASE (VM_HISO)
  ans = "hardeningModulus"
CASE (VM_HKIN)
  ans = "kinematicHardeningModulus"
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetOwnPropName

!----------------------------------------------------------------------------
!                                                           GetTotalInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInternal
ans = VONMISES_TOTAL_INTERNAL
END PROCEDURE obj_GetTotalInternal

!----------------------------------------------------------------------------
!                                                            GetInternalName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInternalName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInternalName()"
#endif

CHARACTER(2), PARAMETER :: comp(6) = ["11", "22", "33", "12", "23", "13"]

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (1)
  ans = "equivalentPlasticStrain"
CASE (2:VONMISES_TOTAL_INTERNAL)
  ans = "backStress"//comp(indx - 1)
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInternalName

!----------------------------------------------------------------------------
!                                                       IsStressLikeInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsStressLikeInternal
ans = indx .GE. 2 .AND. indx .LE. VONMISES_TOTAL_INTERNAL
END PROCEDURE obj_IsStressLikeInternal

END SUBMODULE GetMethods
