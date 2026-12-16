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
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtStressNorm
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AdditiveVonMisesModel_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                      IsPlasticInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsPlasticInputRequired
ans = indx .EQ. VM_SY
END PROCEDURE obj_IsPlasticInputRequired

!----------------------------------------------------------------------------
!                                                        ValidatePlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidatePlasticProps
CHARACTER(:), ALLOCATABLE :: reason

reason = ""
isok = props(VM_SY) .GT. math%zero
IF (.NOT. isok) THEN
  reason = "yieldStress should be positive"
ELSE IF (props(VM_HISO) + props(VM_HKIN) .LT. math%zero) THEN
  isok = math%no
  reason = "softening is not supported"
END IF

IF (PRESENT(msg)) msg = reason
END PROCEDURE obj_ValidatePlasticProps

!----------------------------------------------------------------------------
!                                                        GetTotalPlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPlasticProps
ans = VONMISES_TOTAL_PROPS
END PROCEDURE obj_GetTotalPlasticProps

!----------------------------------------------------------------------------
!                                                          GetPlasticPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPlasticPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPlasticPropName()"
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
END PROCEDURE obj_GetPlasticPropName

!----------------------------------------------------------------------------
!                                                            GetTotalInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInternal
ans = VONMISES_TOTAL_INTERNAL
END PROCEDURE obj_GetTotalInternal

!----------------------------------------------------------------------------
!                                                             GetInternalName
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
!                                                        IsStressLikeInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsStressLikeInternal
ans = indx .GE. 2 .AND. indx .LE. VONMISES_TOTAL_INTERNAL
END PROCEDURE obj_IsStressLikeInternal

!----------------------------------------------------------------------------
!                                                            GetYieldFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetYieldFunction
REAL(DFP) :: xi(6)
INTEGER(I4B) :: ne

ne = obj%GetElasticPropsSize()
xi = VoigtDev(stress) - internal(2:7)
ans = VoigtStressNorm(xi) - math%sqrt_two_by_three * (props(ne + VM_SY) + &
                                                     props(ne + VM_HISO) * &
                                                     internal(1))
END PROCEDURE obj_GetYieldFunction

END SUBMODULE GetMethods
