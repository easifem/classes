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
! date: 2026-11-27
! summary: Get methods of AdditiveMohrCoulombModel_

SUBMODULE(AdditiveMohrCoulombModel_Class) GetMethods
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModelPlasticPropsFromInput
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE VoigtUtility, ONLY: VoigtSymEigen
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AdditiveMohrCoulombModel_Class@GetMethods"
#endif

REAL(DFP), PARAMETER :: angleTol = 1.0E-12_DFP
!! tolerance of the angles in radian

CONTAINS

!----------------------------------------------------------------------------
!                                                      IsPlasticInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsPlasticInputRequired
ans = indx .EQ. MC_C .OR. indx .EQ. MC_PHI
END PROCEDURE obj_IsPlasticInputRequired

!----------------------------------------------------------------------------
!                                                       PlasticPropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PlasticPropsFromInput
CALL AbstractAdditiveElastoPlasticModelPlasticPropsFromInput( &
  obj=obj, vals=vals, isGiven=isGiven, props=props, isok=isok, msg=msg)

! associative flow if dilatancyAngle is not given
IF (.NOT. isGiven(MC_PSI)) props(MC_PSI) = props(MC_PHI)
END PROCEDURE obj_PlasticPropsFromInput

!----------------------------------------------------------------------------
!                                                        ValidatePlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidatePlasticProps
REAL(DFP) :: phi, psi
CHARACTER(:), ALLOCATABLE :: reason

reason = ""
phi = props(MC_PHI) * deg2rad
psi = props(MC_PSI) * deg2rad

! the bound of the friction angle in degree, exact
isok = phi .GE. math%zero .AND. props(MC_PHI) .LT. 90.0_DFP
isok = isok .AND. psi .GE. math%zero .AND. psi .LE. phi + angleTol
isok = isok .AND. props(MC_C) .GE. math%zero

IF (.NOT. isok) THEN
  reason = "0 <= dilatancyAngle <= frictionAngle < 90 and cohesion >= 0 "// &
           "are needed"
END IF

IF (PRESENT(msg)) msg = reason
END PROCEDURE obj_ValidatePlasticProps

!----------------------------------------------------------------------------
!                                                          IsTangentSymmetric
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsTangentSymmetric
INTEGER(I4B) :: ne

ne = obj%GetElasticPropsSize()
ans = ABS(props(ne + MC_PSI) * deg2rad - &
          props(ne + MC_PHI) * deg2rad) .LE. angleTol
END PROCEDURE obj_IsTangentSymmetric

!----------------------------------------------------------------------------
!                                                        GetTotalPlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPlasticProps
ans = MC_TOTAL_PROPS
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
CASE (MC_C)
  ans = "cohesion"
CASE (MC_H)
  ans = "cohesionHardeningModulus"
CASE (MC_PHI)
  ans = "frictionAngle"
CASE (MC_PSI)
  ans = "dilatancyAngle"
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
ans = MC_TOTAL_INTERNAL
END PROCEDURE obj_GetTotalInternal

!----------------------------------------------------------------------------
!                                                             GetInternalName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInternalName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInternalName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (1)
  ans = "equivalentPlasticStrain"
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInternalName

!----------------------------------------------------------------------------
!                                                            GetYieldFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetYieldFunction
REAL(DFP) :: s(3), vecs(3, 3), c, phi
INTEGER(I4B) :: ne

ne = obj%GetElasticPropsSize()
CALL VoigtSymEigen(stress, s, vecs)
c = props(ne + MC_C) + props(ne + MC_H) * internal(1)
phi = props(ne + MC_PHI) * deg2rad
ans = (s(1) - s(3)) + (s(1) + s(3)) * SIN(phi) - &
      math%two * c * COS(phi)
END PROCEDURE obj_GetYieldFunction

END SUBMODULE GetMethods
