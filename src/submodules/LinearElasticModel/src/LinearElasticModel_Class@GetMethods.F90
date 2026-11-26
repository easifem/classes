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
! date: 2026-11-25
! summary: Get methods of LinearElasticModel_

SUBMODULE(LinearElasticModel_Class) GetMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinearElasticModel_Class@GetMethods"
#endif

INTEGER(I4B), PARAMETER :: inPlane(3) = [1, 2, 4]
!! in-plane components [11, 22, 12] of a 3D Voigt vector

CONTAINS

!----------------------------------------------------------------------------
!                                                               GetTotalProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalProps
ans = TypeElasticityOpt%nIsotropicProps
END PROCEDURE obj_GetTotalProps

!----------------------------------------------------------------------------
!                                                                 GetPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPropName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (1)
  ans = "bulkModulus"
CASE (2)
  ans = "shearModulus"
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPropName

!----------------------------------------------------------------------------
!                                                              GetTotalInputs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInputs
ans = TypeElasticityOpt%nIsotropicInput
END PROCEDURE obj_GetTotalInputs

!----------------------------------------------------------------------------
!                                                                GetInputName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInputName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (1)
  ans = "youngsModulus"
CASE (2)
  ans = "poissonRatio"
CASE (3)
  ans = "bulkModulus"
CASE (4)
  ans = "shearModulus"
CASE (5)
  ans = "lambda"
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInputName

!----------------------------------------------------------------------------
!                                                                 IsInputUsed
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputUsed
INTEGER(I4B) :: ii, ngiven

ans = math%no
IF (indx .LT. 1 .OR. indx .GT. MIN(SIZE(isGiven), &
                                   TypeElasticityOpt%nIsotropicInput)) RETURN
IF (.NOT. isGiven(indx)) RETURN

! BulkShearFromInput reads the first two given constants
ngiven = COUNT(isGiven(1:indx))
ans = ngiven .LE. 2
END PROCEDURE obj_IsInputUsed

!----------------------------------------------------------------------------
!                                                              PropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PropsFromInput
INTEGER(I4B) :: ne

ne = TypeElasticityOpt%nIsotropicInput

CALL BulkShearFromInput( &
  vals=vals(1:ne), isGiven=isGiven(1:ne), &
  bulkModulus=props(TypeElasticityOpt%indxBulkModulus), &
  shearModulus=props(TypeElasticityOpt%indxShearModulus), isok=isok)

IF (.NOT. PRESENT(msg)) RETURN
msg = ""

IF (.NOT. isok) THEN
  msg = "two of youngsModulus, poissonRatio, bulkModulus, shearModulus "// &
        "and lambda are needed, with a positive bulk and shear modulus"
END IF
END PROCEDURE obj_PropsFromInput

!----------------------------------------------------------------------------
!                                                    GetReferenceElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetReferenceElasticParam
bulkModulus = props(TypeElasticityOpt%indxBulkModulus)
shearModulus = props(TypeElasticityOpt%indxShearModulus)
END PROCEDURE obj_GetReferenceElasticParam

!----------------------------------------------------------------------------
!                                                           GetElasticTangent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangent
Ce = IsotropicElasticTangent( &
     bulkModulus=props(TypeElasticityOpt%indxBulkModulus), &
     shearModulus=props(TypeElasticityOpt%indxShearModulus))
END PROCEDURE obj_GetElasticTangent

!----------------------------------------------------------------------------
!                                                        GetElasticCompliance
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticCompliance
invCe = IsotropicElasticCompliance( &
        bulkModulus=props(TypeElasticityOpt%indxBulkModulus), &
        shearModulus=props(TypeElasticityOpt%indxShearModulus))
END PROCEDURE obj_GetElasticCompliance

!----------------------------------------------------------------------------
!                                                                      Update
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Update
REAL(DFP) :: Ce(6, 6)

CALL obj%GetElasticTangent(props=props, Ce=Ce)
stress = stress0 + MATMUL(Ce, strain - strain0)
IF (PRESENT(D)) D = Ce
info = TypeInfinitesimalStrainModelOpt%elastic
END PROCEDURE obj_Update

!----------------------------------------------------------------------------
!                                                             GetElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElasticParam()"
#endif

INTEGER(I4B) :: nrow, ncol
REAL(DFP) :: KK, GG, EE, nu

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetDefaultElastic(obj=obj, KK=KK, GG=GG, EE=EE, nu=nu)

IF (PRESENT(poissonRatio)) poissonRatio = nu
IF (PRESENT(shearModulus)) shearModulus = GG
IF (PRESENT(lambda)) lambda = KK - math%two * GG / math%three
IF (PRESENT(youngsModulus)) youngsModulus = EE
IF (PRESENT(stiffnessPower)) stiffnessPower = math%zero

IF (PRESENT(C)) THEN
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  IF (PRESENT(nrowC)) nrowC = nrow
  IF (PRESENT(ncolC)) ncolC = ncol
END IF

IF (PRESENT(invC)) THEN
  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  IF (PRESENT(nrowInvC)) nrowInvC = nrow
  IF (PRESENT(ncolInvC)) ncolInvC = ncol
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElasticParam

!----------------------------------------------------------------------------
!                                                                        GetC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetC()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: KK, GG, EE, nu, Ce(6, 6)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isPlaneStrain() .AND. obj%isPlaneStress())
CALL AssertError1(isok, myName, &
                  "plane strain and plane stress are both set.")
#endif

CALL GetDefaultElastic(obj=obj, KK=KK, GG=GG, EE=EE, nu=nu)

IF (obj%isPlaneStrain()) THEN
  nrow = 3
  ncol = 3
  Ce = IsotropicElasticTangent(bulkModulus=KK, shearModulus=GG)
  C(1:3, 1:3) = Ce(inPlane, inPlane)
ELSE IF (obj%isPlaneStress()) THEN
  nrow = 3
  ncol = 3
  C(1:3, 1:3) = math%zero
  C(1, 1) = EE / (math%one - nu * nu)
  C(2, 2) = C(1, 1)
  C(1, 2) = nu * C(1, 1)
  C(2, 1) = C(1, 2)
  C(3, 3) = GG
ELSE
  nrow = 6
  ncol = 6
  C(1:6, 1:6) = IsotropicElasticTangent(bulkModulus=KK, shearModulus=GG)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetC

!----------------------------------------------------------------------------
!                                                                     GetInvC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInvC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInvC()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: KK, GG, EE, nu, invCe(6, 6)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isPlaneStrain() .AND. obj%isPlaneStress())
CALL AssertError1(isok, myName, &
                  "plane strain and plane stress are both set.")
#endif

CALL GetDefaultElastic(obj=obj, KK=KK, GG=GG, EE=EE, nu=nu)

IF (obj%isPlaneStress()) THEN
  nrow = 3
  ncol = 3
  invCe = IsotropicElasticCompliance(bulkModulus=KK, shearModulus=GG)
  invC(1:3, 1:3) = invCe(inPlane, inPlane)
ELSE IF (obj%isPlaneStrain()) THEN
  ! inverse of the plane strain tangent
  nrow = 3
  ncol = 3
  invC(1:3, 1:3) = math%zero
  invC(1, 1) = (math%one - nu * nu) / EE
  invC(2, 2) = invC(1, 1)
  invC(1, 2) = -nu * (math%one + nu) / EE
  invC(2, 1) = invC(1, 2)
  invC(3, 3) = math%one / GG
ELSE
  nrow = 6
  ncol = 6
  invC(1:6, 1:6) = IsotropicElasticCompliance(bulkModulus=KK, &
                                              shearModulus=GG)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInvC

!----------------------------------------------------------------------------
!                                                           GetElasticityType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticityType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElasticityType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = TypeElasticityOpt%isotropic

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElasticityType

!----------------------------------------------------------------------------
!                                                           GetDefaultElastic
!----------------------------------------------------------------------------

!> Isotropic elastic constants of the default parameters: the reference
! bulk modulus `KK` and shear modulus `GG`, Young's modulus `EE` and
! Poisson's ratio `nu`. All are zero if the default parameters are not
! set.

SUBROUTINE GetDefaultElastic(obj, KK, GG, EE, nu)
  CLASS(LinearElasticModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(OUT) :: KK, GG, EE, nu

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetDefaultElastic()"
#endif

  LOGICAL(LGT) :: isok
  REAL(DFP), ALLOCATABLE :: props(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  KK = math%zero
  GG = math%zero
  EE = math%zero
  nu = math%zero

  props = obj%GetDefaultProps()
  isok = SIZE(props) .EQ. obj%GetTotalProps()

  IF (isok) THEN
    CALL obj%GetReferenceElasticParam(props=props, &
                                      bulkModulus=KK, shearModulus=GG)
    EE = 9.0_DFP * KK * GG / (math%three * KK + GG)
    nu = (math%three * KK - math%two * GG) / &
         (math%two * (math%three * KK + GG))
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE GetDefaultElastic

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
