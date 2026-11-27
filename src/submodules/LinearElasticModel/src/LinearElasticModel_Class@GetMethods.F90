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
USE GlobalData, ONLY: VoigtFormPlaneStress
USE InvUtility, ONLY: Inv
USE MaterialJacobian_Method, ONLY: ReduceVoigtTangent_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinearElasticModel_Class@GetMethods"
#endif

INTEGER(I4B), PARAMETER :: inPlane(3) = [1, 2, 4]
!! in-plane components [11, 22, 12] of a 3D Voigt vector

INTEGER(I4B), PARAMETER :: orthotropicInputSize = 3
!! number of values of each orthotropic input
INTEGER(I4B), PARAMETER :: transIsotropicInputSize(3) = [2, 2, 1]
!! number of values of each transversely isotropic input
INTEGER(I4B), PARAMETER :: anisotropicInputSize = 36
!! number of values of the input stiffness, a 6x6 matrix

CHARACTER(*), PARAMETER :: isotropicPropName(2) = &
                           [CHARACTER(12) :: "bulkModulus", "shearModulus"]
CHARACTER(*), PARAMETER :: orthotropicPropName(9) = &
                           [CHARACTER(14) :: "youngsModulusX", &
                            "youngsModulusY", "youngsModulusZ", &
                            "poissonRatioXY", "poissonRatioXZ", &
                            "poissonRatioYZ", "shearModulusXY", &
                            "shearModulusXZ", "shearModulusYZ"]
CHARACTER(*), PARAMETER :: transIsotropicPropName(5) = &
                           [CHARACTER(23) :: "youngsModulusPlane", &
                            "youngsModulusNormal", "poissonRatioPlane", &
                            "poissonRatioPlaneNormal", &
                            "shearModulusPlaneNormal"]
CHARACTER(*), PARAMETER :: isotropicInputName(5) = &
                           [CHARACTER(13) :: "youngsModulus", &
                            "poissonRatio", "bulkModulus", &
                            "shearModulus", "lambda"]
CHARACTER(*), PARAMETER :: symmetryInputName(3) = &
                           [CHARACTER(13) :: "youngsModulus", &
                            "poissonRatio", "shearModulus"]
!! inputs of orthotropic and transversely isotropic elasticity
CHARACTER(*), PARAMETER :: anisotropicInputName(1) = ["stiffness"]

CONTAINS

!----------------------------------------------------------------------------
!                                                               GetTotalProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalProps
SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  ans = TypeElasticityOpt%nIsotropicProps
CASE (TypeElasticityOpt%orthotropic)
  ans = TypeElasticityOpt%nOrthotropicProps
CASE (TypeElasticityOpt%transIsotropic)
  ans = TypeElasticityOpt%nTransIsotropicProps
CASE (TypeElasticityOpt%anisotropic)
  ans = TypeElasticityOpt%nAnisotropicProps
CASE DEFAULT
  ans = math%zero_i
END SELECT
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

SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  ans = NameOf(isotropicPropName, indx)
CASE (TypeElasticityOpt%orthotropic)
  ans = NameOf(orthotropicPropName, indx)
CASE (TypeElasticityOpt%transIsotropic)
  ans = NameOf(transIsotropicPropName, indx)
CASE (TypeElasticityOpt%anisotropic)
  ans = AnisotropicPropName(indx)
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
SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  ans = SIZE(isotropicInputName)
CASE (TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic)
  ans = SIZE(symmetryInputName)
CASE (TypeElasticityOpt%anisotropic)
  ans = SIZE(anisotropicInputName)
CASE DEFAULT
  ans = math%zero_i
END SELECT
END PROCEDURE obj_GetTotalInputs

!----------------------------------------------------------------------------
!                                                                GetInputSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputSize
ans = math%zero_i
IF (indx .LT. 1 .OR. indx .GT. obj%GetTotalInputs()) RETURN

SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%orthotropic)
  ans = orthotropicInputSize
CASE (TypeElasticityOpt%transIsotropic)
  ans = transIsotropicInputSize(indx)
CASE (TypeElasticityOpt%anisotropic)
  ans = anisotropicInputSize
CASE DEFAULT
  ans = math%one_i
END SELECT
END PROCEDURE obj_GetInputSize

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

SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  ans = NameOf(isotropicInputName, indx)
CASE (TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic)
  ans = NameOf(symmetryInputName, indx)
CASE (TypeElasticityOpt%anisotropic)
  ans = NameOf(anisotropicInputName, indx)
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInputName

!----------------------------------------------------------------------------
!                                                             IsInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputRequired
ans = obj%elasticityType .NE. TypeElasticityOpt%isotropic
IF (ans) ans = indx .GE. 1 .AND. indx .LE. obj%GetTotalInputs()
END PROCEDURE obj_IsInputRequired

!----------------------------------------------------------------------------
!                                                                 IsInputUsed
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputUsed
INTEGER(I4B) :: ngiven

ans = math%no
IF (indx .LT. 1 .OR. indx .GT. MIN(SIZE(isGiven), &
                                   obj%GetTotalInputs())) RETURN
IF (.NOT. isGiven(indx)) RETURN

! the other types read every given input
ans = math%yes
IF (obj%elasticityType .NE. TypeElasticityOpt%isotropic) RETURN

! BulkShearFromInput reads the first two given constants
ngiven = COUNT(isGiven(1:indx))
ans = ngiven .LE. 2
END PROCEDURE obj_IsInputUsed

!----------------------------------------------------------------------------
!                                                              PropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PropsFromInput
INTEGER(I4B) :: ne, np
CHARACTER(:), ALLOCATABLE :: reason

reason = ""

SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic)
  ne = TypeElasticityOpt%nIsotropicInput
  CALL BulkShearFromInput( &
    vals=vals(1:ne), isGiven=isGiven(1:ne), &
    bulkModulus=props(TypeElasticityOpt%indxBulkModulus), &
    shearModulus=props(TypeElasticityOpt%indxShearModulus), isok=isok)
  IF (.NOT. isok) THEN
    reason = "two of youngsModulus, poissonRatio, bulkModulus, "// &
             "shearModulus and lambda are needed, with a positive bulk "// &
             "and shear modulus"
  END IF

CASE (TypeElasticityOpt%orthotropic, TypeElasticityOpt%transIsotropic)
  ! the values of the inputs in order are the parameters
  np = obj%GetTotalProps()
  props(1:np) = math%zero
  isok = ALL(isGiven(1:obj%GetTotalInputs()))
  IF (isok) THEN
    props(1:np) = vals(1:np)
  ELSE
    reason = "youngsModulus, poissonRatio and shearModulus are needed"
  END IF

CASE (TypeElasticityOpt%anisotropic)
  CALL AnisotropicProps(vals=vals, isGiven=isGiven, props=props, &
                        isok=isok, reason=reason)

CASE DEFAULT
  isok = math%no
  reason = "the elasticity type is not known"
END SELECT

IF (PRESENT(msg)) msg = reason
END PROCEDURE obj_PropsFromInput

!----------------------------------------------------------------------------
!                                                               ValidateModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateModel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ValidateModel()"
#endif

CHARACTER(:), ALLOCATABLE :: reason

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

reason = ""

SELECT CASE (obj%elasticityType)
CASE (TypeElasticityOpt%isotropic, TypeElasticityOpt%orthotropic, &
      TypeElasticityOpt%anisotropic)
  ! nothing to check
CASE (TypeElasticityOpt%transIsotropic)
  IF (obj%symmetryAxis .LT. math%one_i .OR. &
      obj%symmetryAxis .GT. math%three_i) THEN
    reason = "transversely isotropic elasticity needs symmetryAxis = "// &
             "x, y or z"
  END IF
CASE DEFAULT
  reason = "the elasticity type is not known; elasticity should be "// &
           "isotropic, orthotropic, transverselyIsotropic or anisotropic"
END SELECT

isok = LEN(reason) .EQ. 0
IF (PRESENT(msg)) msg = reason

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ValidateModel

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

REAL(DFP) :: Ce(6, 6)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isPlaneStrain() .AND. obj%isPlaneStress())
CALL AssertError1(isok, myName, &
                  "plane strain and plane stress are both set.")
#endif

CALL GetDefaultMatrix(obj=obj, Ce=Ce)

IF (obj%isPlaneStrain()) THEN
  nrow = 3
  ncol = 3
  C(1:3, 1:3) = Ce(inPlane, inPlane)
ELSE IF (obj%isPlaneStress()) THEN
  CALL ReduceVoigtTangent_(C=Ce, voigtForm=VoigtFormPlaneStress, ans=C, &
                           nrow=nrow, ncol=ncol)
ELSE
  nrow = 6
  ncol = 6
  C(1:6, 1:6) = Ce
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

REAL(DFP) :: Ce(6, 6), Se(6, 6)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isPlaneStrain() .AND. obj%isPlaneStress())
CALL AssertError1(isok, myName, &
                  "plane strain and plane stress are both set.")
#endif

! plane strain inverts the plane strain tangent; the other cases take
! the compliance
IF (obj%isPlaneStrain()) THEN
  CALL GetDefaultMatrix(obj=obj, Ce=Ce)
ELSE
  CALL GetDefaultMatrix(obj=obj, Se=Se)
END IF

IF (obj%isPlaneStress()) THEN
  nrow = 3
  ncol = 3
  invC(1:3, 1:3) = Se(inPlane, inPlane)
ELSE IF (obj%isPlaneStrain()) THEN
  nrow = 3
  ncol = 3
  CALL Inv(invA=invC(1:3, 1:3), A=Ce(inPlane, inPlane))
ELSE
  nrow = 6
  ncol = 6
  invC(1:6, 1:6) = Se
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
ans = obj%elasticityType
END PROCEDURE obj_GetElasticityType

!----------------------------------------------------------------------------
!                                                          BulkShearFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE BulkShearFromInput
INTEGER(I4B) :: ii, jj, ngiven
INTEGER(I4B) :: idx(2)

bulkModulus = math%zero
shearModulus = math%zero
isok = .FALSE.

ngiven = 0
idx = 0
ii_loop: DO ii = 1, TypeElasticityOpt%nIsotropicInput
  IF (.NOT. isGiven(ii)) CYCLE ii_loop
  ngiven = ngiven + 1
  IF (ngiven .LE. 2) idx(ngiven) = ii
END DO ii_loop

! the first two given constants are used
IF (ngiven .LT. 2) RETURN

ii = idx(1)
jj = idx(2)
IF (ii .EQ. 1) THEN
  CALL FromYoungsModulus(vals(1), jj, vals(jj), bulkModulus, shearModulus)
ELSE
  CALL FromOtherPair(vals, ii, jj, bulkModulus, shearModulus)
END IF

isok = bulkModulus .GT. math%zero .AND. shearModulus .GT. math%zero
END PROCEDURE BulkShearFromInput

!----------------------------------------------------------------------------
!                                                           FromYoungsModulus
!----------------------------------------------------------------------------

!> Bulk and shear modulus from Young's modulus `EE` and the input `jj` of
! [[LinearElasticModel_:GetInputName]]: 2 `poissonRatio`, 3 `bulkModulus`,
! 4 `shearModulus`, 5 `lambda`

PURE SUBROUTINE FromYoungsModulus(EE, jj, vj, KK, GG)
  REAL(DFP), INTENT(IN) :: EE
  INTEGER(I4B), INTENT(IN) :: jj
  REAL(DFP), INTENT(IN) :: vj
  REAL(DFP), INTENT(OUT) :: KK, GG
  REAL(DFP) :: rr

  SELECT CASE (jj)
  CASE (2)
    ! poissonRatio
    GG = EE / (math%two * (math%one + vj))
    KK = EE / (math%three * (math%one - math%two * vj))
  CASE (3)
    KK = vj
    GG = math%three * KK * EE / (math%nine * KK - EE)
  CASE (4)
    GG = vj
    KK = EE * GG / (math%three * (math%three * GG - EE))
  CASE (5)
    rr = SQRT(EE**2 + math%nine * vj**2 + math%two * EE * vj)
    KK = (EE + math%three * vj + rr) / math%six
    GG = (EE - math%three * vj + rr) / math%four
  CASE DEFAULT
    KK = math%zero
    GG = math%zero
  END SELECT
END SUBROUTINE FromYoungsModulus

!----------------------------------------------------------------------------
!                                                               FromOtherPair
!----------------------------------------------------------------------------

!> Bulk and shear modulus from the inputs `ii` < `jj` of
! [[LinearElasticModel_:GetInputName]]: 2 `poissonRatio`, 3 `bulkModulus`,
! 4 `shearModulus`, 5 `lambda`; `vals` are their values

PURE SUBROUTINE FromOtherPair(vals, ii, jj, KK, GG)
  REAL(DFP), INTENT(IN) :: vals(:)
  INTEGER(I4B), INTENT(IN) :: ii, jj
  REAL(DFP), INTENT(OUT) :: KK, GG
  REAL(DFP) :: vi, vj

  vi = vals(ii)
  vj = vals(jj)
  KK = math%zero
  GG = math%zero

  SELECT CASE (10 * ii + jj)
  CASE (23)
    ! poissonRatio, bulkModulus
    KK = vj
    GG = math%three * KK * (math%one - math%two * vi) / &
         (math%two * (math%one + vi))
  CASE (24)
    ! poissonRatio, shearModulus
    GG = vj
    KK = math%two * GG * (math%one + vi) / &
         (math%three * (math%one - math%two * vi))
  CASE (25)
    ! poissonRatio, lambda
    GG = vj * (math%one - math%two * vi) / (math%two * vi)
    KK = vj * (math%one + vi) / (math%three * vi)
  CASE (34)
    ! bulkModulus, shearModulus
    KK = vi
    GG = vj
  CASE (35)
    ! bulkModulus, lambda
    KK = vi
    GG = 1.5_DFP * (vi - vj)
  CASE (45)
    ! shearModulus, lambda
    GG = vi
    KK = vj + math%two * vi / math%three
  CASE DEFAULT
    KK = math%zero
  END SELECT
END SUBROUTINE FromOtherPair

!----------------------------------------------------------------------------
!                                                                      NameOf
!----------------------------------------------------------------------------

!> Name `indx` of the list `names`, empty if `indx` is out of range

PURE FUNCTION NameOf(names, indx) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: names(:)
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans

  ans = ""
  IF (indx .GE. 1 .AND. indx .LE. SIZE(names)) ans = TRIM(names(indx))
END FUNCTION NameOf

!----------------------------------------------------------------------------
!                                                         AnisotropicPropName
!----------------------------------------------------------------------------

!> Name `stiffnessIJ` of the anisotropic parameter `indx`, the entry
! `(I, J)` of the tangent; empty if `indx` is out of range

PURE FUNCTION AnisotropicPropName(indx) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans

  CHARACTER(*), PARAMETER :: digit = "123456"
  INTEGER(I4B) :: ii, jj

  ans = ""
  IF (indx .LT. 1 .OR. indx .GT. SIZE(anisoRow)) RETURN

  ii = anisoRow(indx)
  jj = anisoCol(indx)
  ans = "stiffness"//digit(ii:ii)//digit(jj:jj)
END FUNCTION AnisotropicPropName

!----------------------------------------------------------------------------
!                                                            AnisotropicProps
!----------------------------------------------------------------------------

!> Anisotropic parameters, the upper triangle of the input stiffness (the
! lower triangle is not read); `isok` is false if the stiffness is not
! given

PURE SUBROUTINE AnisotropicProps(vals, isGiven, props, isok, reason)
  REAL(DFP), INTENT(IN) :: vals(:)
  LOGICAL(LGT), INTENT(IN) :: isGiven(:)
  REAL(DFP), INTENT(INOUT) :: props(:)
  LOGICAL(LGT), INTENT(OUT) :: isok
  CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: reason

  REAL(DFP) :: stiffness(6, 6)
  INTEGER(I4B) :: kk

  props(1:SIZE(anisoRow)) = math%zero

  isok = isGiven(1)
  IF (.NOT. isok) THEN
    reason = "stiffness is needed"
    RETURN
  END IF

  stiffness = RESHAPE(vals(1:anisotropicInputSize), [6, 6])

  DO kk = 1, SIZE(anisoRow)
    props(kk) = stiffness(anisoRow(kk), anisoCol(kk))
  END DO
END SUBROUTINE AnisotropicProps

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

  CALL GetDefaultPropsIfSet(obj=obj, props=props, isok=isok)

  IF (isok) THEN
    CALL obj%GetReferenceElasticParam(props=props, &
                                      bulkModulus=KK, shearModulus=GG)
    EE = math%nine * KK * GG / (math%three * KK + GG)
    nu = (math%three * KK - math%two * GG) / &
         (math%two * (math%three * KK + GG))
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE GetDefaultElastic

!----------------------------------------------------------------------------
!                                                            GetDefaultMatrix
!----------------------------------------------------------------------------

!> 3D elastic tangent `Ce` and compliance `Se` of the default parameters,
! each if present; zero if the default parameters are not set

SUBROUTINE GetDefaultMatrix(obj, Ce, Se)
  CLASS(LinearElasticModel_), INTENT(IN) :: obj
  REAL(DFP), OPTIONAL, INTENT(OUT) :: Ce(6, 6), Se(6, 6)

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetDefaultMatrix()"
#endif

  LOGICAL(LGT) :: isok
  REAL(DFP), ALLOCATABLE :: props(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetDefaultPropsIfSet(obj=obj, props=props, isok=isok)

  IF (PRESENT(Ce)) THEN
    Ce = math%zero
    IF (isok) CALL obj%GetElasticTangent(props=props, Ce=Ce)
  END IF

  IF (PRESENT(Se)) THEN
    Se = math%zero
    IF (isok) CALL obj%GetElasticCompliance(props=props, invCe=Se)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE GetDefaultMatrix

!----------------------------------------------------------------------------
!                                                        GetDefaultPropsIfSet
!----------------------------------------------------------------------------

!> Default parameters; `isok` is false if they are not set (their size is
! not GetTotalProps)

SUBROUTINE GetDefaultPropsIfSet(obj, props, isok)
  CLASS(LinearElasticModel_), INTENT(IN) :: obj
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: props(:)
  LOGICAL(LGT), INTENT(OUT) :: isok

  props = obj%GetDefaultProps()
  isok = SIZE(props) .EQ. obj%GetTotalProps()
END SUBROUTINE GetDefaultPropsIfSet

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
