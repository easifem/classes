!> author: Shion Shimizu
! date: 2026-11-25
! summary: Test models for the tests of
!   `AbstractAdditiveElastoPlasticModel_`
!
! This module is not a test. `runner.toml` compiles it into every test of
! this directory (`ExtraFileNames`).
!
! - `PlasticTestModel_` uses an elastic model. Its plastic parameters are
!   `[yieldStress]`, and the option `hardening = true` adds
!   `hardeningModulus`. Its `Update` caps the stress 11 at the yield
!   stress. It has one internal variable, `equivalentPlasticStrain`.
! - `OwnElasticTestModel_` has its own elasticity (`UsesElasticModel` is
!   false), with the parameters `[bulkModulus, shearModulus]`.
! - `VectorPlasticTestModel_` extends `PlasticTestModel_`: its plastic inputs
!   are `yieldStress` and `vector` (three values), for the plastic parameters
!   `[yieldStress, vector1, vector2, vector3]`.

MODULE PlasticTestModel_Class
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE
PRIVATE

PUBLIC :: PlasticTestModel_
PUBLIC :: OwnElasticTestModel_
PUBLIC :: VectorPlasticTestModel_

TYPE, EXTENDS(AbstractAdditiveElastoPlasticModel_) :: PlasticTestModel_
  LOGICAL(LGT) :: hasHardening = .FALSE.
  !! option `hardening`: a second plastic parameter, `hardeningModulus`
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOptionFromToml => &
    plastic_ImportPlasticOptionFromToml
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    plastic_GetTotalPlasticProps
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => &
    plastic_GetPlasticPropName
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlasticInputRequired => &
    plastic_IsPlasticInputRequired
  PROCEDURE, PUBLIC, PASS(obj) :: ValidatePlasticProps => &
    plastic_ValidatePlasticProps
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => plastic_GetTotalInternal
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => plastic_GetInternalName
  PROCEDURE, PUBLIC, PASS(obj) :: Update => plastic_Update
END TYPE PlasticTestModel_

TYPE, EXTENDS(AbstractAdditiveElastoPlasticModel_) :: OwnElasticTestModel_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: UsesElasticModel => own_UsesElasticModel
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    own_GetTotalPlasticProps
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => own_GetPlasticPropName
  PROCEDURE, PUBLIC, PASS(obj) :: GetReferenceElasticParam => &
    own_GetReferenceElasticParam
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangent => own_GetElasticTangent
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => own_GetTotalInternal
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => own_GetInternalName
  PROCEDURE, PUBLIC, PASS(obj) :: Update => own_Update
END TYPE OwnElasticTestModel_

TYPE, EXTENDS(PlasticTestModel_) :: VectorPlasticTestModel_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    vector_GetTotalPlasticProps
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => &
    vector_GetPlasticPropName
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticInputs => &
    vector_GetTotalPlasticInputs
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticInputName => &
    vector_GetPlasticInputName
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticInputSize => &
    vector_GetPlasticInputSize
END TYPE VectorPlasticTestModel_

CONTAINS

SUBROUTINE plastic_ImportPlasticOptionFromToml(obj, table)
  CLASS(PlasticTestModel_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B) :: origin, stat
  CALL GetValue(table=table, key="hardening", VALUE=obj%hasHardening, &
                default_value=.FALSE., origin=origin, stat=stat)
END SUBROUTINE plastic_ImportPlasticOptionFromToml

PURE FUNCTION plastic_GetTotalPlasticProps(obj) RESULT(ans)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 1
  IF (obj%hasHardening) ans = 2
END FUNCTION plastic_GetTotalPlasticProps

FUNCTION plastic_GetPlasticPropName(obj, indx) RESULT(ans)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  ans = ""
  IF (indx .EQ. 1) ans = "yieldStress"
  IF (indx .EQ. 2 .AND. obj%hasHardening) ans = "hardeningModulus"
END FUNCTION plastic_GetPlasticPropName

PURE FUNCTION plastic_IsPlasticInputRequired(obj, indx) RESULT(ans)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  LOGICAL(LGT) :: ans
  ans = indx .EQ. 1
END FUNCTION plastic_IsPlasticInputRequired

PURE SUBROUTINE plastic_ValidatePlasticProps(obj, props, isok, msg)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  LOGICAL(LGT), INTENT(OUT) :: isok
  CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
  isok = props(1) .GT. math%zero
  IF (.NOT. PRESENT(msg)) RETURN
  msg = ""
  IF (.NOT. isok) msg = "yieldStress should be positive"
END SUBROUTINE plastic_ValidatePlasticProps

PURE FUNCTION plastic_GetTotalInternal(obj) RESULT(ans)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 1
END FUNCTION plastic_GetTotalInternal

FUNCTION plastic_GetInternalName(obj, indx) RESULT(ans)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  ans = ""
  IF (indx .EQ. 1) ans = "equivalentPlasticStrain"
END FUNCTION plastic_GetInternalName

! the stress 11 is capped at the yield stress (arguments of Update)
! allow(too-many-arguments)
PURE SUBROUTINE plastic_Update(obj, props, strain0, strain, stress0, &
                               plasticStrain0, internal0, stress, &
                               plasticStrain, internal, D, info, ctx)
  CLASS(PlasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP), INTENT(IN) :: strain0(6)
  REAL(DFP), INTENT(IN) :: strain(6)
  REAL(DFP), INTENT(IN) :: stress0(6)
  REAL(DFP), INTENT(IN) :: plasticStrain0(:)
  REAL(DFP), INTENT(IN) :: internal0(:)
  REAL(DFP), INTENT(OUT) :: stress(6)
  REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
  REAL(DFP), INTENT(INOUT) :: internal(:)
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
  INTEGER(I4B), INTENT(OUT) :: info
  TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx

  REAL(DFP) :: Ce(6, 6), sy
  INTEGER(I4B) :: ne

  ne = obj%GetElasticPropsSize()
  sy = props(ne + 1)
  CALL obj%GetElasticTangent(props=props, Ce=Ce)
  stress = stress0 + MATMUL(Ce, strain - strain0)
  plasticStrain = plasticStrain0
  internal(1) = internal0(1)
  info = TypeInfinitesimalStrainModelOpt%elastic
  IF (ABS(stress(1)) .GT. sy) THEN
    stress(1) = SIGN(sy, stress(1))
    info = TypeInfinitesimalStrainModelOpt%plastic
  END IF
  IF (PRESENT(D)) D = Ce
END SUBROUTINE plastic_Update

PURE FUNCTION own_UsesElasticModel(obj) RESULT(ans)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  LOGICAL(LGT) :: ans
  ans = .FALSE.
END FUNCTION own_UsesElasticModel

PURE FUNCTION own_GetTotalPlasticProps(obj) RESULT(ans)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 2
END FUNCTION own_GetTotalPlasticProps

FUNCTION own_GetPlasticPropName(obj, indx) RESULT(ans)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  ans = ""
  IF (indx .EQ. 1) ans = "bulkModulus"
  IF (indx .EQ. 2) ans = "shearModulus"
END FUNCTION own_GetPlasticPropName

PURE SUBROUTINE own_GetReferenceElasticParam(obj, props, bulkModulus, &
                                             shearModulus)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP), INTENT(OUT) :: bulkModulus, shearModulus
  bulkModulus = props(1)
  shearModulus = props(2)
END SUBROUTINE own_GetReferenceElasticParam

PURE SUBROUTINE own_GetElasticTangent(obj, props, Ce)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
  TYPE(LinearElasticModel_) :: linear
  ! isotropic tangent of [K, G]
  CALL linear%GetElasticTangent(props=props(1:2), Ce=Ce)
END SUBROUTINE own_GetElasticTangent

PURE FUNCTION own_GetTotalInternal(obj) RESULT(ans)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 0
END FUNCTION own_GetTotalInternal

FUNCTION own_GetInternalName(obj, indx) RESULT(ans)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  ans = ""
END FUNCTION own_GetInternalName

! elastic update (arguments of Update)
! allow(too-many-arguments)
PURE SUBROUTINE own_Update(obj, props, strain0, strain, stress0, &
                           plasticStrain0, internal0, stress, &
                           plasticStrain, internal, D, info, ctx)
  CLASS(OwnElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP), INTENT(IN) :: strain0(6)
  REAL(DFP), INTENT(IN) :: strain(6)
  REAL(DFP), INTENT(IN) :: stress0(6)
  REAL(DFP), INTENT(IN) :: plasticStrain0(:)
  REAL(DFP), INTENT(IN) :: internal0(:)
  REAL(DFP), INTENT(OUT) :: stress(6)
  REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
  REAL(DFP), INTENT(INOUT) :: internal(:)
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
  INTEGER(I4B), INTENT(OUT) :: info
  TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx

  REAL(DFP) :: Ce(6, 6)

  CALL obj%GetElasticTangent(props=props, Ce=Ce)
  stress = stress0 + MATMUL(Ce, strain - strain0)
  IF (PRESENT(D)) D = Ce
  info = TypeInfinitesimalStrainModelOpt%elastic
END SUBROUTINE own_Update

! [yieldStress, vector1, vector2, vector3]
PURE FUNCTION vector_GetTotalPlasticProps(obj) RESULT(ans)
  CLASS(VectorPlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 4
END FUNCTION vector_GetTotalPlasticProps

FUNCTION vector_GetPlasticPropName(obj, indx) RESULT(ans)
  CLASS(VectorPlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(1), PARAMETER :: digit(3) = ["1", "2", "3"]
  SELECT CASE (indx)
  CASE (1)
    ans = "yieldStress"
  CASE (2:4)
    ans = "vector"//digit(indx - 1)
  CASE DEFAULT
    ans = ""
  END SELECT
END FUNCTION vector_GetPlasticPropName

! plastic inputs yieldStress and vector (three values)
PURE FUNCTION vector_GetTotalPlasticInputs(obj) RESULT(ans)
  CLASS(VectorPlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 2
END FUNCTION vector_GetTotalPlasticInputs

FUNCTION vector_GetPlasticInputName(obj, indx) RESULT(ans)
  CLASS(VectorPlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  SELECT CASE (indx)
  CASE (1)
    ans = "yieldStress"
  CASE (2)
    ans = "vector"
  CASE DEFAULT
    ans = ""
  END SELECT
END FUNCTION vector_GetPlasticInputName

PURE FUNCTION vector_GetPlasticInputSize(obj, indx) RESULT(ans)
  CLASS(VectorPlasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  INTEGER(I4B) :: ans
  SELECT CASE (indx)
  CASE (1)
    ans = 1
  CASE (2)
    ans = 3
  CASE DEFAULT
    ans = 0
  END SELECT
END FUNCTION vector_GetPlasticInputSize

END MODULE PlasticTestModel_Class
