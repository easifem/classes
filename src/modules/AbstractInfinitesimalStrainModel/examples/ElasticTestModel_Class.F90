!> author: Shion Shimizu
! date: 2026-11-23
! summary: A small linear elastic model for the tests of
!   `AbstractInfinitesimalStrainModel_`
!
! This module is not a test. `runner.toml` compiles it into every test of
! this directory (`ExtraFileNames`).
!
! `ElasticTestModel_` has the parameters `[bulkModulus, shearModulus]` and
! isotropic elasticity. It uses the free functions and a local
! `LinearElasticModel_` for the elastic methods that the contract defers.
! It has two internal variables, `equivalentPlasticStrain` and
! `backStress11`. `Update` carries them unchanged. They let the tests
! check the defaults of `AbstractInfinitesimalStrainModel_` for internal
! variables. The model is not plastic and has no yield function of its
! own.
!
! The option `extraParameter = true` in toml adds a third parameter named
! `extra`. The inputs are the defaults of the contract, one per parameter.
! `SetBulkShearModulus` writes the default parameters for the tests.
!
! `VectorTestModel_` extends it with three more parameters, `vector1` to
! `vector3`, which come from one input `vector` of three values. It keeps
! the default `PropsFromInput` of the contract.

MODULE ElasticTestModel_Class
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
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

PUBLIC :: ElasticTestModel_
PUBLIC :: VectorTestModel_

TYPE, EXTENDS(AbstractInfinitesimalStrainModel_) :: ElasticTestModel_
  LOGICAL(LGT) :: hasExtra = .FALSE.
  !! option `extraParameter`: the model has a third parameter, `extra`
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ImportOptionFromToml => &
    obj_ImportOptionFromToml
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalProps => obj_GetTotalProps
  PROCEDURE, PUBLIC, PASS(obj) :: GetPropName => obj_GetPropName
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => obj_GetTotalInternal
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => obj_GetInternalName
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangent => obj_GetElasticTangent
  PROCEDURE, PUBLIC, PASS(obj) :: GetReferenceElasticParam => &
    obj_GetReferenceElasticParam
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticParam => obj_GetElasticParam
  PROCEDURE, PUBLIC, PASS(obj) :: GetC => obj_GetC
  PROCEDURE, PUBLIC, PASS(obj) :: GetInvC => obj_GetInvC
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticityType => obj_GetElasticityType
  PROCEDURE, PUBLIC, PASS(obj) :: SetBulkShearModulus => &
    obj_SetBulkShearModulus
END TYPE ElasticTestModel_

TYPE, EXTENDS(ElasticTestModel_) :: VectorTestModel_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalProps => vector_GetTotalProps
  PROCEDURE, PUBLIC, PASS(obj) :: GetPropName => vector_GetPropName
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInputs => vector_GetTotalInputs
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputName => vector_GetInputName
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputSize => vector_GetInputSize
END TYPE VectorTestModel_

CONTAINS

! the option extraParameter
SUBROUTINE obj_ImportOptionFromToml(obj, table)
  CLASS(ElasticTestModel_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: origin, stat

  CALL GetValue(table=table, key="extraParameter", VALUE=obj%hasExtra, &
                default_value=.FALSE., origin=origin, stat=stat)
END SUBROUTINE obj_ImportOptionFromToml

PURE FUNCTION obj_GetTotalProps(obj) RESULT(ans)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 2
  IF (obj%hasExtra) ans = ans + 1
END FUNCTION obj_GetTotalProps

FUNCTION obj_GetPropName(obj, indx) RESULT(ans)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  SELECT CASE (indx)
  CASE (1)
    ans = "bulkModulus"
  CASE (2)
    ans = "shearModulus"
  CASE DEFAULT
    ans = ""
  END SELECT
  IF (obj%hasExtra .AND. indx .EQ. 3) ans = "extra"
END FUNCTION obj_GetPropName

PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 2
END FUNCTION obj_GetTotalInternal

FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  SELECT CASE (indx)
  CASE (1)
    ans = "equivalentPlasticStrain"
  CASE (2)
    ans = "backStress11"
  CASE DEFAULT
    ans = ""
  END SELECT
END FUNCTION obj_GetInternalName

! linear elastic update; the internal variables are carried unchanged (the
! arguments are those of the deferred interface Update)
! allow(too-many-arguments)
PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                           plasticStrain0, internal0, stress, &
                           plasticStrain, internal, D, info, ctx)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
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
  internal(1:2) = internal0(1:2)
  IF (PRESENT(D)) D = Ce
  info = TypeInfinitesimalStrainModelOpt%elastic
END SUBROUTINE obj_Update

PURE SUBROUTINE obj_GetElasticTangent(obj, props, Ce)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
  TYPE(LinearElasticModel_) :: linear
  ! isotropic tangent of [K, G]
  CALL linear%GetElasticTangent(props=props(1:2), Ce=Ce)
END SUBROUTINE obj_GetElasticTangent

PURE SUBROUTINE obj_GetReferenceElasticParam(obj, props, bulkModulus, &
                                             shearModulus)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(IN) :: props(:)
  REAL(DFP), INTENT(OUT) :: bulkModulus, shearModulus
  bulkModulus = props(1)
  shearModulus = props(2)
END SUBROUTINE obj_GetReferenceElasticParam

! default parameters [K, G, (extra)] for the tests
SUBROUTINE obj_SetBulkShearModulus(obj, bulkModulus, shearModulus)
  CLASS(ElasticTestModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: bulkModulus, shearModulus
  REAL(DFP), ALLOCATABLE :: props(:)
  CALL obj%ReallocateDefaultProps()
  props = obj%GetDefaultProps()
  props(1) = bulkModulus
  props(2) = shearModulus
  CALL obj%SetDefaultProps(props=props)
  CALL obj%SetIsInitiated(.TRUE.)
END SUBROUTINE obj_SetBulkShearModulus

! a linear elastic model of the default moduli and the plane flags
SUBROUTINE LocalLinear(obj, linear)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  TYPE(LinearElasticModel_), INTENT(INOUT) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)
  REAL(DFP) :: KK, GG
  props = obj%GetDefaultProps()
  KK = math%zero
  GG = math%zero
  IF (SIZE(props) .GE. 2) CALL obj%GetReferenceElasticParam(props, KK, GG)
  CALL linear%SetBulkShearModulus(bulkModulus=KK, shearModulus=GG)
  CALL linear%SetPlaneStrain(obj%isPlaneStrain())
  CALL linear%SetPlaneStress(obj%isPlaneStress())
END SUBROUTINE LocalLinear

! allow(too-many-arguments)
SUBROUTINE obj_GetElasticParam(obj, poissonRatio, shearModulus, lambda, &
                               youngsModulus, stiffnessPower, C, invC, &
                               nrowC, ncolC, nrowInvC, ncolInvC)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: poissonRatio, shearModulus, &
                                        lambda, youngsModulus, &
                                        stiffnessPower
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :), invC(:, :)
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowC, ncolC, nrowInvC, ncolInvC
  TYPE(LinearElasticModel_) :: linear
  CALL LocalLinear(obj, linear)
  CALL linear%GetElasticParam(poissonRatio=poissonRatio, &
                              shearModulus=shearModulus, lambda=lambda, &
                              youngsModulus=youngsModulus, &
                              stiffnessPower=stiffnessPower, C=C, &
                              invC=invC, nrowC=nrowC, ncolC=ncolC, &
                              nrowInvC=nrowInvC, ncolInvC=ncolInvC)
END SUBROUTINE obj_GetElasticParam

SUBROUTINE obj_GetC(obj, C, nrow, ncol)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(INOUT) :: C(:, :)
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  TYPE(LinearElasticModel_) :: linear
  CALL LocalLinear(obj, linear)
  CALL linear%GetC(C=C, nrow=nrow, ncol=ncol)
END SUBROUTINE obj_GetC

SUBROUTINE obj_GetInvC(obj, invC, nrow, ncol)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  REAL(DFP), INTENT(INOUT) :: invC(:, :)
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  TYPE(LinearElasticModel_) :: linear
  CALL LocalLinear(obj, linear)
  CALL linear%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
END SUBROUTINE obj_GetInvC

FUNCTION obj_GetElasticityType(obj) RESULT(ans)
  CLASS(ElasticTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  TYPE(LinearElasticModel_) :: linear
  ans = linear%GetElasticityType()
END FUNCTION obj_GetElasticityType

! [K, G, vector1, vector2, vector3]
PURE FUNCTION vector_GetTotalProps(obj) RESULT(ans)
  CLASS(VectorTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 5
END FUNCTION vector_GetTotalProps

FUNCTION vector_GetPropName(obj, indx) RESULT(ans)
  CLASS(VectorTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(1), PARAMETER :: digit(3) = ["1", "2", "3"]
  SELECT CASE (indx)
  CASE (1)
    ans = "bulkModulus"
  CASE (2)
    ans = "shearModulus"
  CASE (3:5)
    ans = "vector"//digit(indx - 2)
  CASE DEFAULT
    ans = ""
  END SELECT
END FUNCTION vector_GetPropName

! inputs bulkModulus, shearModulus and vector (three values)
PURE FUNCTION vector_GetTotalInputs(obj) RESULT(ans)
  CLASS(VectorTestModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 3
END FUNCTION vector_GetTotalInputs

FUNCTION vector_GetInputName(obj, indx) RESULT(ans)
  CLASS(VectorTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(:), ALLOCATABLE :: ans
  SELECT CASE (indx)
  CASE (1)
    ans = "bulkModulus"
  CASE (2)
    ans = "shearModulus"
  CASE (3)
    ans = "vector"
  CASE DEFAULT
    ans = ""
  END SELECT
END FUNCTION vector_GetInputName

PURE FUNCTION vector_GetInputSize(obj, indx) RESULT(ans)
  CLASS(VectorTestModel_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: indx
  INTEGER(I4B) :: ans
  SELECT CASE (indx)
  CASE (1:2)
    ans = 1
  CASE (3)
    ans = 3
  CASE DEFAULT
    ans = 0
  END SELECT
END FUNCTION vector_GetInputSize

END MODULE ElasticTestModel_Class
