!> author: Shion Shimizu
! date: 2026-11-23
! summary: Stress update of a small strain model
!
! The test model is linear elastic and carries its internal
! variables. It has no plastic strain, so the plastic strain
! arguments have size 0. The context ctx is optional.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: stress, internal variables, tangent and info, with ctx
BLOCK
  TYPE(ElasticTestModel_) :: obj
  TYPE(MaterialPointContext_) :: ctx
  REAL(DFP) :: props(2), strain0(6), strain(6), stress0(6), stress(6), &
               pl0(0), pl(0), q0(2), q(2), D(6, 6), Ce(6, 6)
  INTEGER(I4B) :: info

  props = [100.0_DFP, 60.0_DFP]
  strain0 = math%zero
  strain = math%zero
  strain(1) = 1.0E-3_DFP
  stress0 = math%zero
  q0 = [0.1_DFP, 0.2_DFP]
  q = math%zero
  ctx%time = math%one
  ctx%timeIncrement = 0.1_DFP

  CALL obj%Update(props=props, strain0=strain0, strain=strain, &
                  stress0=stress0, plasticStrain0=pl0, internal0=q0, &
                  stress=stress, plasticStrain=pl, internal=q, D=D, &
                  info=info, ctx=ctx)
  CALL obj%GetElasticTangent(props=props, Ce=Ce)

  CALL OK(ABS(stress(1) - 0.18_DFP) .LT. tol .AND. &
          ABS(stress(2) - 0.06_DFP) .LT. tol .AND. &
          ABS(stress(4)) .LT. tol, "Update: stress = Ce strain")
  CALL OK(MAXVAL(ABS(q - q0)) .LT. tol, "Update: internal variables")
  CALL OK(MAXVAL(ABS(D - Ce)) .LT. tol, "Update: tangent")
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic, "Update: info")
END BLOCK

! Test 2: without ctx and without the tangent
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: props(2), strain0(6), strain(6), stress0(6), stress(6), &
               pl0(0), pl(0), q0(2), q(2)
  INTEGER(I4B) :: info

  props = [100.0_DFP, 60.0_DFP]
  strain0 = math%zero
  strain = math%zero
  strain(1) = 1.0E-3_DFP
  stress0 = math%zero
  q0 = math%zero
  q = math%zero

  CALL obj%Update(props=props, strain0=strain0, strain=strain, &
                  stress0=stress0, plasticStrain0=pl0, internal0=q0, &
                  stress=stress, plasticStrain=pl, internal=q, info=info)

  CALL OK(ABS(stress(1) - 0.18_DFP) .LT. tol, "Update: without ctx")
END BLOCK
END PROGRAM main
