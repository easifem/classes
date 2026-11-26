!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic tangent at a given state
!
! The default does not depend on the state: it is the tangent of
! GetElasticTangent.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the same tangent as GetElasticTangent
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: Ce(6, 6), CeAt(6, 6), stress(6), internal(2)

  stress = [-10.0_DFP, -20.0_DFP, -30.0_DFP, math%one, math%two, math%three]
  internal = [0.1_DFP, 0.2_DFP]
  CALL obj%GetElasticTangent(props=[100.0_DFP, 60.0_DFP], Ce=Ce)
  CALL obj%GetElasticTangentAt(props=[100.0_DFP, 60.0_DFP], &
                               stress=stress, internal=internal, Ce=CeAt)

  CALL OK(MAXVAL(ABS(CeAt - Ce)) .LT. tol, &
          "GetElasticTangentAt: equal to GetElasticTangent")
END BLOCK
END PROGRAM main
