!> author: Shion Shimizu
! date: 2026-11-23
! summary: Initial internal variables
!
! The default keeps the internal variables at zero and returns
! an elastic info.

PROGRAM main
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

! Test 1: the internal variables stay zero
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: stress(6), internal(2)
  INTEGER(I4B) :: info

  stress = [-10.0_DFP, -10.0_DFP, -10.0_DFP, math%zero, math%zero, math%zero]
  internal = math%zero
  CALL obj%InitializeInternal(props=[100.0_DFP, 60.0_DFP], &
                              stress=stress, internal=internal, info=info)

  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic, &
          "InitializeInternal: info")
  CALL OK(ALL(ABS(internal) .LT. tol), "InitializeInternal: zeros")
END BLOCK
END PROGRAM main
