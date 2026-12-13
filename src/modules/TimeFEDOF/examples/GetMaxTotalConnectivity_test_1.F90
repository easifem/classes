!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Maximum total connectivity of a time FEDOF
!
! A time FEDOF has one element, so the maximum connectivity equals the
! total DOF, order + 1. The value is computed on the first call and
! stored.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: order 1 gives 2
BLOCK
  CALL obj%Initiate( &
    order=1, baseContinuity="H1", baseInterpolation="Hierarchical", &
    feType=TypeFEVariableOpt%scalar, &
    quadratureType=TypeQuadratureOpt%gaussLegendre)
  CALL OK(obj%GetMaxTotalConnectivity() .EQ. 2, "order 1")
END BLOCK

! Test 2: a second call returns the same value
BLOCK
  CALL OK(obj%GetMaxTotalConnectivity() .EQ. 2, "order 1, second call")
END BLOCK

! Test 3: a new Initiate resets the stored value, order 4 gives 5
BLOCK
  INTEGER(I4B) :: ans
  CALL obj%Initiate( &
    order=4, baseContinuity="H1", baseInterpolation="Hierarchical", &
    feType=TypeFEVariableOpt%scalar, &
    quadratureType=TypeQuadratureOpt%gaussLegendre)
  ans = obj%GetMaxTotalConnectivity()
  CALL OK(ans .EQ. 5, "order 4")
  CALL OK(ans .EQ. obj%GetTotalDOF(), "equals GetTotalDOF")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
