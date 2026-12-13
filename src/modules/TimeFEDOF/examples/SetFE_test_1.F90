!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetFE sets the order and quadrature order of the FE
!
! SetFE sets the order of the FE to the cell order and its quadrature
! order to cellOrder * scaleForQuadOrder.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj
CLASS(AbstractOneDimFE_), POINTER :: fe

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  order=2, baseContinuity="H1", baseInterpolation="Hierarchical", &
  feType=TypeFEVariableOpt%scalar, &
  quadratureType=TypeQuadratureOpt%gaussLegendre, &
  scaleForQuadOrder=3)

fe => obj%GetFEPointer()

! Test 1: SetFE restores the order after the FE was changed
BLOCK
  CALL fe%SetOrder(order=4)
  CALL obj%SetFE()
  CALL OK(fe%GetOrder() .EQ. 2, "FE order")
END BLOCK

! Test 2: SetFE sets the quadrature order to 2 * 3 = 6
BLOCK
  CALL OK(fe%GetQuadratureOrder() .EQ. 6, "FE quadrature order")
END BLOCK

fe => NULL()
CALL obj%DEALLOCATE()
END PROGRAM main
