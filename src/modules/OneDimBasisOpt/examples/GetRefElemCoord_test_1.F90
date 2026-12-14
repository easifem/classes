!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetRefElemCoord returns the end points of the biunit line

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
REAL(DFP) :: coord(3, 4)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureOrder=2_I4B)

coord = 0.0_DFP
CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)

! Test 1: shape is 1 x 2
BLOCK
  CALL OK(nrow .EQ. 1_I4B, "nrow is 1")
  CALL OK(ncol .EQ. 2_I4B, "ncol is 2")
END BLOCK

! Test 2: coordinates are -1 and 1
BLOCK
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. 1.0E-12_DFP, "left end is -1")
  CALL OK(ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "right end is 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
