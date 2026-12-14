!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetRefElemCoord returns the reference vertex coordinates

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
REAL(DFP) :: coord(3, 8)
INTEGER(I4B) :: nrow, ncol
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the H1 Lagrange quadrangle uses the bi-unit square
BLOCK
  REAL(DFP) :: expected(2, 4)

  expected(:, 1) = [-1.0_DFP, -1.0_DFP]
  expected(:, 2) = [1.0_DFP, -1.0_DFP]
  expected(:, 3) = [1.0_DFP, 1.0_DFP]
  expected(:, 4) = [-1.0_DFP, 1.0_DFP]

  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  coord = 0.0_DFP
  CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3_I4B, "quadrangle: three rows")
  CALL OK(ncol .EQ. 4_I4B, "quadrangle: four vertices")
  CALL OK(ALL(ABS(coord(1:2, 1:4) - expected) .LT. tol), &
          "quadrangle: bi-unit corners")
  CALL OK(ALL(ABS(coord(3, 1:4)) .LT. tol), "quadrangle: z is zero")
END BLOCK

! Test 2: a line has two vertices; the length is two or one
BLOCK
  REAL(DFP) :: length

  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
  length = coord(1, 2) - coord(1, 1)
  CALL OK(ncol .EQ. 2_I4B, "line: two vertices")
  CALL OK(ABS(length - 2.0_DFP) .LT. tol .OR. &
          ABS(length - 1.0_DFP) .LT. tol, "line: reference length")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
