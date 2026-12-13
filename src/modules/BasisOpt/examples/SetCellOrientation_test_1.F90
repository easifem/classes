!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetCellOrientation stores orientation; broken spaces skip it

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: plus, minus
TYPE(QuadraturePoint_) :: quad
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! A cubic hierarchical line has two bubble modes: N(3) and N(4).
! N(4) is odd about the mid point, so orientation -1 flips its sign.
CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Hierarchy", &
                  cellOrder=[3_I4B], tcell=1_I4B, cellOrient=[1_I4B], &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])
CALL obj%Line_GetQuadraturePoints(quad)
CALL obj%LineH1HieFE_GetLocalElemShapeData(elemsd=plus, quad=quad)

! Test 1: orientation -1 flips the odd bubble
BLOCK
  INTEGER(I4B) :: n

  CALL obj%SetCellOrientation(cellOrient=[-1_I4B], tCell=1_I4B)
  CALL obj%LineH1HieFE_GetLocalElemShapeData(elemsd=minus, quad=quad)
  n = plus%nips
  CALL OK(ALL(ABS(plus%N(1:3, 1:n) - minus%N(1:3, 1:n)) .LT. tol), &
          "vertex and even bubble unchanged")
  CALL OK(ALL(ABS(plus%N(4, 1:n) + minus%N(4, 1:n)) .LT. tol), &
          "odd bubble flips sign")
END BLOCK

! Test 2: in a broken space the call is ignored
BLOCK
  INTEGER(I4B) :: n

  CALL obj%SetCellOrientation(cellOrient=[1_I4B], tCell=1_I4B)
  CALL obj%SetParam(isBrokenSpace=math%yes)
  CALL obj%SetCellOrientation(cellOrient=[-1_I4B], tCell=1_I4B)
  CALL obj%LineH1HieFE_GetLocalElemShapeData(elemsd=minus, quad=quad)
  n = plus%nips
  CALL OK(ALL(ABS(plus%N(1:4, 1:n) - minus%N(1:4, 1:n)) .LT. tol), &
          "broken space keeps the old orientation")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
