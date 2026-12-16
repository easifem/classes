!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: SetParam with order updates tdof, firstCall and spectral nips

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(OneDimBasisOpt_) :: obj, spec

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureOrder=6_I4B)

! Test 1: order and tdof are updated together
BLOCK
  CALL obj%SetParam(order=3_I4B)
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3")
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "tdof is 4")
END BLOCK

! Test 2: the shape data use the new order
BLOCK
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  CALL OK(elemsd%nns .EQ. 4_I4B, "nns is 4")
  CALL OK(ALL(ABS(SUM(elemsd%N, 1) - 1.0_DFP) .LT. tol), "sum of N is 1")
END BLOCK

! Test 3: order sets firstCall to true, the argument firstCall overrides it
BLOCK
  LOGICAL(LGT) :: firstCall
  CALL obj%SetParam(firstCall=math%no)
  CALL obj%SetParam(order=2_I4B)
  CALL obj%GetParam(firstCall=firstCall)
  CALL OK(firstCall, "firstCall is true")
  CALL obj%SetParam(order=2_I4B, firstCall=math%no)
  CALL obj%GetParam(firstCall=firstCall)
  CALL OK(.NOT. firstCall, "firstCall is the argument")
END BLOCK

! Test 4: a spectral object has one quadrature point per DOF
BLOCK
  CALL spec%Initiate( &
    baseContinuity="H1", baseInterpolation="Lagrange", &
    ipType=ipopt%GaussLegendreLobatto, order=2_I4B, isSpectral=math%yes)
  CALL spec%SetParam(order=4_I4B)
  CALL OK(spec%GetTotalDOF() .EQ. 5_I4B, "spectral tdof is 5")
  CALL OK(spec%GetTotalQuadraturePoints() .EQ. 5_I4B, "spectral nips is 5")
END BLOCK

CALL obj%DEALLOCATE()
CALL spec%DEALLOCATE()
END PROGRAM main
