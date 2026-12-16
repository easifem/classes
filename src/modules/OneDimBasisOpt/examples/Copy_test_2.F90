!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Copy dofType, transformType and the interpolation points

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(OneDimBasisOpt_) :: obj, obj2
TYPE(QuadraturePoint_) :: quad, quad2
TYPE(ElemShapeData_) :: elemsd, elemsd2

CALL e%SetQuietMode(math%yes)

! The target has the interpolation points of order 3.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=3_I4B, &
                  quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

! The source has the interpolation points of order 2.
CALL obj2%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   ipType=ipopt%Equidistance, order=2_I4B, &
                   quadratureOrder=4_I4B)
CALL obj2%SetParam(dofType=2_I4B, transformType=3_I4B)
CALL obj2%GetQuadraturePoints(quad=quad2)
CALL obj2%Lagrange_GetLocalElemShapeData(elemsd=elemsd2, quad=quad2)

CALL obj%Copy(obj2)

! Test 1: dofType and transformType are copied
BLOCK
  INTEGER(I4B) :: dofType, transformType
  CALL obj%GetParam(dofType=dofType, transformType=transformType)
  CALL OK(dofType .EQ. 2_I4B, "dofType is copied")
  CALL OK(transformType .EQ. 3_I4B, "transformType is copied")
END BLOCK

! Test 2: the target has the interpolation points of the source
BLOCK
  REAL(DFP) :: xij(3, 10)
  INTEGER(I4B) :: nrow, ncol
  xij = 0.0_DFP
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(ncol .EQ. 3_I4B, "3 points for order 2")
  CALL OK(ABS(xij(1, 1) + 1.0_DFP) .LT. tol, "first point is -1")
  CALL OK(ABS(xij(1, 2) - 1.0_DFP) .LT. tol, "second point is 1")
  CALL OK(ABS(xij(1, 3)) .LT. tol, "third point is 0")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
