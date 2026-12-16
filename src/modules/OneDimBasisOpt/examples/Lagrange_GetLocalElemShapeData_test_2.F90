!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Repeated calls reuse the coefficients of the Lagrange basis
!
! The first call stores the coefficients and sets firstCall to false.
! A change of the options sets firstCall to true again. After each step,
! the shape data must match those of a new object.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=3_I4B, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)

! Test 1: the first call sets firstCall to false
BLOCK
  CALL OK(GetFirstCall(), "firstCall is true after Initiate")
  CALL Check("first call", order=3_I4B, ipType=ipopt%Equidistance)
  CALL OK(.NOT. GetFirstCall(), "firstCall is false after the call")
END BLOCK

! Test 2: the second call reuses the coefficients
BLOCK
  CALL Check("second call", order=3_I4B, ipType=ipopt%Equidistance)
END BLOCK

! Test 3: reuse the coefficients with more quadrature points
BLOCK
  CALL obj%SetQuadratureOrder(order=10_I4B)
  CALL OK(.NOT. GetFirstCall(), "quadrature does not change firstCall")
  CALL Check("new quadrature", order=3_I4B, ipType=ipopt%Equidistance)
END BLOCK

! Test 4: a new ipType gives new coefficients
BLOCK
  CALL obj%SetParam(ipType=ipopt%GaussLegendreLobatto)
  CALL OK(GetFirstCall(), "firstCall is true after a new ipType")
  CALL Check("new ipType", order=3_I4B, &
             ipType=ipopt%GaussLegendreLobatto)
END BLOCK

! Test 5: a new basisType gives the same shape functions
BLOCK
  CALL obj%SetParam(basisType=polyopt%Legendre)
  CALL OK(GetFirstCall(), "firstCall is true after a new basisType")
  CALL Check("new basisType", order=3_I4B, &
             ipType=ipopt%GaussLegendreLobatto)
END BLOCK

! Test 6: each polynomial parameter sets firstCall to true
BLOCK
  CALL obj%SetParam(alpha=0.0_DFP)
  CALL OK(GetFirstCall(), "firstCall is true after a new alpha")
  CALL obj%SetParam(firstCall=math%no)
  CALL obj%SetParam(beta=0.0_DFP)
  CALL OK(GetFirstCall(), "firstCall is true after a new beta")
  CALL obj%SetParam(firstCall=math%no)
  CALL obj%SetParam(lambda=0.5_DFP)
  CALL OK(GetFirstCall(), "firstCall is true after a new lambda")
END BLOCK

! Test 7: a lower order gives new coefficients
BLOCK
  CALL obj%SetOrder(order=1_I4B)
  CALL Check("lower order", order=1_I4B, &
             ipType=ipopt%GaussLegendreLobatto)
  CALL Check("lower order again", order=1_I4B, &
             ipType=ipopt%GaussLegendreLobatto)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Value of firstCall in obj
FUNCTION GetFirstCall() RESULT(ans)
  LOGICAL(LGT) :: ans
  CALL obj%GetParam(firstCall=ans)
END FUNCTION GetFirstCall

! Compare the shape data of obj with those of a new object
SUBROUTINE Check(msg, order, ipType)
  CHARACTER(*), INTENT(IN) :: msg
  INTEGER(I4B), INTENT(IN) :: order, ipType

  TYPE(OneDimBasisOpt_) :: ref
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd, elemsd2
  INTEGER(I4B) :: n, m
  REAL(DFP) :: error

  n = order + 1

  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  m = elemsd%nips

  CALL ref%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=ipType, order=order)
  CALL ref%Lagrange_GetLocalElemShapeData(elemsd=elemsd2, quad=quad)

  error = MAXVAL(ABS(SUM(elemsd%N(1:n, 1:m), 1) - 1.0_DFP))
  CALL OK(error .LT. tol, msg//": sum of N is 1")

  error = MAXVAL(ABS(elemsd%N(1:n, 1:m) - elemsd2%N(1:n, 1:m)))
  CALL OK(error .LT. tol, msg//": N")

  error = MAXVAL(ABS(elemsd%dNdXi(1:n, 1, 1:m) - &
                     elemsd2%dNdXi(1:n, 1, 1:m)))
  CALL OK(error .LT. tol, msg//": dNdXi")

  error = MAXVAL(ABS(elemsd%NLaplacian(1:n, 1:m) - &
                     elemsd2%NLaplacian(1:n, 1:m)))
  CALL OK(error .LT. tol, msg//": NLaplacian")

  CALL ref%DEALLOCATE()
END SUBROUTINE Check

END PROGRAM main
