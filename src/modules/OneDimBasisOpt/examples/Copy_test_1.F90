!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy one OneDimBasisOpt into another

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj, obj2

CALL e%SetQuietMode(math%yes)

CALL obj2%Initiate( &
  baseContinuity="H1", baseInterpolation="Lagrange", &
  ipType=ipopt%GaussLegendreLobatto, order=3_I4B, alpha=0.5_DFP, &
  quadratureType=ipopt%GaussLegendre, quadratureOrder=5_I4B)

CALL obj%Copy(obj2)

! Test 1: order, tdof and names are copied
BLOCK
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is copied")
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "tdof is copied")
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "case name is copied")
END BLOCK

! Test 2: ipType and alpha are copied
BLOCK
  INTEGER(I4B) :: ipType
  REAL(DFP) :: alpha
  CALL obj%GetParam(ipType=ipType, alpha=alpha)
  CALL OK(ipType .EQ. ipopt%GaussLegendreLobatto, "ipType is copied")
  CALL OK(ABS(alpha - 0.5_DFP) .LT. 1.0E-12_DFP, "alpha is copied")
END BLOCK

! Test 3: quadrature options are copied
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 5_I4B, "quadrature order is copied")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, &
          "number of quadrature points is copied")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
