!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Change some parameters of an initiated element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B)

! Test 1: basis parameters
BLOCK
  INTEGER(I4B) :: ipType, basisType
  REAL(DFP) :: alpha, beta
  CALL obj%SetParam(ipType=ipopt%GaussLegendreLobatto, &
                    basisType=polyopt%Jacobi, alpha=0.5_DFP, beta=1.5_DFP)
  CALL obj%GetParam(ipType=ipType, basisType=basisType, alpha=alpha, &
                    beta=beta)
  CALL OK(ipType .EQ. ipopt%GaussLegendreLobatto, "ipType is GLL")
  CALL OK(basisType .EQ. polyopt%Jacobi, "basisType is Jacobi")
  CALL OK(ABS(alpha - 0.5_DFP) .LT. tol, "alpha is 0.5")
  CALL OK(ABS(beta - 1.5_DFP) .LT. tol, "beta is 1.5")
END BLOCK

! Test 2: arguments you do not pass keep their values
BLOCK
  CALL obj%SetParam(alpha=0.0_DFP)
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is still 2")
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "continuity is still H1")
END BLOCK

! Test 3: quadrature parameters
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%SetParam(quadratureType=ipopt%GaussLegendreLobatto)
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "quadrature type is GLL")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
