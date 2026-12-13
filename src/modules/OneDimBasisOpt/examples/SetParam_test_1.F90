!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set parameters of OneDimBasisOpt with SetParam

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureOrder=2_I4B)

! Test 1: names are converted to upper case and cut to length
BLOCK
  CALL obj%SetParam(baseContinuity="dg", baseInterpolation="Orthogonal")
  CALL OK(obj%GetBaseContinuity() .EQ. "DG", "baseContinuity is DG")
  CALL OK(obj%GetBaseInterpolation() .EQ. "ORTH", &
          "baseInterpolation is ORTH")
END BLOCK

! Test 2: basis parameters
BLOCK
  INTEGER(I4B) :: ipType, basisType
  REAL(DFP) :: alpha, beta, lambda
  CALL obj%SetParam(ipType=ipopt%GaussLegendreLobatto, &
                    basisType=polyopt%Legendre, alpha=0.1_DFP, &
                    beta=0.2_DFP, lambda=0.3_DFP)
  CALL obj%GetParam(ipType=ipType, basisType=basisType, alpha=alpha, &
                    beta=beta, lambda=lambda)
  CALL OK(ipType .EQ. ipopt%GaussLegendreLobatto, "ipType is set")
  CALL OK(basisType .EQ. polyopt%Legendre, "basisType is set")
  CALL OK(ABS(alpha - 0.1_DFP) .LT. 1.0E-12_DFP, "alpha is set")
  CALL OK(ABS(beta - 0.2_DFP) .LT. 1.0E-12_DFP, "beta is set")
  CALL OK(ABS(lambda - 0.3_DFP) .LT. 1.0E-12_DFP, "lambda is set")
END BLOCK

! Test 3: quadrature parameters are passed to the quadrature options
BLOCK
  INTEGER(I4B) :: qtype, qorder
  CALL obj%SetParam(quadratureType=ipopt%GaussLegendreLobatto, &
                    quadratureOrder=5_I4B)
  CALL obj%GetParam(quadratureType=qtype, quadratureOrder=qorder)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "quadratureType is set")
  CALL OK(qorder .EQ. 5_I4B, "quadratureOrder is set")
END BLOCK

! Test 4: dofType and transformType
BLOCK
  INTEGER(I4B) :: dofType, transformType
  CALL obj%SetParam(dofType=2_I4B, transformType=3_I4B)
  CALL obj%GetParam(dofType=dofType, transformType=transformType)
  CALL OK(dofType .EQ. 2_I4B, "dofType is set")
  CALL OK(transformType .EQ. 3_I4B, "transformType is set")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
