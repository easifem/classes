!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a spectral OneDimBasisOpt without ipType

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
INTEGER(I4B) :: ipType, qtype

CALL e%SetQuietMode(math%yes)

! ipType is absent, so the object uses the default ipType.
! Only the stored options are read here: Equidistance has no quadrature
! rule, so GetQuadraturePoints needs a Gauss type in ipType.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, isSpectral=math%yes)

CALL obj%GetParam(ipType=ipType, quadratureType=qtype)

! Test 1: ipType has its default value
BLOCK
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType is Equidistance")
END BLOCK

! Test 2: the quadrature type is the interpolation point type
BLOCK
  CALL OK(qtype .EQ. ipType, "quadrature type is ipType")
END BLOCK

! Test 3: number of quadrature points equals tdof
BLOCK
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. obj%GetTotalDOF(), &
          "nips equals tdof")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
