!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy a one-dimensional finite element with Copy and with `=`

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj1, obj2, obj3

CALL e%SetQuietMode(math%yes)

CALL obj1%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=3_I4B, ipType=ipopt%GaussLegendreLobatto, &
                   quadratureType=ipopt%GaussLegendre, &
                   quadratureOrder=8_I4B)

! Test 1: Copy
BLOCK
  INTEGER(I4B) :: ipType
  CALL obj2%Copy(obj1)
  CALL obj2%GetParam(ipType=ipType)
  CALL OK(obj2%IsInitiated(), "Copy: initiated")
  CALL OK(obj2%GetOrder() .EQ. 3_I4B, "Copy: order is 3")
  CALL OK(ipType .EQ. ipopt%GaussLegendreLobatto, "Copy: ipType is GLL")
  CALL OK(obj2%GetQuadratureOrder() .EQ. 8_I4B, &
          "Copy: quadrature order is 8")
END BLOCK

! Test 2: assignment
BLOCK
  obj3 = obj1
  CALL OK(obj3%IsInitiated(), "=: initiated")
  CALL OK(obj3%GetOrder() .EQ. 3_I4B, "=: order is 3")
  CALL OK(obj3%GetTotalQuadraturePoints() .EQ. &
          obj1%GetTotalQuadraturePoints(), "=: same number of points")
END BLOCK

! Test 3: copy of an empty object is not initiated
BLOCK
  CALL obj1%DEALLOCATE()
  obj3 = obj1
  CALL OK(.NOT. obj3%IsInitiated(), "copy of empty object")
END BLOCK

CALL obj2%DEALLOCATE()
CALL obj3%DEALLOCATE()
END PROGRAM main
