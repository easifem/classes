!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: isOrder and isNips of Initiate choose how the rule is sized

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: order and nips both given, isNips=.FALSE. selects the order
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    nips=6_I4B, isOrder=math%yes, isNips=math%no)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, &
          "size from order 3")
  CALL OK(obj%GetQuadratureOrder() .EQ. 3_I4B, "order is 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: order and nips both given, isOrder=.FALSE. selects nips
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    nips=6_I4B, isOrder=math%no, isNips=math%yes)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "size from nips")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is 0")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Initiate resets earlier settings
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, nips=6_I4B)
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=1_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 1_I4B, &
          "nips of the first call is gone")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
