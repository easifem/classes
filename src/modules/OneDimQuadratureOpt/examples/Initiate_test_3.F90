!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate with both order and nips, one of them sizes the rule

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: nips wins when no flag is given
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    nips=6_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "no flag: 6 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "no flag: order not in use")
END BLOCK

! Test 2: isOrder alone selects the order
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    nips=6_I4B, isOrder=math%yes)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "isOrder: 2 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 3_I4B, "isOrder: order is 3")
END BLOCK

! Test 3: isNips=.FALSE. alone selects the order
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    nips=6_I4B, isNips=math%no)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "not isNips: 2 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 3_I4B, "not isNips: order is 3")
END BLOCK

! Test 4: nips wins when both flags are true
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B, &
                    nips=6_I4B, isOrder=math%yes, isNips=math%yes)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "both flags: 6 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, &
          "both flags: order not in use")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
