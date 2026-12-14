!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the total number of quadrature points of an element
!
! GetTotalQuadraturePoints returns the number of points of the rule
! that the options describe. With nips, a quadrangle has nips(1) *
! nips(2) points and a line has nips(1). With an order, the number
! comes from the element type and the order.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: line with nips
BLOCK
  TYPE(QuadratureOpt_) :: obj
  CALL obj%Initiate(isHomogeneous=math%yes, nips=[3], &
                    topoType=elemopt%line, nsd=1, xidim=1)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3, &
          "GetTotalQuadraturePoints: line, nips")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: quadrangle, same nips in both directions
BLOCK
  TYPE(QuadratureOpt_) :: obj
  CALL obj%Initiate(isHomogeneous=math%yes, nips=[3], &
                    topoType=elemopt%quadrangle, nsd=2, xidim=2)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 9, &
          "GetTotalQuadraturePoints: quadrangle, 3 x 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: quadrangle, one nips per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  CALL obj%Initiate(isHomogeneous=math%no, nips=[2, 3], &
                    topoType=elemopt%quadrangle, nsd=2, xidim=2)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6, &
          "GetTotalQuadraturePoints: quadrangle, 2 x 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: line with an order
BLOCK
  TYPE(QuadratureOpt_) :: obj
  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], order=[5], &
                    topoType=elemopt%line, nsd=1, xidim=1)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          QuadratureNumber_Line(order=5, quadType=ipopt%GaussLegendre), &
          "GetTotalQuadraturePoints: line, order")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
