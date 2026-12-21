!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Maximum total quadrature points of a time FEDOF
!
! The first call sets the quadrature order of the FE to
! cellOrder * scaleForQuadOrder and stores the number of quadrature
! points. Gauss-Legendre with n points is exact for order 2n - 1.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj
CLASS(AbstractOneDimFE_), POINTER :: fe

CALL e%SetQuietMode(math%yes)

! Test 1: order 1, default scale 2, quadrature order 2, two points
BLOCK
  INTEGER(I4B) :: ans
  CALL obj%Initiate( &
    order=1, baseContinuity="H1", baseInterpolation="Hierarchical", &
    feType=TypeFEVariableOpt%scalar, &
    quadratureType=TypeQuadratureOpt%gaussLegendre)
  ans = obj%GetMaxTotalQuadraturePoints()
  CALL OK(ans .EQ. 2, "order 1, scale 2: points")
  fe => obj%GetFEPointer()
  CALL OK(fe%GetQuadratureOrder() .EQ. 2, &
          "order 1, scale 2: FE quadrature order")
  CALL OK(ans .EQ. fe%GetTotalQuadraturePoints(), &
          "order 1, scale 2: equals FE value")
  fe => NULL()
END BLOCK

! Test 2: order 3, scale 3, quadrature order 9, five points
BLOCK
  INTEGER(I4B) :: ans
  CALL obj%Initiate( &
    order=3, baseContinuity="H1", baseInterpolation="Hierarchical", &
    feType=TypeFEVariableOpt%scalar, &
    quadratureType=TypeQuadratureOpt%gaussLegendre, &
    scaleForQuadOrder=3)
  ans = obj%GetMaxTotalQuadraturePoints()
  CALL OK(ans .EQ. 5, "order 3, scale 3: points")
  fe => obj%GetFEPointer()
  CALL OK(fe%GetQuadratureOrder() .EQ. 9, &
          "order 3, scale 3: FE quadrature order")
END BLOCK

! Test 3: the stored value is returned on later calls, even when the
! FE quadrature order has changed
BLOCK
  CALL fe%SetQuadratureOrder(order=1)
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 5, &
          "stored value is returned")
  fe => NULL()
END BLOCK

! Test 4: an explicit quadrature order has no effect
BLOCK
  CALL obj%Initiate( &
    order=1, baseContinuity="H1", baseInterpolation="Hierarchical", &
    quadratureType=TypeQuadratureOpt%gaussLegendre, quadratureOrder=7)
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 2, &
          "scaleForQuadOrder decides, not quadratureOrder")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
