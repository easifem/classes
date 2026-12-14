!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNSD method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE RefLine_Class, ONLY: RefLine_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: nsd is the value given to Initiate
BLOCK
  TYPE(RefLine_) :: obj

  CALL obj%Initiate(nsd=1, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  CALL OK(obj%GetNSD() .EQ. 1, "line in 1D: nsd is 1")

  CALL obj%Initiate(nsd=3, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  CALL OK(obj%GetNSD() .EQ. 3, "line in 3D: nsd is 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: nsd does not depend on the xidimension
BLOCK
  TYPE(RefTriangle_) :: obj

  CALL obj%Initiate(nsd=3, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  CALL OK(obj%GetNSD() .EQ. 3, "triangle in 3D: nsd is 3")
  CALL OK(obj%GetXidimension() .EQ. 2, "triangle in 3D: xidim is 2")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
