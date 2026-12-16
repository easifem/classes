!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Testing ReactEncode method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE RefTriangle_Class, ONLY: RefTriangle_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefTriangle_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the text has the element, the topology tabs and the basis
BLOCK
  TYPE(String) :: ans

  CALL obj%Initiate(nsd=2, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  ans = obj%ReactEncode()

  CALL OK(INDEX(ans%chars(), "Triangle3") .GT. 0, "name is present")
  CALL OK(INDEX(ans%chars(), "PointTopology") .GT. 0, &
          "point tabs are present")
  CALL OK(INDEX(ans%chars(), "EdgeTopology") .GT. 0, &
          "edge tabs are present")
  CALL OK(INDEX(ans%chars(), "BaseContinuity") .GT. 0, &
          "row BaseContinuity is present")
  CALL OK(INDEX(ans%chars(), "H1") .GT. 0, "value H1 is present")
  CALL OK(INDEX(ans%chars(), "LagrangeInterpolation") .GT. 0, &
          "value LagrangeInterpolation is present")
  CALL OK(INDEX(ans%chars(), "NOT ALLOCATED") .EQ. 0, &
          "all data are allocated")
END BLOCK

! Test 2: without a basis the text says NOT ALLOCATED
BLOCK
  TYPE(String) :: ans
  REAL(DFP) :: x(2, 3)

  x(1, :) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  x(2, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  CALL obj%Initiate(nsd=2, xij=x)
  ans = obj%ReactEncode()

  CALL OK(INDEX(ans%chars(), "Triangle3") .GT. 0, &
          "no basis: name is present")
  CALL OK(INDEX(ans%chars(), "NOT ALLOCATED") .GT. 0, &
          "no basis: the basis is NOT ALLOCATED")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
