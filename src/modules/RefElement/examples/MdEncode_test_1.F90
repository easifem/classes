!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing MdEncode method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefQuadrangle_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the markdown text has the basis names
BLOCK
  TYPE(String) :: ans

  CALL obj%Initiate(nsd=2, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  ans = obj%MdEncode()

  CALL OK(INDEX(ans%chars(), "BaseContinuity") .GT. 0, &
          "row BaseContinuity is present")
  CALL OK(INDEX(ans%chars(), "H1") .GT. 0, "value H1 is present")
  CALL OK(INDEX(ans%chars(), "LagrangeInterpolation") .GT. 0, &
          "value LagrangeInterpolation is present")
END BLOCK

! Test 2: without basis the text says NOT ALLOCATED
BLOCK
  TYPE(String) :: ans
  REAL(DFP) :: x(2, 4)

  x(1, :) = [0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP]
  x(2, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]
  CALL obj%Initiate(nsd=2, xij=x)
  ans = obj%MdEncode()

  CALL OK(INDEX(ans%chars(), "NOT ALLOCATED") .GT. 0, &
          "missing basis is NOT ALLOCATED")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
