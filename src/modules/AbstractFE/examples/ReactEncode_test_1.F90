!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Encode the basis options of a triangle element as React markup
!
! ReactEncode returns the basis options as React markup. The text is not
! empty. Two objects with the same options give the same text.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(TriangleH1LagrangeFE_) :: other
TYPE(String) :: astr, bstr

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: the React markup is not empty
BLOCK
  astr = obj%ReactEncode()
  CALL OK(LEN_TRIM(astr%chars()) .GT. 0, "React markup is not empty")
END BLOCK

! Test 2: a copy gives the same markup
BLOCK
  CALL other%Copy(obj)
  bstr = other%ReactEncode()
  CALL OK(astr%chars() .EQ. bstr%chars(), "copy: same React markup")
END BLOCK

CALL obj%DEALLOCATE()
CALL other%DEALLOCATE()
END PROGRAM main
