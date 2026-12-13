!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Copy method and assignment of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RefQuadrangle_) :: obj1, obj2, obj3

CALL e%SetQuietMode(math%yes)
CALL obj1%Initiate(nsd=2, baseContinuity="H1", &
                   baseInterpolation="LagrangeInterpolation")

! Test 1: Copy gives the same element
BLOCK
  REAL(DFP), ALLOCATABLE :: x1(:, :), x2(:, :)
  TYPE(String) :: bc, bi

  CALL obj2%Copy(obj1)
  x1 = obj1%GetNodeCoord()
  x2 = obj2%GetNodeCoord()
  CALL obj2%GetParam(baseContinuity=bc, baseInterpolation=bi)

  CALL OK(obj2%GetNNE() .EQ. 4, "Copy: nne is 4")
  CALL OK(obj2%GetNSD() .EQ. 2, "Copy: nsd is 2")
  CALL OK(MAXVAL(ABS(x1 - x2)) .LT. tol, "Copy: same node coordinates")
  CALL OK(bc%chars() .EQ. "H1", "Copy: baseContinuity is copied")
  CALL OK(bi%chars() .EQ. "LagrangeInterpolation", &
          "Copy: baseInterpolation is copied")
END BLOCK

! Test 2: assignment obj3 = obj1 calls Copy
BLOCK
  INTEGER(I4B) :: name

  obj3 = obj1
  CALL obj3%GetParam(name=name)

  CALL OK(name .EQ. Quadrangle4, "assignment: name is Quadrangle4")
  CALL OK(ALL(obj3%GetNptrs() .EQ. [1, 2, 3, 4]), &
          "assignment: connectivity is [1, 2, 3, 4]")
END BLOCK

! Test 3: copy of an element without basis keeps no basis
BLOCK
  REAL(DFP) :: x(2, 4)
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  x(1, :) = [0.0_DFP, 2.0_DFP, 2.0_DFP, 0.0_DFP]
  x(2, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]
  CALL obj1%Initiate(nsd=2, xij=x)
  CALL obj2%Copy(obj1)
  CALL obj2%GetParam(xij=xij)

  CALL OK(MAXVAL(ABS(xij - x)) .LT. tol, "Copy: given xij is copied")
END BLOCK

CALL obj1%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL obj3%DEALLOCATE()
END PROGRAM main
