!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Assign an empty 3D polynomial to an initiated one
!
! ASSIGNMENT(=) replaces the content of the left-hand side. When the
! right-hand side is empty (never initiated, or deallocated), the
! left-hand side becomes empty too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: degree(2, 3)
TYPE(Polynomial3D_) :: f, obj

CALL e%SetQuietMode(math%yes)

! f = 2 u + 3 v w
degree(1, :) = [1, 0, 0]
degree(2, :) = [0, 1, 1]
f = Polynomial3D(coeff=[2.0_DFP, 3.0_DFP], degree=degree, &
                 varname1="u", varname2="v", varname3="w")

! Test 1: assign a polynomial that was never initiated
BLOCK
  TYPE(Polynomial3D_) :: empty
  TYPE(String) :: varname(3)
  obj = f
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "two terms before")
  obj = empty
  varname = obj%GetVarname()
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "never initiated: no coeff")
  CALL OK(SIZE(obj%GetDegree()) .EQ. 0, "never initiated: no degree")
  CALL OK(obj%GetOrder() .EQ. 0, "never initiated: order 0")
  CALL OK(ABS(obj%Eval(x=1.0_DFP, y=1.0_DFP, z=1.0_DFP)) .LT. tol, &
          "never initiated: value 0")
  CALL OK(LEN(varname(1)%chars()) .EQ. 0 .AND. &
          LEN(varname(2)%chars()) .EQ. 0 .AND. &
          LEN(varname(3)%chars()) .EQ. 0, "never initiated: no names")
END BLOCK

! Test 2: assign a polynomial that was deallocated
BLOCK
  TYPE(Polynomial3D_) :: g
  g = f
  CALL g%DEALLOCATE()
  obj = f
  obj = g
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "deallocated: no coeff")
  CALL OK(SIZE(obj%GetDegree()) .EQ. 0, "deallocated: no degree")
END BLOCK

! Test 3: the emptied object can be assigned again
BLOCK
  obj = f
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "assign again: two terms")
  CALL OK(ABS(obj%Eval(x=1.0_DFP, y=1.0_DFP, z=1.0_DFP) - 5.0_DFP) &
          .LT. tol, "assign again: f(1,1,1) = 5")
END BLOCK

CALL obj%DEALLOCATE()
CALL f%DEALLOCATE()

END PROGRAM main
