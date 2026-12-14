!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate a 2D monomial and return a pointer to it
!
! Monomial2D_Pointer allocates a new Monomial2D_ and initiates it,
! from powers or from two 1D monomials. The caller owns the memory and
! deallocates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial2D_Class, ONLY: Monomial2D_
USE Monomial2D_Class, ONLY: Monomial2D_Pointer
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: from powers and variable names
BLOCK
  CLASS(Monomial2D_), POINTER :: ptr
  TYPE(String) :: varname(2)
  ptr => Monomial2D_Pointer(n1=2, n2=1, varname1="x", varname2="y")
  CALL OK(ASSOCIATED(ptr), "powers: associated")
  CALL OK(ALL(ptr%GetDegree() .EQ. [2, 1]), "powers: degree")
  varname = ptr%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "x", "powers: varname 1")
  DEALLOCATE (ptr)
END BLOCK

! Test 2: from two 1D monomials
BLOCK
  CLASS(Monomial2D_), POINTER :: ptr
  TYPE(Monomial1D_) :: f1, f2
  f1 = Monomial1D(degree=2, varname="x")
  f2 = Monomial1D(degree=2, varname="y")
  ptr => Monomial2D_Pointer(f1=f1, f2=f2)
  CALL OK(ASSOCIATED(ptr), "1D monomials: associated")
  CALL OK(ALL(ptr%GetDegree() .EQ. [2, 2]), "1D monomials: degree")
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
