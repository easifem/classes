!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a pointer to a 3D monomial
!
! Monomial3D_Pointer allocates a new Monomial3D_ and initiates it.
! The caller owns the pointer and must deallocate it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Monomial3D_Class, ONLY: Monomial3D_Pointer
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: pointer from powers and names
BLOCK
  CLASS(Monomial3D_), POINTER :: ptr
  TYPE(String) :: varname(3)
  ptr => Monomial3D_Pointer(n1=0, n2=3, n3=1, varname1="x", &
                            varname2="y", varname3="z")
  CALL OK(ASSOCIATED(ptr), "powers: associated")
  varname = ptr%GetVarname()
  CALL OK(ALL(ptr%GetDegree() .EQ. [0, 3, 1]), "powers: degree")
  CALL OK(varname(3) .EQ. "z", "powers: varname 3")
  DEALLOCATE (ptr)
END BLOCK

! Test 2: pointer from three 1D monomials
BLOCK
  CLASS(Monomial3D_), POINTER :: ptr
  ptr => Monomial3D_Pointer(f1=Monomial1D(degree=2, varname="x"), &
                            f2=Monomial1D(degree=2, varname="y"), &
                            f3=Monomial1D(degree=0, varname="z"))
  CALL OK(ASSOCIATED(ptr), "1D: associated")
  CALL OK(ALL(ptr%GetDegree() .EQ. [2, 2, 0]), "1D: degree")
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
