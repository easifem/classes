!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy 2D monomials with the assignment operator
!
! obj = obj2 copies the powers, the uid and the variable names.
! For an allocatable vector, obj = obj2 (re)allocates obj to the size
! of obj2 and copies each entry.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial2D_Class, ONLY: ASSIGNMENT(=)
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: scalar copy
BLOCK
  TYPE(Monomial2D_) :: a, b
  TYPE(String) :: varname(2)
  CALL a%Initiate(n1=2, n2=1, varname1="s", varname2="t")
  b = a
  varname = b%GetVarname()
  CALL OK(ALL(b%GetDegree() .EQ. [2, 1]), "scalar: degree")
  CALL OK(b%uid .EQ. a%uid, "scalar: uid")
  CALL OK(varname(1)%chars() .EQ. "s" .AND. varname(2)%chars() .EQ. "t", &
          "scalar: variable names")
END BLOCK

! Test 2: vector copy to an unallocated vector
BLOCK
  TYPE(Monomial2D_) :: src(2)
  CLASS(Monomial2D_), ALLOCATABLE :: dst(:)
  CALL src(1)%Initiate(n1=0, n2=1, varname1="x", varname2="y")
  CALL src(2)%Initiate(n1=1, n2=0, varname1="x", varname2="y")
  dst = src
  CALL OK(SIZE(dst) .EQ. 2, "vector: size")
  CALL OK(ALL(dst(1)%GetDegree() .EQ. [0, 1]), "vector: dst(1)")
  CALL OK(ALL(dst(2)%GetDegree() .EQ. [1, 0]), "vector: dst(2)")
END BLOCK

! Test 3: vector copy to a vector of another size
BLOCK
  TYPE(Monomial2D_) :: src(3)
  CLASS(Monomial2D_), ALLOCATABLE :: dst(:)
  ALLOCATE (Monomial2D_ :: dst(1))
  CALL src(1)%Initiate(n1=1, n2=1, varname1="x", varname2="y")
  CALL src(2)%Initiate(n1=2, n2=1, varname1="x", varname2="y")
  CALL src(3)%Initiate(n1=3, n2=1, varname1="x", varname2="y")
  dst = src
  CALL OK(SIZE(dst) .EQ. 3, "resize: size")
  CALL OK(ALL(dst(3)%GetDegree() .EQ. [3, 1]), "resize: dst(3)")
END BLOCK

END PROGRAM main
