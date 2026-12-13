!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assign 3D monomials and vectors of 3D monomials
!
! obj = obj2 copies the powers, the uid and the variable names.
! For an allocatable vector obj(:) = obj2(:) (re)allocates obj to the
! size of obj2 and copies each item.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial3D_Class, ONLY: ASSIGNMENT(=)
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: scalar assignment copies all fields
BLOCK
  TYPE(Monomial3D_) :: a, b
  TYPE(String) :: varname(3)
  a = Monomial3D(n1=1, n2=2, n3=3, varname1="r", varname2="s", &
                 varname3="t")
  b = a
  varname = b%GetVarname()
  CALL OK(ALL(b%GetDegree() .EQ. [1, 2, 3]), "scalar: degree")
  CALL OK(b%uid .EQ. a%uid, "scalar: uid")
  CALL OK(varname(1) .EQ. "r", "scalar: varname 1")
END BLOCK

! Test 2: vector assignment allocates the target
BLOCK
  CLASS(Monomial3D_), ALLOCATABLE :: vec(:)
  TYPE(Monomial3D_) :: src(2)
  src(1) = Monomial3D(n1=1, n2=0, n3=0, varname1="x", varname2="y", &
                      varname3="z")
  src(2) = Monomial3D(n1=0, n2=0, n3=2, varname1="x", varname2="y", &
                      varname3="z")
  vec = src
  CALL OK(SIZE(vec) .EQ. 2, "vector: size")
  CALL OK(ALL(vec(2)%GetDegree() .EQ. [0, 0, 2]), "vector: item 2")
END BLOCK

! Test 3: vector assignment resizes an allocated target
BLOCK
  CLASS(Monomial3D_), ALLOCATABLE :: vec(:)
  TYPE(Monomial3D_) :: src(3)
  src(1) = Monomial3D(n1=1, n2=1, n3=1, varname1="x", varname2="y", &
                      varname3="z")
  src(2) = src(1)
  src(3) = src(1)
  ALLOCATE (Monomial3D_ :: vec(1))
  vec = src
  CALL OK(SIZE(vec) .EQ. 3, "resize: size")
  CALL OK(ALL(vec(3)%GetDegree() .EQ. [1, 1, 1]), "resize: item 3")
END BLOCK

END PROGRAM main
