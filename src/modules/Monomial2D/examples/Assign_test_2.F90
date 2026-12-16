!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The vector assignment keeps the dynamic type
!
! For CLASS(Monomial2D_) vectors, dst = src gives dst the dynamic type
! of src. The test uses a child type of Monomial2D_. The assignment
! copies the powers; the child component keeps its default value,
! because the child does not override AssignObjObj.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Monomial2D_Class, ONLY: ASSIGNMENT(=)
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(Monomial2D_) :: ChildMonomial_
  INTEGER(I4B) :: tag = 7
END TYPE ChildMonomial_

TYPE(ChildMonomial_) :: src(2)

CALL e%SetQuietMode(math%yes)

CALL src(1)%Initiate(n1=0, n2=1, varname1="x", varname2="y")
CALL src(2)%Initiate(n1=1, n2=0, varname1="x", varname2="y")

! Test 1: an unallocated vector
BLOCK
  CLASS(Monomial2D_), ALLOCATABLE :: dst(:)
  dst = src
  CALL OK(IsChild(dst), "unallocated: dynamic type")
  CALL OK(ALL(dst(1)%GetDegree() .EQ. [0, 1]), "unallocated: dst(1)")
  CALL OK(ALL(dst(2)%GetDegree() .EQ. [1, 0]), "unallocated: dst(2)")
END BLOCK

! Test 2: a vector of the same size and another dynamic type
BLOCK
  CLASS(Monomial2D_), ALLOCATABLE :: dst(:)
  ALLOCATE (Monomial2D_ :: dst(2))
  dst = src
  CALL OK(SIZE(dst) .EQ. 2, "same size: size")
  CALL OK(IsChild(dst), "same size: dynamic type")
  CALL OK(ALL(dst(2)%GetDegree() .EQ. [1, 0]), "same size: dst(2)")
END BLOCK

! Test 3: a vector of another size
BLOCK
  CLASS(Monomial2D_), ALLOCATABLE :: dst(:)
  ALLOCATE (Monomial2D_ :: dst(5))
  dst = src
  CALL OK(SIZE(dst) .EQ. 2, "resize: size")
  CALL OK(IsChild(dst), "resize: dynamic type")
END BLOCK

CONTAINS

! True if x has the type ChildMonomial_ with the default tag
FUNCTION IsChild(x) RESULT(ans)
  CLASS(Monomial2D_), INTENT(IN) :: x(:)
  LOGICAL(LGT) :: ans
  ans = .FALSE.
  SELECT TYPE (x)
  TYPE IS (ChildMonomial_)
    ans = ALL(x%tag .EQ. 7_I4B)
  END SELECT
END FUNCTION IsChild

END PROGRAM main
