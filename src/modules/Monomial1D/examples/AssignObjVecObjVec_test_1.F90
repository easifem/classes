!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Assign a vector of 1D monomials to another vector
!
! The assignment obj = obj2 gives obj the size and the dynamic type of
! obj2, and copies each entry. obj is CLASS allocatable.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: ASSIGNMENT(=)
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(Monomial1D_) :: MyMonomial1D_
  INTEGER(I4B) :: tag = 0
END TYPE MyMonomial1D_

CLASS(Monomial1D_), ALLOCATABLE :: obj(:), obj2(:)
TYPE(MyMonomial1D_) :: myObj(2)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

ALLOCATE (obj2(3))
DO ii = 1, 3
  CALL obj2(ii)%Initiate(degree=ii, varname="x")
END DO

! Test 1: obj is not allocated
obj = obj2
CALL OK(SIZE(obj) .EQ. 3, "unallocated: size is 3")
CALL OK(ALL(obj%GetDegree() .EQ. [1, 2, 3]), "unallocated: degrees")
CALL OK(obj(3)%varname%chars() .EQ. "x", "unallocated: varname is x")
CALL OK(obj(3)%uid .EQ. obj2(3)%uid, "unallocated: uid is copied")

! Test 2: obj has the same size, and the copy is independent of obj2
DO ii = 1, 3
  CALL obj2(ii)%Initiate(degree=ii + 3_I4B, varname="y")
END DO
CALL OK(ALL(obj%GetDegree() .EQ. [1, 2, 3]), "copy is independent")
obj = obj2
CALL OK(SIZE(obj) .EQ. 3, "same size: size is 3")
CALL OK(ALL(obj%GetDegree() .EQ. [4, 5, 6]), "same size: degrees")
CALL OK(obj(1)%varname%chars() .EQ. "y", "same size: varname is y")

! Test 3: obj2 is a part of obj
obj = obj(2:3)
CALL OK(SIZE(obj) .EQ. 2, "part of obj: size is 2")
CALL OK(ALL(obj%GetDegree() .EQ. [5, 6]), "part of obj: degrees")

! Test 4: obj has a different size
obj = obj2
CALL OK(SIZE(obj) .EQ. 3, "different size: size is 3")
CALL OK(ALL(obj%GetDegree() .EQ. [4, 5, 6]), "different size: degrees")

! Test 5: obj gets the dynamic type of obj2
DO ii = 1, 2
  CALL myObj(ii)%Initiate(degree=ii, varname="z")
  myObj(ii)%tag = 10 * ii
END DO
obj = myObj
CALL OK(SAME_TYPE_AS(obj, myObj), "dynamic type is copied")
CALL OK(SIZE(obj) .EQ. 2, "dynamic type: size is 2")
SELECT TYPE (obj)
TYPE IS (MyMonomial1D_)
  DO ii = 1, 2
    CALL OK(obj(ii)%GetDegree() .EQ. ii, "dynamic type: degree")
    CALL OK(obj(ii)%tag .EQ. 10 * ii, "dynamic type: tag is copied")
  END DO
END SELECT

DEALLOCATE (obj, obj2)

END PROGRAM main
