!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monomial basis of the Lagrange space on a 2D element
!
! Monomials2D(order, varname1, varname2, elemType) returns one
! monomial for each row of LagrangeDegree(order, elemType). On a
! triangle these are the monomials of total degree at most order; on
! a quadrangle, those with each power at most order.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Monomial2D_Class, ONLY: Monomials2D
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: triangle of order 1 gives 1, x, y
BLOCK
  TYPE(Monomial2D_), ALLOCATABLE :: ans(:)
  ans = Monomials2D(order=1, varname1="x", varname2="y", &
                    elemType=TypeElemNameOpt%Triangle)
  CALL OK(SIZE(ans) .EQ. 3, "triangle order 1: size")
  CALL OK(ALL(ans(1)%GetDegree() .EQ. [0, 0]), "triangle: 1")
  CALL OK(ALL(ans(2)%GetDegree() .EQ. [1, 0]), "triangle: x")
  CALL OK(ALL(ans(3)%GetDegree() .EQ. [0, 1]), "triangle: y")
END BLOCK

! Test 2: triangle of order 2 has 6 monomials of total degree <= 2
BLOCK
  TYPE(Monomial2D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  ans = Monomials2D(order=2, varname1="x", varname2="y", &
                    elemType=TypeElemNameOpt%Triangle)
  CALL OK(SIZE(ans) .EQ. 6, "triangle order 2: size")
  isok = .TRUE.
  DO ii = 1, SIZE(ans)
    isok = isok .AND. (SUM(ans(ii)%GetDegree()) .LE. 2)
  END DO
  CALL OK(isok, "triangle order 2: total degree <= 2")
END BLOCK

! Test 3: quadrangle of order 1 has 4 monomials, one of them x*y
BLOCK
  TYPE(Monomial2D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii
  LOGICAL :: hasXY
  ans = Monomials2D(order=1, varname1="x", varname2="y", &
                    elemType=TypeElemNameOpt%Quadrangle)
  CALL OK(SIZE(ans) .EQ. 4, "quadrangle order 1: size")
  hasXY = .FALSE.
  DO ii = 1, SIZE(ans)
    hasXY = hasXY .OR. ALL(ans(ii)%GetDegree() .EQ. [1, 1])
  END DO
  CALL OK(hasXY, "quadrangle order 1: has x*y")
END BLOCK

END PROGRAM main
