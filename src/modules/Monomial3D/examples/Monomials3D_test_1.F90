!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the monomial basis of Lagrange polynomials in 3D
!
! Monomials3D(order, varname1, varname2, varname3, elemType) returns
! one monomial per row of LagrangeDegree(order, elemType).
! A tetrahedron of order p has (p+1)(p+2)(p+3)/6 monomials of total
! degree <= p. A hexahedron of order p has (p+1)^3 monomials with each
! power <= p.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Monomial3D_Class, ONLY: Monomial3D_
USE Monomial3D_Class, ONLY: Monomials3D
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: tetrahedron, order 2: 10 monomials of total degree <= 2
BLOCK
  TYPE(Monomial3D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  ans = Monomials3D(order=2, varname1="x", varname2="y", &
                    varname3="z", elemType=Tetrahedron)
  CALL OK(SIZE(ans) .EQ. 10, "tetrahedron: size 10")
  isok = .TRUE.
  DO ii = 1, SIZE(ans)
    isok = isok .AND. (SUM(ans(ii)%GetDegree()) .LE. 2)
    isok = isok .AND. ALL(ans(ii)%GetDegree() .GE. 0)
  END DO
  CALL OK(isok, "tetrahedron: total degree <= 2")
  CALL OK(AllDistinct(ans), "tetrahedron: monomials distinct")
END BLOCK

! Test 2: hexahedron, order 1: 8 monomials with each power <= 1
BLOCK
  TYPE(Monomial3D_), ALLOCATABLE :: ans(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  ans = Monomials3D(order=1, varname1="x", varname2="y", &
                    varname3="z", elemType=Hexahedron)
  CALL OK(SIZE(ans) .EQ. 8, "hexahedron: size 8")
  isok = .TRUE.
  DO ii = 1, SIZE(ans)
    isok = isok .AND. ALL(ans(ii)%GetDegree() .LE. 1)
    isok = isok .AND. ALL(ans(ii)%GetDegree() .GE. 0)
  END DO
  CALL OK(isok, "hexahedron: each power <= 1")
  CALL OK(AllDistinct(ans), "hexahedron: monomials distinct")
END BLOCK

CONTAINS

! True when no two monomials have the same powers
FUNCTION AllDistinct(ans) RESULT(isok)
  TYPE(Monomial3D_), INTENT(IN) :: ans(:)
  LOGICAL :: isok
  INTEGER(I4B) :: ii, jj
  isok = .TRUE.
  DO ii = 1, SIZE(ans)
    DO jj = ii + 1, SIZE(ans)
      IF (ALL(ans(ii)%GetDegree() .EQ. ans(jj)%GetDegree())) THEN
        isok = .FALSE.
      END IF
    END DO
  END DO
END FUNCTION AllDistinct

END PROGRAM main
