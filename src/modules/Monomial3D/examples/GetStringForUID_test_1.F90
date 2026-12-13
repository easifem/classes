!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the string that defines the uid of a 3D monomial
!
! GetStringForUID returns "x^n1*y^n2*z^n3" with all three powers,
! also the zero ones. Initiate hashes this string into uid.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the string lists all powers
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: astr
  obj = Monomial3D(n1=1, n2=0, n3=2, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetStringForUID()
  CALL OK(astr .EQ. "x^1*y^0*z^2", "string x^1*y^0*z^2")
END BLOCK

! Test 2: different monomials have different uids
BLOCK
  TYPE(Monomial3D_) :: a, b
  a = Monomial3D(n1=1, n2=0, n3=2, varname1="x", varname2="y", &
                 varname3="z")
  b = Monomial3D(n1=2, n2=0, n3=1, varname1="x", varname2="y", &
                 varname3="z")
  CALL OK(a%uid .NE. b%uid, "different uid")
END BLOCK

END PROGRAM main
