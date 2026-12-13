!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 1D monomial
!
! Initiate(degree, varname) makes the monomial varname^degree. It sets
! the degree, the variable name and the uid. The uid comes from the
! string "varname^degree", so equal monomials have equal uids.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial1D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(degree=2_I4B, varname="x")

! Test 1: degree and variable name of x^2
CALL OK(obj%GetDegree() .EQ. 2_I4B, "degree is 2")
CALL OK(obj%varname%chars() .EQ. "x", "varname is x")
CALL OK(obj%uid .NE. 0_I4B, "uid is set")

! Test 2: equal monomials have equal uids, others differ
BLOCK
  TYPE(Monomial1D_) :: same, other

  CALL same%Initiate(degree=2_I4B, varname="x")
  CALL other%Initiate(degree=3_I4B, varname="x")
  CALL OK(same%uid .EQ. obj%uid, "x^2 and x^2 have one uid")
  CALL OK(other%uid .NE. obj%uid, "x^2 and x^3 have other uids")
END BLOCK

! Test 3: Initiate again overwrites the old data
BLOCK
  CALL obj%Initiate(degree=0_I4B, varname="t")
  CALL OK(obj%GetDegree() .EQ. 0_I4B, "degree is 0")
  CALL OK(obj%varname%chars() .EQ. "t", "varname is t")
END BLOCK

END PROGRAM main
