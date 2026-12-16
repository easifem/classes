!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Reset a QuadratureOpt to the constant DefaultQuadratureOpt
!
! DefaultQuadratureOpt is a constant that holds the default options.
! Deallocate copies it into the object. The program also uses
! TypeQuadratureOpt of BaseType, which holds the quadrature codes. It
! imports all names of QuadratureOpt_Class to show that they do not clash.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
! allow(C121)
USE QuadratureOpt_Class
USE Test_Method, ONLY: OK
IMPLICIT NONE

! A constant expression: this line needs DefaultQuadratureOpt to be a
! PARAMETER
TYPE(QuadratureOpt_), PARAMETER :: defaultOpt = DefaultQuadratureOpt

TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the constant holds the default options
obj = defaultOpt
CALL CheckDefault("constant")

! Test 2: Deallocate restores the same options
CALL obj%Initiate(isHomogeneous=math%yes, nips=[3, 3, 3], nsd=2, &
                  quadratureType=[TypeQuadratureOpt%GaussLegendreLobatto])
CALL obj%DEALLOCATE()
CALL CheckDefault("Deallocate")

CONTAINS

SUBROUTINE CheckDefault(msg)
  CHARACTER(*), INTENT(IN) :: msg

  INTEGER(I4B) :: qt(3), nips(3), nsd
  LOGICAL(LGT) :: isHomogeneous, isNips

  CALL obj%GetParam(isHomogeneous=isHomogeneous, isNips=isNips, &
                    quadratureType=qt, nips=nips, nsd=nsd)
  CALL OK(.NOT. isHomogeneous .AND. .NOT. isNips, msg//": flags")
  CALL OK(ALL(qt .EQ. TypeQuadratureOpt%GaussLegendre), &
          msg//": quadratureType")
  CALL OK(ALL(nips .EQ. 0) .AND. nsd .EQ. 0, msg//": nips, nsd")
END SUBROUTINE CheckDefault

END PROGRAM main
