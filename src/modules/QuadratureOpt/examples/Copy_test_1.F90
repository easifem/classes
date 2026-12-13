!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy the options of one QuadratureOpt into another
!
! obj%Copy(obj2) copies every option of obj2 into obj.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadratureOpt_) :: obj, obj2

CALL e%SetQuietMode(math%yes)

CALL obj2%Initiate(isHomogeneous=math%no, &
                   quadratureType=[ipopt%GaussLegendreLobatto, &
                                   ipopt%GaussLegendre], &
                   nips=[3, 4], lambda=[0.25_DFP, 0.75_DFP], &
                   topoType=elemopt%quadrangle, nsd=2, xidim=2)
CALL obj%Copy(obj2)

! Test 1: flags and sizes
BLOCK
  LOGICAL(LGT) :: isHomogeneous, isNips
  INTEGER(I4B) :: nsd, topoType
  CALL obj%GetParam(isHomogeneous=isHomogeneous, isNips=isNips, nsd=nsd, &
                    topoType=topoType)
  CALL OK(.NOT. isHomogeneous, "Copy: isHomogeneous")
  CALL OK(isNips, "Copy: isNips")
  CALL OK(nsd .EQ. 2, "Copy: nsd")
  CALL OK(topoType .EQ. elemopt%quadrangle, "Copy: topoType")
END BLOCK

! Test 2: arrays
BLOCK
  INTEGER(I4B) :: qt(3), nips(3)
  REAL(DFP) :: lambda(3)
  CALL obj%GetParam(quadratureType=qt, nips=nips, lambda=lambda)
  CALL OK(qt(1) .EQ. ipopt%GaussLegendreLobatto .AND. &
          qt(2) .EQ. ipopt%GaussLegendre, "Copy: quadratureType")
  CALL OK(nips(1) .EQ. 3 .AND. nips(2) .EQ. 4, "Copy: nips")
  CALL OK(ABS(lambda(2) - 0.75_DFP) .LT. tol, "Copy: lambda")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
