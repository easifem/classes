!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a QuadratureOpt from a table of a TOML file
!
! ImportFromToml(tomlName, filename) opens the TOML file, finds the
! table tomlName and reads its keys. The file
! ImportFromToml_test_1.toml has two tables:
!
! [quadOpt1]
! isHomogeneous = true
! quadratureType = "GaussLegendreLobatto"
! order = 2
!
! [quadOpt2]
! isHomogeneous = false
! quadratureType = ["GaussLegendre", "GaussLegendreLobatto"]
! nips = [2, 3]
! alpha = [0.5, 1.0]
! nsd = 2
!
! The topology and the dimensions can also come from the arguments.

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

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: one rule and order for all directions
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3), order(3), topoType
  LOGICAL(LGT) :: isHomogeneous, isOrder, isNips

  CALL obj%ImportFromToml(tomlName="quadOpt1", filename=filename, &
                          topoType=elemopt%line, nsd=1, xidim=1)
  CALL obj%GetParam(isHomogeneous=isHomogeneous, quadratureType=qt, &
                    order=order, isOrder=isOrder, isNips=isNips, &
                    topoType=topoType)
  CALL OK(isHomogeneous, "ImportFromToml: [quadOpt1] isHomogeneous")
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendreLobatto), &
          "ImportFromToml: [quadOpt1] quadratureType")
  CALL OK(ALL(order .EQ. 2), "ImportFromToml: [quadOpt1] order")
  CALL OK(isOrder .AND. (.NOT. isNips), &
          "ImportFromToml: [quadOpt1] isOrder")
  CALL OK(topoType .EQ. elemopt%line, &
          "ImportFromToml: [quadOpt1] topoType from argument")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: one rule and number of points per direction
BLOCK
  TYPE(QuadratureOpt_) :: obj
  INTEGER(I4B) :: qt(3), nips(3), nsd
  REAL(DFP) :: alpha(3)
  LOGICAL(LGT) :: isHomogeneous, isNips

  CALL obj%ImportFromToml(tomlName="quadOpt2", filename=filename)
  CALL obj%GetParam(isHomogeneous=isHomogeneous, quadratureType=qt, &
                    nips=nips, alpha=alpha, isNips=isNips, nsd=nsd)
  CALL OK(.NOT. isHomogeneous, "ImportFromToml: [quadOpt2] isHomogeneous")
  CALL OK(qt(1) .EQ. ipopt%GaussLegendre .AND. &
          qt(2) .EQ. ipopt%GaussLegendreLobatto, &
          "ImportFromToml: [quadOpt2] quadratureType")
  CALL OK(nips(1) .EQ. 2 .AND. nips(2) .EQ. 3, &
          "ImportFromToml: [quadOpt2] nips")
  CALL OK(isNips, "ImportFromToml: [quadOpt2] isNips")
  CALL OK(ABS(alpha(2) - 1.0_DFP) .LT. tol, &
          "ImportFromToml: [quadOpt2] alpha")
  CALL OK(nsd .EQ. 2, "ImportFromToml: [quadOpt2] nsd")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
