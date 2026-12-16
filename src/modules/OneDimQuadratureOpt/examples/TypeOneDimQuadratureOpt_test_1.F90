!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: TypeOneDimQuadratureOpt is a constant with the default options
!
! The constant `default` below compiles only if
! `TypeOneDimQuadratureOpt` is a `PARAMETER`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE OneDimQuadratureOpt_Class, ONLY: TypeOneDimQuadratureOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_), PARAMETER :: default = TypeOneDimQuadratureOpt
TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a copy of the constant has the default options
BLOCK
  INTEGER(I4B) :: qtype, order, nips
  REAL(DFP) :: coord(1, 2)
  CHARACTER(1) :: domain
  CALL obj%Copy(default)
  CALL obj%GetParam(quadratureType=qtype, order=order, nips=nips, &
                    refelemCoord=coord, refelemDomain=domain)
  CALL OK(qtype .EQ. qpopt%GaussLegendre, "type is GaussLegendre")
  CALL OK(order .EQ. 0_I4B, "order is 0")
  CALL OK(nips .EQ. 0_I4B, "nips is 0")
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. 1.0E-12_DFP .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "coord is [-1,1]")
  CALL OK(domain .EQ. "B", "domain is B")
END BLOCK

! Test 2: changing the copy does not change what Deallocate restores
BLOCK
  INTEGER(I4B) :: nips
  CALL obj%SetNips(nips=4_I4B)
  CALL obj%DEALLOCATE()
  CALL obj%GetParam(nips=nips)
  CALL OK(nips .EQ. 0_I4B, "Deallocate: nips is 0")
END BLOCK

END PROGRAM main
