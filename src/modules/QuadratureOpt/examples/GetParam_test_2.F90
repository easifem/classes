!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the number of points and the reference element
!
! GetParam returns the number of integration points as integers, as an
! array (nips) or for one direction (nips1, nips2, nips3). It also
! returns xidim, refelemDomain and refelemCoord.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: xij(2, 3) = RESHAPE( &
                        [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
                         0.0_DFP, 1.0_DFP], [2, 3])
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(isHomogeneous=math%no, &
                  quadratureType=[ipopt%GaussLegendre, &
                                  ipopt%GaussLegendre, &
                                  ipopt%GaussLegendre], &
                  nips=[2, 3, 4], topoType=elemopt%triangle, nsd=3, &
                  xidim=2, refelemDomain="U", refelemCoord=xij)

! Test 1: number of points in one direction, as integers
BLOCK
  INTEGER(I4B) :: n1, n2, n3
  CALL obj%GetParam(nips1=n1, nips2=n2, nips3=n3)
  CALL OK(n1 .EQ. 2, "GetParam: nips1")
  CALL OK(n2 .EQ. 3, "GetParam: nips2")
  CALL OK(n3 .EQ. 4, "GetParam: nips3")
END BLOCK

! Test 2: the array form gives the same numbers
BLOCK
  INTEGER(I4B) :: nips(3)
  CALL obj%GetParam(nips=nips)
  CALL OK(ALL(nips .EQ. [2, 3, 4]), "GetParam: nips")
END BLOCK

! Test 3: xidim and the domain of the reference element
BLOCK
  INTEGER(I4B) :: xidim
  CHARACTER(1) :: refelemDomain
  CALL obj%GetParam(xidim=xidim, refelemDomain=refelemDomain)
  CALL OK(xidim .EQ. 2, "GetParam: xidim")
  CALL OK(refelemDomain .EQ. "U", "GetParam: refelemDomain")
END BLOCK

! Test 4: coordinates, in an array that fits the element
BLOCK
  REAL(DFP) :: coord(2, 3)
  coord = -1.0_DFP
  CALL obj%GetParam(refelemCoord=coord)
  CALL OK(ALL(ABS(coord - xij) .LT. tol), "GetParam: refelemCoord")
END BLOCK

! Test 5: in a larger array, only 3 rows and 8 columns change
BLOCK
  REAL(DFP) :: coord(4, 9)
  coord = -1.0_DFP
  CALL obj%GetParam(refelemCoord=coord)
  CALL OK(ALL(ABS(coord(1:2, 1:3) - xij) .LT. tol), &
          "GetParam: refelemCoord in a larger array")
  CALL OK(ALL(ABS(coord(4, :) + 1.0_DFP) .LT. tol) .AND. &
          ALL(ABS(coord(:, 9) + 1.0_DFP) .LT. tol), &
          "GetParam: other entries keep their values")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
