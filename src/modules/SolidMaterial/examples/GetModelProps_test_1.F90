!> author: Shion Shimizu
! date: 2026-12-06
! summary: Parameters of the model of a solid material at points
!
! Linear elasticity: the parameters are [K, G] from E and nu. A constant
! material gives the same values at every point, a function of space
! gives the values of each point. Values that the model refuses are
! counted, and a material without a model has no parameters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/model_props.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 3)

CALL e%SetQuietMode(math%yes)

xij = 0.0_DFP
xij(1, :) = [0.0_DFP, 0.5_DFP, 1.0_DFP]

CALL TestConstant()
CALL TestSpace()
CALL TestRefused()
CALL TestNoModel()

CONTAINS

!> Test 1: constant E = 200, nu = 0.25: K = 400/3, G = 80 at all points

SUBROUTINE TestConstant()
  TYPE(SolidMaterial_) :: obj
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol, nbad
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="constant", filename=filename)
  CALL obj%GetModelProps(xij=xij, ans=ans, nrow=nrow, ncol=ncol, &
                         nbad=nbad, msg=msg)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3 .AND. nbad .EQ. 0 .AND. &
          ALL(ABS(ans(1, :) - 400.0_DFP / 3.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(2, :) - 80.0_DFP) .LT. tol), &
          "GetModelProps: constant")
  CALL obj%DEALLOCATE()
END SUBROUTINE TestConstant

!> Test 2: E = 100 (1 + x): G = 40 (1 + x) at each point

SUBROUTINE TestSpace()
  TYPE(SolidMaterial_) :: obj
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol, nbad
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="spaceE", filename=filename)
  CALL obj%GetModelProps(xij=xij, ans=ans, nrow=nrow, ncol=ncol, &
                         nbad=nbad, msg=msg)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3 .AND. nbad .EQ. 0 .AND. &
          ALL(ABS(ans(2, :) - 40.0_DFP * (1.0_DFP + xij(1, :))) .LT. tol), &
          "GetModelProps: function of space")
  CALL obj%DEALLOCATE()
END SUBROUTINE TestSpace

!> Test 3: nu = 0.6 is refused at every point, with a reason

SUBROUTINE TestRefused()
  TYPE(SolidMaterial_) :: obj
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol, nbad
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="badNu", filename=filename)
  CALL obj%GetModelProps(xij=xij, ans=ans, nrow=nrow, ncol=ncol, &
                         nbad=nbad, msg=msg)
  CALL OK(nbad .EQ. 3 .AND. LEN(msg) .GT. 0, "GetModelProps: refused")
  CALL obj%DEALLOCATE()
END SUBROUTINE TestRefused

!> Test 4: no model, no parameters

SUBROUTINE TestNoModel()
  TYPE(SolidMaterial_) :: obj
  REAL(DFP) :: ans(2, 3)
  INTEGER(I4B) :: nrow, ncol, nbad
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="noModel", filename=filename)
  CALL obj%GetModelProps(xij=xij, ans=ans, nrow=nrow, ncol=ncol, &
                         nbad=nbad, msg=msg)
  CALL OK(nrow .EQ. 0 .AND. nbad .EQ. 0, "GetModelProps: no model")
  CALL obj%DEALLOCATE()
END SUBROUTINE TestNoModel
END PROGRAM main
