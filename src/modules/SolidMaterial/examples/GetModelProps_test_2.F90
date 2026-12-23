!> author: Shion Shimizu
! date: 2026-12-19
! summary: GetModelProps with a function of space of 4 arguments
!
! By the easifem convention a user function takes (x, y, z, t), so a
! function of space may have numArgs = 4. GetModelProps passes the
! points with a dummy t = 0. Here E = 100 (1 + x) + 1000 t and nu = 0.25
! give G = 40 (1 + x). Before the fix only (x, y, z) was passed: a
! debug build stopped and a release build read past the array.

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
TYPE(SolidMaterial_) :: obj
REAL(DFP) :: xij(3, 3), ans(2, 3)
INTEGER(I4B) :: nrow, ncol, nbad
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

xij = 0.0_DFP
xij(1, :) = [0.0_DFP, 0.5_DFP, 1.0_DFP]

CALL obj%ImportFromToml(tomlName="spaceE4", filename=filename)
CALL obj%GetModelProps(xij=xij, ans=ans, nrow=nrow, ncol=ncol, &
                       nbad=nbad, msg=msg)
CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3 .AND. nbad .EQ. 0, &
        "GetModelProps: numArgs = 4, sizes")
CALL OK(ALL(ABS(ans(2, :) - 40.0_DFP * (1.0_DFP + xij(1, :))) .LT. tol), &
        "GetModelProps: numArgs = 4, G = 40 (1 + x), dummy t = 0")
CALL obj%DEALLOCATE()
IF (ALLOCATED(msg)) DEALLOCATE (msg)
END PROGRAM main
