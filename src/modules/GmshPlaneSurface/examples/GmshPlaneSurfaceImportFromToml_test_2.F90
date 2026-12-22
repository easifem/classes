!> author: Shion Shimizu
! date: 2026-12-22
! summary: GmshPlaneSurfaceImportFromToml prints the array when printToml
!
! With printToml = yes, GmshPlaneSurfaceImportFromToml(tomlName,
! filename) prints each table of the array [[surfaces]] of
! GmshPlaneSurface.toml to the screen ("toml config = surfaces(1)" and
! its keys, and so on) before it reads the surfaces. A missing key
! prints nothing and still gives a vector of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurfaceImportFromToml
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurfacePointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshPlaneSurface.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = yes prints the array and reads the surfaces
BLOCK
  TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE :: obj(:)
  INTEGER(I4B) :: ii

  CALL GmshPlaneSurfaceImportFromToml(obj=obj, tomlName="surfaces", &
                                      filename=filename, printToml=math%yes)
  CALL OK(SIZE(obj) .EQ. 2_I4B, "print yes: two surfaces")
  CALL OK(obj(2)%ptr%GetIndx() .EQ. 2, "print yes: surface 2 tag")

  DO ii = 1, SIZE(obj)
    DEALLOCATE (obj(ii)%ptr)
  END DO
  DEALLOCATE (obj)
END BLOCK

! Test 2: a missing key with printToml = yes gives no surface
BLOCK
  TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE :: obj(:)

  CALL GmshPlaneSurfaceImportFromToml(obj=obj, tomlName="nothing", &
                                      filename=filename, printToml=math%yes)
  CALL OK(SIZE(obj) .EQ. 0_I4B, "missing key: no surface")
END BLOCK

END PROGRAM main
