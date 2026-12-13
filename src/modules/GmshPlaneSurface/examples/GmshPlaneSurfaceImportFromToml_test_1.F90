!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a vector of plane surfaces from a TOML file
!
! GmshPlaneSurfaceImportFromToml(obj, tomlName, filename) reads the
! array of tables tomlName and makes one GmshPlaneSurface_ per table.
! If obj is not allocated, it is allocated with one entry per table.
! If the key is missing, obj gets size 0.
!
! The array [[surfaces]] in GmshPlaneSurface.toml has two surfaces:
! tag 1 with outer loop 1, and tag 2 with outer loop 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurfaceImportFromToml
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurfacePointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshPlaneSurface.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: two surfaces
BLOCK
  TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE :: obj(:)
  TYPE(GmshCurveLoop_) :: loop
  INTEGER(I4B) :: ii

  CALL GmshPlaneSurfaceImportFromToml(obj=obj, tomlName="surfaces", &
                                      filename=filename)
  CALL OK(SIZE(obj) .EQ. 2_I4B, "two surfaces")
  CALL OK(obj(1)%ptr%GetIndx() .EQ. 1, "surface 1 has tag 1")
  CALL OK(obj(2)%ptr%GetIndx() .EQ. 2, "surface 2 has tag 2")
  loop = obj(2)%ptr%GetOuterloop()
  CALL OK(ALL(loop%GetCurveId() .EQ. [5, 6, 7, 8]), &
          "surface 2: curves 5 to 8")

  DO ii = 1, SIZE(obj)
    DEALLOCATE (obj(ii)%ptr)
  END DO
  DEALLOCATE (obj)
END BLOCK

! Test 2: a missing key gives no surface
BLOCK
  TYPE(GmshPlaneSurfacePointer_), ALLOCATABLE :: obj(:)

  CALL GmshPlaneSurfaceImportFromToml(obj=obj, tomlName="nothing", &
                                      filename=filename)
  CALL OK(SIZE(obj) .EQ. 0_I4B, "no surface")
END BLOCK

END PROGRAM main
