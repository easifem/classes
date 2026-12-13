!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a plane surface from a TOML file
!
! ImportFromToml(tomlName, filename) reads the table tomlName from the
! file and sets the surface. The table has the keys
!
! - id: tag of the surface, default 0
! - outerloop: a curve loop table (id, curve or line, reorient)
! - innerloops: an optional array of curve loop tables
!
! The table [surface] in GmshPlaneSurface.toml is:
!
!   [surface]
!   id = 3
!   [surface.outerloop]
!   id = 1
!   curve = [1, 2, 3, 4]

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshPlaneSurface.toml"
TYPE(GmshPlaneSurface_) :: obj
TYPE(GmshCurveLoop_) :: loop

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="surface", filename=filename)

! Test 1: surface tag
CALL OK(obj%GetIndx() .EQ. 3, "surface tag is 3")

! Test 2: outer loop
loop = obj%GetOuterloop()
CALL OK(loop%GetIndx() .EQ. 1_I4B, "outer loop tag is 1")
CALL OK(ALL(loop%GetCurveId() .EQ. [1, 2, 3, 4]), "curves 1 to 4")

! Test 3: no innerloops key gives no inner loop
CALL OK(SIZE(obj%GetInnerloops()) .EQ. 0_I4B, "no inner loop")

END PROGRAM main
