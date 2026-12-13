!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a plane surface with a hole from a TOML table
!
! ImportFromToml(table) reads the surface from a TOML table that the
! caller already has. Here the table comes from GetValue of
! TomlUtility; the key surfaceWithHole holds a surface with one inner
! loop:
!
!   [surfaceWithHole]
!   id = 5
!   [surfaceWithHole.outerloop]
!   id = 1
!   curve = [1, 2, 3, 4]
!   [[surfaceWithHole.innerloops]]
!   id = 2
!   curve = [5, 6, 7, 8]

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshCurveLoop_Class, ONLY: GmshCurveLoop_
USE GmshPlaneSurface_Class, ONLY: GmshPlaneSurface_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshPlaneSurface.toml"
TYPE(GmshPlaneSurface_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
CLASS(GmshCurveLoop_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()
CALL toml_get(table, "surfaceWithHole", node)
CALL OK(ASSOCIATED(node), "table surfaceWithHole found")

CALL obj%ImportFromToml(table=node)

! Test 1: surface tag
CALL OK(obj%GetIndx() .EQ. 5, "surface tag is 5")

! Test 2: one inner loop with tag 2 and curves 5 to 8
CALL OK(SIZE(obj%GetInnerloops()) .EQ. 1_I4B, "one inner loop")
ptr => obj%GetInnerloopPointer(1_I4B)
CALL OK(ptr%GetIndx() .EQ. 2_I4B, "inner loop tag is 2")
CALL OK(ALL(ptr%GetCurveId() .EQ. [5, 6, 7, 8]), "curves 5 to 8")

ptr => NULL()
node => NULL()
DEALLOCATE (table)
END PROGRAM main
