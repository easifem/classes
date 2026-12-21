!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Import a block node field from a toml file, one domain
!
! The input is ImportFromToml_test_1.toml. All variables are on the same
! domain (six nodes, two Quadrangle4 elements).
!
!- u: V has order 2 (15 DOFs) and two space components, P has order 1 (6
!  DOFs) and one component. u has 2 * 15 + 6 = 36 values.
!- w: spaceCompo = 2 holds for both variables. The TimeFEDOFs of V and P
!  have 2 and 3 DOFs. w has 6 * 2 * 2 + 6 * 2 * 3 = 60 values.
!- s: A, B and C share one order 2 FEDOF. The absent key spaceCompo means
!  one component, and timeCompo = [1, 2, 1]. s has 15 * 4 = 60 values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
TYPE(FEDomain_) :: dom
TYPE(BlockNodeField_) :: u, w, s

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Test 1: one FEDOF for each variable
BLOCK
  TYPE(FEDOFPointer_), ALLOCATABLE :: fedof(:), geofedof(:)
  CHARACTER(1) :: names(2)

  CALL u%ImportFromToml(tomlName="u", fedof=fedof, geofedof=geofedof, &
                        dom=dom, filename=tomlFileName)
  CALL OK(u%IsInitiated(), "u: IsInitiated")
  CALL OK(u%GetName() .EQ. "u", "u: name")
  CALL OK(SIZE(fedof) .EQ. 2 .AND. SIZE(geofedof) .EQ. 2, &
          "u: one FEDOF for each variable")
  CALL OK(u%GetTotalPhysicalVars() .EQ. 2, "u: physical variables")
  CALL u%GetPhysicalNames(names)
  CALL OK(ALL(names .EQ. ["V", "P"]), "u: names of the variables")
  CALL OK(ALL(u%GetSpaceCompo(2) .EQ. [2, 1]), "u: spaceCompo")
  CALL OK(ALL(u%GetTimeCompo(2) .EQ. [1, 1]), "u: timeCompo")
  CALL OK(ALL(u%dof_tNodes .EQ. [15, 6]), "u: tNodes")
  CALL OK(u%SIZE() .EQ. 36, "u: size")
  CALL OK(ASSOCIATED(u%fedofs(1)%ptr, fedof(1)%ptr) .AND. &
          ASSOCIATED(u%fedofs(2)%ptr, fedof(2)%ptr), "u: fedofs")

  CALL u%DEALLOCATE()
  CALL FreeFEDOF(fedof)
  CALL FreeFEDOF(geofedof)
END BLOCK

! Test 2: one TimeFEDOF for each variable
BLOCK
  TYPE(FEDOFPointer_), ALLOCATABLE :: fedof(:), geofedof(:)
  TYPE(TimeFEDOFPointer_), ALLOCATABLE :: timefedof(:)
  INTEGER(I4B) :: ii

  CALL w%ImportFromToml(tomlName="w", fedof=fedof, geofedof=geofedof, &
                        timefedof=timefedof, dom=dom, &
                        filename=tomlFileName)
  CALL OK(SIZE(timefedof) .EQ. 2, "w: one TimeFEDOF for each variable")
  CALL OK(ALL(w%GetSpaceCompo(2) .EQ. [2, 2]), "w: spaceCompo")
  CALL OK(ALL(w%GetTimeCompo(2) .EQ. [2, 3]), "w: timeCompo")
  CALL OK(w%SIZE() .EQ. 60, "w: size")

  CALL w%DEALLOCATE()
  CALL FreeFEDOF(fedof)
  CALL FreeFEDOF(geofedof)
  DO ii = 1, 2
    CALL timefedof(ii)%ptr%DEALLOCATE()
    DEALLOCATE (timefedof(ii)%ptr)
  END DO
END BLOCK

! Test 3: one FEDOF for all variables
BLOCK
  TYPE(FEDOF_), TARGET :: fedof, geofedof

  CALL s%ImportFromToml(tomlName="s", fedof=fedof, geofedof=geofedof, &
                        dom=dom, filename=tomlFileName)
  CALL OK(s%GetTotalPhysicalVars() .EQ. 3, "s: physical variables")
  CALL OK(ALL(s%GetSpaceCompo(3) .EQ. [1, 1, 1]), "s: spaceCompo")
  CALL OK(ALL(s%GetTimeCompo(3) .EQ. [1, 2, 1]), "s: timeCompo")
  CALL OK(s%SIZE() .EQ. 60, "s: size")

  CALL s%DEALLOCATE()
  CALL fedof%DEALLOCATE()
  CALL geofedof%DEALLOCATE()
END BLOCK

CALL dom%DEALLOCATE()

CONTAINS

! free the FEDOFs that ImportFromToml allocated
SUBROUTINE FreeFEDOF(obj)
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)

  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(obj)
    CALL obj(ii)%ptr%DEALLOCATE()
    DEALLOCATE (obj(ii)%ptr)
  END DO
  DEALLOCATE (obj)
END SUBROUTINE FreeFEDOF
END PROGRAM main
