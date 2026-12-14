!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a space-time scalar field from a toml table
!
! ImportFromToml_test_1.toml has two fields on the same space FEDOF
! (order 1 Lagrange, six DOFs):
!
!- [w] has no time FEDOF, so timeCompo = 3 is read from the table,
!- [x] has a time FEDOF of order 1, so timeCompo = 2 is its total DOF
!  and the key timeCompo = 3 is not used.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_) :: w, x

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")

! Test 1: no time FEDOF, timeCompo from the table
BLOCK
  CALL w%ImportFromToml(tomlName="w", filename=tomlFileName, &
                        fedof=fedof, geofedof=geofedof, dom=dom)
  CALL OK(w%IsInitiated(), "w: IsInitiated")
  CALL OK(fedof%IsInitiated(), "w: fedof initiated from the table")
  CALL OK(w%timeCompo .EQ. 3, "w: timeCompo from the table")
  CALL OK(ALL(w%idofs .EQ. [1, 2, 3]), "w: idofs")
  CALL OK(w%SIZE() .EQ. 18, "w: Size = 6 * 3")
END BLOCK

! Test 2: the time FEDOF gives timeCompo
BLOCK
  CALL x%ImportFromToml(tomlName="x", filename=tomlFileName, &
                        fedof=fedof, geofedof=geofedof, &
                        timefedof=timefedof, dom=dom)
  CALL OK(timefedof%IsInitiated(), "x: timefedof initiated")
  CALL OK(x%timeCompo .EQ. 2, "x: timeCompo from timefedof")
  CALL OK(ALL(x%idofs .EQ. [1, 2]), "x: idofs")
  CALL OK(x%SIZE() .EQ. 12, "x: Size = 6 * 2")
END BLOCK

CALL x%DEALLOCATE()
CALL w%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
