!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the values of selected nodes in an FEVariable
!
! Get(VALUE=fevar, globalNode, islocal) returns a nodal, scalar,
! space-time FEVariable. Its values are stored as val(j, a): node
! globalNode(j), time component a (space first), so fevar%s(1:2) =
! [SIZE(globalNode), timeCompo].
!
! The field has six nodes and two time components; the value of node
! i at time component a is 10 * a + i.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: FEVariable_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_) :: u
REAL(DFP) :: src(12)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

! DOF format: entries 1-6 are time component 1, entries 7-12 time 2
DO ii = 1, 6
  src(ii) = 10.0_DFP + REAL(ii, DFP)
  src(ii + 6) = 20.0_DFP + REAL(ii, DFP)
END DO
CALL u%SetMultiple(istart=1, iend=12, stride=1, VALUE=src)

! Test 1: three nodes, shape of the FEVariable
BLOCK
  TYPE(FEVariable_) :: fevar
  CALL u%Get(VALUE=fevar, globalNode=[5, 1, 3], islocal=math%yes)
  CALL OK(ALL(fevar%s(1:2) .EQ. [3, 2]), "three nodes: shape")
  ! nodes 5, 1, 3 at time 1, then at time 2
  CALL OK(ALL(ABS(fevar%val(1:6) - [15.0_DFP, 11.0_DFP, 13.0_DFP, &
                                    25.0_DFP, 21.0_DFP, 23.0_DFP]) &
              .LT. tol), "three nodes: values")
END BLOCK

! Test 2: one node
BLOCK
  TYPE(FEVariable_) :: fevar
  CALL u%Get(VALUE=fevar, globalNode=[6], islocal=math%yes)
  CALL OK(ALL(fevar%s(1:2) .EQ. [1, 2]), "one node: shape")
  CALL OK(ALL(ABS(fevar%val(1:2) - [16.0_DFP, 26.0_DFP]) .LT. tol), &
          "one node: values")
END BLOCK

! Test 3: GetFEVariable gives the same FEVariable
BLOCK
  TYPE(FEVariable_) :: fevar, fevar2
  CALL u%Get(VALUE=fevar, globalNode=[2, 4], islocal=math%yes)
  CALL u%GetFEVariable(globalNode=[2, 4], islocal=math%yes, &
                       VALUE=fevar2)
  CALL OK(ALL(fevar2%s(1:2) .EQ. fevar%s(1:2)), "GetFEVariable: shape")
  CALL OK(ALL(ABS(fevar2%val(1:4) - fevar%val(1:4)) .LT. tol), &
          "GetFEVariable: values")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
