!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set the DOF data of a node field with SetParam
!
! AbstractNodeFieldSetParam copies each present argument into the
! matching component of the field. The absent arguments, the DOF
! object and the vector of values are not changed. x is a ScalarField_
! with six DOFs, one physical variable "u", spaceCompo = timeCompo = 1.

PROGRAM main
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldSetParam
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractNodeField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: x
CHARACTER(1) :: names(1)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: names of the physical variables
BLOCK
  CALL AbstractNodeFieldSetParam(obj=x, dof_names_char=["v"])
  CALL x%GetPhysicalNames(names)
  CALL OK(names(1) .EQ. "v", "SetParam: dof_names_char")
END BLOCK

! Test 2: space and time components
BLOCK
  CALL AbstractNodeFieldSetParam(obj=x, dof_spaceCompo=[2], &
                                 dof_timeCompo=[3])
  CALL OK(ALL(x%GetSpaceCompo(1) .EQ. [2]), "SetParam: dof_spaceCompo")
  CALL OK(ALL(x%GetTimeCompo(1) .EQ. [3]), "SetParam: dof_timeCompo")
END BLOCK

! Test 3: number of nodes, of physical variables, storage format
BLOCK
  CALL AbstractNodeFieldSetParam(obj=x, dof_tNodes=[4], &
                                 dof_tPhysicalVars=1, dof_storageFMT=7)
  CALL OK(ALL(x%dof_tNodes .EQ. [4]), "SetParam: dof_tNodes")
  CALL OK(x%GetTotalPhysicalVars() .EQ. 1, "SetParam: dof_tPhysicalVars")
  CALL OK(x%dof_storageFMT .EQ. 7, "SetParam: dof_storageFMT")
  CALL OK(x%GetStorageFMT() .EQ. 7, "SetParam: GetStorageFMT")
END BLOCK

! Test 4: tSize changes Size, absent arguments are not changed
BLOCK
  CALL AbstractNodeFieldSetParam(obj=x, tSize=4)
  CALL OK(x%tSize .EQ. 4, "SetParam: tSize")
  CALL x%GetPhysicalNames(names)
  CALL OK(names(1) .EQ. "v", "SetParam: absent names unchanged")
  CALL OK(ALL(x%GetSpaceCompo(1) .EQ. [2]), &
          "SetParam: absent spaceCompo unchanged")
END BLOCK

CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
