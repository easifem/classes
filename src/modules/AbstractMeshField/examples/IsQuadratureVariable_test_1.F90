!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Check whether a mesh field holds quadrature values
!
! IsQuadratureVariable is true for a quadrature field and false for a
! nodal field. It is also false before Initiate and after
! DEALLOCATE.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nns = 3, nips = 4

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: nodalField, quadField

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

! Test 1: false before the field is initiated
BLOCK
  LOGICAL(LGT) :: found
  found = nodalField%IsQuadratureVariable()
  CALL OK(.NOT. found, "field not initiated")
END BLOCK

CALL nodalField%Initiate( &
  name="nodalField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)

CALL quadField%Initiate( &
  name="quadField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%quadrature, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nips], mesh=amesh)

! Test 2: nodal field
BLOCK
  LOGICAL(LGT) :: found
  found = nodalField%IsQuadratureVariable()
  CALL OK(.NOT. found, "nodal field")
END BLOCK

! Test 3: quadrature field
BLOCK
  LOGICAL(LGT) :: found
  found = quadField%IsQuadratureVariable()
  CALL OK(found, "quadrature field")
END BLOCK

! Test 4: false after the field is deallocated
BLOCK
  LOGICAL(LGT) :: found
  CALL quadField%DEALLOCATE()
  found = quadField%IsQuadratureVariable()
  CALL OK(.NOT. found, "field deallocated")
END BLOCK

CALL quadField%DEALLOCATE()
CALL nodalField%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
