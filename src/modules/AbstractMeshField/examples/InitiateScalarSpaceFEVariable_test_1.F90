!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Make a scalar space FEVariable from a mesh field
!
! InitiateScalarSpaceFEVariable takes only defineOn from the mesh field.
! A nodal field gives a nodal FEVariable, and a quadrature field gives a
! quadrature FEVariable. The result is scalar also for a vector field.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nns = 3, nips = 4
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: nodalField, quadField, vectorField

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

CALL nodalField%Initiate( &
  name="nodalField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)

CALL quadField%Initiate( &
  name="quadField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%quadrature, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nips], mesh=amesh)

CALL vectorField%Initiate( &
  name="vectorField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%quadrature, &
  varType=fevaropt%space, rank=fevaropt%vector, s=[nsd, nips], &
  mesh=amesh)

! Test 1: a nodal field gives a nodal variable
BLOCK
  TYPE(FEVariable_) :: fevar
  CALL nodalField%InitiateScalarSpaceFEVariable(ans=fevar, tsize=nns)
  CALL OK(IsScalarSpace(fevar, fevaropt%nodal, nns), "nodal field")
END BLOCK

! Test 2: a quadrature field gives a quadrature variable
BLOCK
  TYPE(FEVariable_) :: fevar
  CALL quadField%InitiateScalarSpaceFEVariable(ans=fevar, tsize=nips)
  CALL OK(IsScalarSpace(fevar, fevaropt%quadrature, nips), &
          "quadrature field")
END BLOCK

! Test 3: a vector field also gives a scalar variable
BLOCK
  TYPE(FEVariable_) :: fevar
  CALL vectorField%InitiateScalarSpaceFEVariable(ans=fevar, tsize=nips)
  CALL OK(IsScalarSpace(fevar, fevaropt%quadrature, nips), "vector field")
END BLOCK

! Test 4: a second call replaces the old properties, size and values
BLOCK
  TYPE(FEVariable_) :: fevar
  CALL quadField%InitiateScalarSpaceFEVariable(ans=fevar, tsize=nips)
  fevar%val(1:nips) = 5.0_DFP
  CALL nodalField%InitiateScalarSpaceFEVariable(ans=fevar, tsize=nns)
  CALL OK(IsScalarSpace(fevar, fevaropt%nodal, nns), "second call")
END BLOCK

CALL vectorField%DEALLOCATE()
CALL quadField%DEALLOCATE()
CALL nodalField%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

! True if fevar is a scalar space variable with tsize zero values
FUNCTION IsScalarSpace(fevar, defineOn, tsize) RESULT(ans)
  TYPE(FEVariable_), INTENT(IN) :: fevar
  INTEGER(I4B), INTENT(IN) :: defineOn
  INTEGER(I4B), INTENT(IN) :: tsize
  LOGICAL(LGT) :: ans

  ans = fevar%isInit &
        .AND. (fevar%defineOn .EQ. defineOn) &
        .AND. (fevar%rank .EQ. fevaropt%scalar) &
        .AND. (fevar%varType .EQ. fevaropt%space) &
        .AND. (fevar%len .EQ. tsize) &
        .AND. (fevar%s(1) .EQ. tsize)
  IF (ans) ans = ALL(ABS(fevar%val(1:tsize)) .LT. tol)
END FUNCTION IsScalarSpace

END PROGRAM main
