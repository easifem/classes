!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display the content of a mesh field
!
! Display prints the options and the internal arrays of a mesh field.
! For a field which is not initiated it prints isInit only. The output
! is written to a scratch file here, and the test checks that it is
! not empty.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FEVariable_Method, ONLY: NodalVariable
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

! Test 1: a field which is not initiated prints a short message
BLOCK
  INTEGER(I4B) :: nlines
  nlines = CountLines(obj)
  CALL OK(nlines .GT. 0, "Display (not initiated)")
END BLOCK

! Test 2: an initiated field prints its options and arrays
BLOCK
  TYPE(FEVariable_) :: fevar
  INTEGER(I4B) :: n1, n2

  n1 = CountLines(obj)

  CALL obj%Initiate( &
    name="scalarMeshField", fieldType=fieldopt%constant, &
    engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
    varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)
  fevar = NodalVariable(10.0_DFP, TypeFEVariableScalar, &
                        TypeFEVariableConstant)
  CALL obj%Insert(globalElement=1, islocal=math%yes, fevar=fevar)

  n2 = CountLines(obj)
  CALL OK(n2 .GT. n1, "Display (initiated)")
END BLOCK

! Test 3: Display to the screen
BLOCK
  CALL obj%Display(msg="obj: ")
  CALL OK(obj%IsInitiated(), "Display to screen")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Display obj in a scratch file and count the lines
FUNCTION CountLines(afield) RESULT(ans)
  TYPE(MeshField_), INTENT(INOUT) :: afield
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: aline, iomsg

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL afield%Display(msg="obj: ", unitNo=unitNo)
  REWIND (unitNo)
  ans = 0
  readloop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) aline
    IF (ios .NE. 0) EXIT readloop
    ans = ans + 1
  END DO readloop
  CLOSE (unitNo)
END FUNCTION CountLines

END PROGRAM main
