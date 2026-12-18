!> author: Shion Shimizu
! date: 2026-12-18
! summary: Export stores fieldType as a string under StringR0
!
! The HDF5 layout is group/<TypeName><Rank>/<name>. fieldType is a
! string, so Export writes it to group/StringR0/fieldType, and Import
! reads it from there.
!
! The field is a constant scalar field with the value 5. A constant
! field stores one element; Get of any element returns its value only
! if fieldType is read correctly.
!
! The test exports the field to Export_test_2.h5, checks the layout,
! and imports the file.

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
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/small_tri3_mesh.h5"
CHARACTER(*), PARAMETER :: fileA = "Export_test_2.h5"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile, h5
TYPE(FEMesh_), TARGET :: amesh
TYPE(MeshField_) :: obj
TYPE(FEVariable_) :: fevar
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=meshFileName, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

CALL obj%Initiate( &
  name="c", fieldType=fieldopt%constant, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%constant, rank=fevaropt%scalar, s=[1], mesh=amesh)
fevar = NodalVariable(5.0_DFP, TypeFEVariableScalar, &
                      TypeFEVariableConstant)
CALL obj%Insert(globalElement=1, islocal=math%yes, fevar=fevar)

CALL h5%Initiate(fileName=fileA, MODE="NEW")
CALL h5%OPEN()
CALL obj%Export(hdf5=h5, group="/f")
CALL h5%DEALLOCATE()

! Test 1: the layout of the new file
BLOCK
  TYPE(String) :: strval
  CALL h5%Initiate(fileName=fileA, MODE="READ")
  CALL h5%OPEN()
  CALL OK(h5%PathExists("/f/StringR0/fieldType"), &
          "Export: StringR0/fieldType")
  CALL OK(.NOT. h5%PathExists("/f/IntR0/fieldType"), &
          "Export: no IntR0/fieldType")
  IF (h5%PathExists("/f/StringR0/fieldType")) THEN
    CALL h5%READ(dsetname="/f/StringR0/fieldType", vals=strval)
    CALL OK(strval%chars() .EQ. fieldopt%ToString(fieldopt%constant), &
            "Export: fieldType value")
  END IF
  CALL h5%DEALLOCATE()
END BLOCK

! Test 2: Import of the file
CALL OK(ImportAndCheck(fileA), "Import: fieldType from StringR0")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Import file into a new field; Get of every element must give 5
FUNCTION ImportAndCheck(filename) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename
  LOGICAL(LGT) :: ans
  TYPE(MeshField_) :: obj2
  TYPE(HDF5File_) :: f
  TYPE(FEVariable_) :: found
  INTEGER(I4B) :: iel

  CALL f%Initiate(fileName=filename, MODE="READ")
  CALL f%OPEN()
  CALL obj2%IMPORT(hdf5=f, group="/f", mesh=amesh)
  CALL f%DEALLOCATE()

  ans = .TRUE.
  DO iel = 1, telements
    CALL obj2%Get(globalElement=iel, islocal=math%yes, fevar=found)
    ans = ans .AND. (found%len .EQ. 1)
    IF (found%len .EQ. 1) ans = ans .AND. ABS(found%val(1) - 5.0_DFP) &
                                .LT. tol
  END DO
  CALL obj2%DEALLOCATE()
END FUNCTION ImportAndCheck

END PROGRAM main
