!> author: Shion Shimizu
! date: 2026-12-18
! summary: Export stores fieldType as a string under StringR0
!
! The HDF5 layout is group/<TypeName><Rank>/<name>. fieldType is a
! string, so Export writes it to group/StringR0/fieldType. Import reads
! it from there, and from group/IntR0/fieldType for a file written by
! an older Export.
!
! The field is a constant scalar field with the value 5. A constant
! field stores one element; Get of any element returns its value only
! if fieldType is read correctly.
!
! The test exports the field to Export_test_2a.h5. It then copies every
! dataset to Export_test_2b.h5, with fieldType under IntR0 (the old
! layout), and imports both files.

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
CHARACTER(*), PARAMETER :: fileA = "Export_test_2a.h5", &
                           fileB = "Export_test_2b.h5"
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

! Test 2: Import of the new file
CALL OK(ImportAndCheck(fileA), "Import: new layout")

! Test 3: Import of a file in the old layout
CALL WriteOldLayout()
CALL OK(ImportAndCheck(fileB), "Import: old layout (IntR0/fieldType)")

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

! Copy every dataset of fileA to fileB, with fieldType under IntR0
SUBROUTINE WriteOldLayout()
  TYPE(HDF5File_) :: a, b
  TYPE(String) :: sval
  LOGICAL(LGT) :: lval
  INTEGER(I4B) :: ival, ii
  INTEGER(I4B), ALLOCATABLE :: ivec(:)
  REAL(DFP), ALLOCATABLE :: rvec(:)
  CHARACTER(*), PARAMETER :: ints(5) = [CHARACTER(10) :: "tSize", &
                             "defineOn", "rank", "varType", "totalShape"]
  CHARACTER(*), PARAMETER :: ivecs(4) = [CHARACTER(9) :: "maxShape", &
                             "ss", "indxShape", "indxVal"]
  CHARACTER(*), PARAMETER :: strs(2) = [CHARACTER(6) :: "name", "engine"]

  CALL a%Initiate(fileName=fileA, MODE="READ")
  CALL a%OPEN()
  CALL b%Initiate(fileName=fileB, MODE="NEW")
  CALL b%OPEN()

  CALL a%READ(dsetname="/f/BoolR0/isInit", vals=lval)
  CALL b%WRITE(dsetname="/f/BoolR0/isInit", vals=lval)

  CALL a%READ(dsetname="/f/StringR0/fieldType", vals=sval)
  CALL b%WRITE(dsetname="/f/IntR0/fieldType", vals=sval)

  DO ii = 1, SIZE(strs)
    CALL a%READ(dsetname="/f/StringR0/"//TRIM(strs(ii)), vals=sval)
    CALL b%WRITE(dsetname="/f/StringR0/"//TRIM(strs(ii)), vals=sval)
  END DO

  DO ii = 1, SIZE(ints)
    CALL a%READ(dsetname="/f/IntR0/"//TRIM(ints(ii)), vals=ival)
    CALL b%WRITE(dsetname="/f/IntR0/"//TRIM(ints(ii)), vals=ival)
  END DO

  DO ii = 1, SIZE(ivecs)
    IF (.NOT. a%PathExists("/f/IntR1/"//TRIM(ivecs(ii)))) CYCLE
    CALL a%READ(dsetname="/f/IntR1/"//TRIM(ivecs(ii)), vals=ivec)
    CALL b%WRITE(dsetname="/f/IntR1/"//TRIM(ivecs(ii)), vals=ivec)
  END DO

  IF (a%PathExists("/f/RealR1/val")) THEN
    CALL a%READ(dsetname="/f/RealR1/val", vals=rvec)
    CALL b%WRITE(dsetname="/f/RealR1/val", vals=rvec)
  END IF

  CALL a%DEALLOCATE()
  CALL b%DEALLOCATE()
END SUBROUTINE WriteOldLayout

END PROGRAM main
