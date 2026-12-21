!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Make several matrix fields with one call
!
! InitiateMatrixFields allocates and initiates the fields of a vector of
! MatrixFieldPointer_. The mesh has two Quadrangle4 elements. The fields
! have order 1 (six nodes) or order 2 (15 nodes),
! two or one space components and three or two time components.
!
! - In test 1 all fields have the same setup.
! - In test 2 each field has its own engine and FEDOF. The engine
!   LIS_OMP gives a MatrixFieldLis_.
!
! The caller deallocates the fields and the pointers.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldFactory, ONLY: InitiateMatrixFields
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixField_Class, ONLY: MatrixField_
USE MatrixField_Class, ONLY: MatrixFieldPointer_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE MSHFile_Class, ONLY: MSHFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "InitiateMatrixFields_test_1.h5"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
TYPE(FEDOF_), TARGET :: fedof, geofedof, fedof2
TYPE(FEDOFPointer_) :: fedofs(2), geofedofs(2)
TYPE(MatrixFieldPointer_) :: obj(2)
TYPE(String) :: names(2), engines(2), props(2)
INTEGER(I4B) :: types(2), ii
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL MakeDomain("./meshdata/two_quads_a.msh.txt", h5Name, meshfile, dom)
CALL fedof%Initiate(order=1, dom=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    ipType=TypeQuadratureOpt%equidistance)
CALL geofedof%Initiate(order=1, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=TypeQuadratureOpt%equidistance)
CALL fedof2%Initiate(order=2, dom=dom, baseContinuity="H1", &
                     baseInterpolation="Lagrange", &
                     ipType=TypeQuadratureOpt%equidistance)

names(1) = "a"
names(2) = "b"

! Test 1: two fields with the same setup
BLOCK
  CALL InitiateMatrixFields( &
    obj=obj, names=names, matrixProps="UNSYM", spaceCompo=2, timeCompo=3, &
    fieldType=TypeFieldOpt%normal, engine="NATIVE_SERIAL", fedof=fedof, &
    geofedof=geofedof)

  CALL OK(obj(1)%ptr%name .EQ. "a", "same setup, a: name")
  CALL OK(obj(1)%ptr%GetEngineName() .EQ. "NATIVE_SERIAL", &
          "same setup, a: engine")
  CALL OK(ALL(obj(1)%ptr%SHAPE() .EQ. 36), "same setup, a: shape")
  isok = .FALSE.
  SELECT TYPE (field => obj(1)%ptr)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "same setup, a: type")
  CALL OK(obj(2)%ptr%name .EQ. "b", "same setup, b: name")
  CALL OK(obj(2)%ptr%GetEngineName() .EQ. "NATIVE_SERIAL", &
          "same setup, b: engine")
  CALL OK(ALL(obj(2)%ptr%SHAPE() .EQ. 36), "same setup, b: shape")
  isok = .FALSE.
  SELECT TYPE (field => obj(2)%ptr)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "same setup, b: type")

  DO ii = 1, 2
    CALL obj(ii)%ptr%DEALLOCATE()
    DEALLOCATE (obj(ii)%ptr)
    NULLIFY (obj(ii)%ptr)
  END DO
END BLOCK

! Test 2: one native and one LIS field, with different FEDOFs
BLOCK
  types = TypeFieldOpt%normal
  engines(1) = "NATIVE_SERIAL"
  engines(2) = "LIS_OMP"
  props(1) = "UNSYM"
  props(2) = "unsym"
  fedofs(1)%ptr => fedof
  fedofs(2)%ptr => fedof2
  geofedofs(1)%ptr => geofedof
  geofedofs(2)%ptr => geofedof

  CALL InitiateMatrixFields( &
    obj=obj, names=names, matrixProps=props, spaceCompo=[2_I4B, 1_I4B], &
    timeCompo=[3_I4B, 2_I4B], fieldType=types, engine=engines, &
    fedof=fedofs, geofedof=geofedofs)

  CALL OK(obj(1)%ptr%name .EQ. "a", "own setup, a: name")
  CALL OK(obj(1)%ptr%GetEngineName() .EQ. "NATIVE_SERIAL", &
          "own setup, a: engine")
  CALL OK(ALL(obj(1)%ptr%SHAPE() .EQ. 36), "own setup, a: shape")
  isok = .FALSE.
  SELECT TYPE (field => obj(1)%ptr)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "own setup, a: type")
  CALL OK(obj(2)%ptr%name .EQ. "b", "own setup, b: name")
  CALL OK(obj(2)%ptr%GetEngineName() .EQ. "LIS_OMP", &
          "own setup, b: engine")
  CALL OK(ALL(obj(2)%ptr%SHAPE() .EQ. 30), "own setup, b: shape")
  isok = .FALSE.
  SELECT TYPE (field => obj(2)%ptr)
  TYPE IS (MatrixFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "own setup, b: type")

  DO ii = 1, 2
    CALL obj(ii)%ptr%DEALLOCATE()
    DEALLOCATE (obj(ii)%ptr)
    NULLIFY (obj(ii)%ptr)
  END DO
END BLOCK

CALL fedof2%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)
CALL lis%DEALLOCATE()

CONTAINS

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, h5Name, meshfile, dom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  !! domain read from meshfile

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
END SUBROUTINE MakeDomain

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER(I4B) :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
