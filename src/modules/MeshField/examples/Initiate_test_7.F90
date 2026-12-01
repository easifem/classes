!> author: Shion Shimizu
! date: 2026-12-01
! summary: Initiate a mesh field from the shape of each element
!
! A vector field at quadrature points with 1 component in odd elements, 3
! components in even elements, and an empty block in element 2. All values
! are zero, and each block has the shape of its element.

PROGRAM main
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
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()

! Test 1: blocks of different shapes, one empty
BLOCK
  TYPE(MeshField_) :: obj
  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)
  INTEGER(I4B) :: iel, s(4), tsize, nrow, ncol
  REAL(DFP) :: ans(3, nq)
  LOGICAL(LGT) :: isok

  ALLOCATE (elemShape(2, telements))
  DO iel = 1, telements
    elemShape(:, iel) = [MERGE(1, 3, MOD(iel, 2) .EQ. 1), nq]
  END DO
  elemShape(:, 2) = [3, 0]

  CALL obj%Initiate(name="internal", fieldType=fieldopt%normal, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, varType=fevaropt%space, &
                    RANK=fevaropt%vector, elemShape=elemShape, mesh=amesh)

  isok = obj%IsInitiated()
  DO iel = 1, telements
    CALL obj%GetShape(globalElement=iel, islocal=math%yes, ans=s, &
                      tsize=tsize)
    isok = isok .AND. tsize .EQ. 2 .AND. ALL(s(1:2) .EQ. elemShape(:, iel))
    ans = -1.0_DFP
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=ans, nrow=nrow, ncol=ncol)
    isok = isok .AND. nrow * ncol .EQ. PRODUCT(elemShape(:, iel))
    IF (nrow * ncol .GT. 0) THEN
      isok = isok .AND. ALL(ans(1:nrow, 1:ncol) .EQ. math%zero)
    END IF
  END DO
  CALL OK(isok, "Initiate: shapes of the blocks and zero values")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a constant field has one block
BLOCK
  TYPE(MeshField_) :: obj
  INTEGER(I4B) :: s(4), tsize

  CALL obj%Initiate(name="constant", fieldType=fieldopt%constant, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, &
                    varType=fevaropt%constant, RANK=fevaropt%vector, &
                    elemShape=RESHAPE([6], [1, 1]), mesh=amesh)
  CALL obj%GetShape(globalElement=telements, islocal=math%yes, ans=s, &
                    tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. s(1) .EQ. 6, "Initiate: constant field")

  CALL obj%DEALLOCATE()
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
