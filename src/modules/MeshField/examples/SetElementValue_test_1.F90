!> author: Shion Shimizu
! date: 2026-12-01
! summary: Copy a rank-2 array into the values of an element
!
! Setting the values of one element changes only that element. The blocks
! keep their shapes and places, also with blocks of different sizes and an
! array larger than the block.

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

! Test 1: only the element changes
BLOCK
  TYPE(MeshField_) :: obj
  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)
  INTEGER(I4B) :: iel, nrow, ncol, s(4), tsize
  REAL(DFP) :: val(6, 2 * nq), ans(3, nq)
  LOGICAL(LGT) :: isok

  ALLOCATE (elemShape(2, telements))
  DO iel = 1, telements
    elemShape(:, iel) = [MERGE(1, 3, MOD(iel, 2) .EQ. 1), nq]
  END DO
  CALL obj%Initiate(name="internal", fieldType=fieldopt%normal, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, varType=fevaropt%space, &
                    RANK=fevaropt%vector, elemShape=elemShape, mesh=amesh)

  val = 7.0_DFP
  CALL obj%SetElementValue(globalElement=2, islocal=math%yes, val=val)

  isok = .TRUE.
  DO iel = 1, telements
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=ans, nrow=nrow, ncol=ncol)
    IF (iel .EQ. 2) THEN
      isok = isok .AND. ALL(ans(1:nrow, 1:ncol) .EQ. 7.0_DFP)
    ELSE
      isok = isok .AND. ALL(ans(1:nrow, 1:ncol) .EQ. math%zero)
    END IF
    CALL obj%GetShape(globalElement=iel, islocal=math%yes, ans=s, &
                      tsize=tsize)
    isok = isok .AND. ALL(s(1:2) .EQ. elemShape(:, iel))
  END DO
  CALL OK(isok, "SetElementValue: one element changes, shapes kept")

  CALL obj%DEALLOCATE()
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
