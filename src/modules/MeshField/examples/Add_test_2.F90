!> author: Shion Shimizu
! date: 2026-12-01
! summary: Add keeps the blocks of the elements
!
! Add on a field whose elements have blocks of different sizes changes
! only the values: the next element keeps its place. Add of all elements
! of a constant field adds to its one block.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableVector
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FEVariable_Method, ONLY: QuadratureVariable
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

! Test 1: blocks of different sizes
BLOCK
  TYPE(MeshField_) :: obj
  TYPE(FEVariable_) :: fevar
  INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)
  INTEGER(I4B) :: iel, nrow, ncol
  REAL(DFP) :: ans(3, nq), val(3, nq)
  LOGICAL(LGT) :: isok

  ALLOCATE (elemShape(2, telements))
  DO iel = 1, telements
    elemShape(:, iel) = [MERGE(1, 3, MOD(iel, 2) .EQ. 1), nq]
  END DO
  CALL obj%Initiate(name="internal", fieldType=fieldopt%normal, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, varType=fevaropt%space, &
                    RANK=fevaropt%vector, elemShape=elemShape, mesh=amesh)
  val = 1.0_DFP
  DO iel = 1, telements
    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, val=val)
  END DO

  ! element 1 has 1 component at nq points
  fevar = QuadratureVariable(RESHAPE([(2.0_DFP, iel=1, nq)], [1, nq]), &
                             TypeFEVariableVector, TypeFEVariableSpace)
  CALL obj%Add(globalElement=1, islocal=math%yes, scale=1.0_DFP, &
               fevar=fevar)

  isok = .TRUE.
  DO iel = 1, telements
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=ans, nrow=nrow, ncol=ncol)
    isok = isok .AND. nrow .EQ. elemShape(1, iel)
    IF (iel .EQ. 1) THEN
      isok = isok .AND. ALL(ans(1:nrow, 1:ncol) .EQ. 3.0_DFP)
    ELSE
      isok = isok .AND. ALL(ans(1:nrow, 1:ncol) .EQ. 1.0_DFP)
    END IF
  END DO
  CALL OK(isok, "Add: blocks of different sizes are kept")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Add of all elements of a constant field
BLOCK
  TYPE(MeshField_) :: obj
  TYPE(FEVariable_) :: fevar, found

  CALL obj%Initiate(name="constant", fieldType=fieldopt%constant, &
                    engine=engineopt%native_serial, &
                    defineOn=fevaropt%quadrature, &
                    varType=fevaropt%constant, RANK=fevaropt%vector, &
                    elemShape=RESHAPE([2], [1, 1]), mesh=amesh)
  fevar = QuadratureVariable([1.0_DFP, 2.0_DFP], TypeFEVariableVector, &
                             TypeFEVariableConstant)
  CALL obj%Add(scale=2.0_DFP, fevar=fevar)
  CALL obj%Get(globalElement=telements, islocal=math%yes, fevar=found)
  CALL OK(found%len .EQ. 2 .AND. ALL(found%val(1:2) .EQ. &
                                     [2.0_DFP, 4.0_DFP]), &
          "Add: constant field")

  CALL obj%DEALLOCATE()
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
