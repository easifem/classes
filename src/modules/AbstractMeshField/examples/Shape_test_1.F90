!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Shape and values of a vector mesh field which varies in space
!
! A vector field which varies in space stores a matrix of shape
! (spaceCompo, nns) in each element. Here it stores the coordinates
! of the nodes of the element, so spaceCompo = nsd.
!
! - Shape returns [spaceCompo, nns] in an allocatable array.
! - GetSpaceVectorField_ writes the element data in ans(1:nrow, 1:ncol).
! - GetMaxNNE returns nns.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableVector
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
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
INTEGER(I4B) :: telements, nns
REAL(DFP), ALLOCATABLE :: xij(:, :)

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()
ALLOCATE (xij(3, nns))
xij = 0.0_DFP

CALL obj%Initiate( &
  name="xij", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%vector, s=[nsd, nns], &
  mesh=amesh)

BLOCK
  TYPE(FEVariable_) :: fevar
  INTEGER(I4B) :: iel, nrow, ncol
  DO iel = 1, telements
    CALL amesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                            globalElement=iel, islocal=math%yes)
    fevar = NodalVariable(xij(1:nsd, 1:ncol), TypeFEVariableVector, &
                          TypeFEVariableSpace)
    CALL obj%Insert(globalElement=iel, islocal=math%yes, fevar=fevar)
  END DO
END BLOCK

! Test 1: options of a vector field which varies in space
BLOCK
  CALL OK(obj%GetRank() .EQ. fevaropt%vector, "GetRank")
  CALL OK(obj%GetTotalShape() .EQ. 2, "GetTotalShape")
  CALL OK(obj%GetMaxNNE() .EQ. nns, "GetMaxNNE")
END BLOCK

! Test 2: Shape returns [spaceCompo, nns]
BLOCK
  INTEGER(I4B), ALLOCATABLE :: s(:)
  LOGICAL(LGT) :: isok
  s = obj%Shape(globalElement=1, islocal=math%yes)
  isok = (SIZE(s) .EQ. 2) .AND. (s(1) .EQ. nsd) .AND. (s(2) .EQ. nns)
  CALL OK(isok, "Shape")
END BLOCK

! Test 3: GetSpaceVectorField_ returns the node coordinates
BLOCK
  REAL(DFP), ALLOCATABLE :: found(:, :)
  INTEGER(I4B) :: iel, nrow, ncol, mrow, mcol
  LOGICAL(LGT) :: isok

  ALLOCATE (found(nsd, nns))
  isok = .TRUE.
  DO iel = 1, telements
    CALL amesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                            globalElement=iel, islocal=math%yes)
    CALL obj%GetSpaceVectorField_(globalElement=iel, ans=found, &
                                  nrow=mrow, ncol=mcol, islocal=math%yes)
    isok = isok .AND. (mrow .EQ. nsd) .AND. (mcol .EQ. ncol)
    isok = isok .AND. ALL(ABS(found(1:mrow, 1:mcol) - &
                              xij(1:nsd, 1:ncol)) .LT. tol)
  END DO
  CALL OK(isok, "GetSpaceVectorField_")
END BLOCK

! Test 4: GetShape gives the same shape without allocation
BLOCK
  INTEGER(I4B) :: s(4), tsize
  LOGICAL(LGT) :: isok
  CALL obj%GetShape(globalElement=2, islocal=math%yes, ans=s, &
                    tsize=tsize)
  isok = (tsize .EQ. 2) .AND. (s(1) .EQ. nsd) .AND. (s(2) .EQ. nns)
  CALL OK(isok, "GetShape")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
