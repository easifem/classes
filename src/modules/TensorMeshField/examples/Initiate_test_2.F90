!> author: Shion Shimizu
! date: 2026-12-23
! summary: Initiate a field of general tensors with an empty block
!
! Odd elements have 1 quadrature point and even elements have 3. Element
! 2 has none, so its block is empty. A general tensor has 9 rows. The
! field keeps its Voigt type, although a general tensor does not use
! it.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3, emptyElem = 2

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements, iel

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
DO iel = 1, telements
  nips(iel) = MERGE(1, nq, MOD(iel, 2) .EQ. 1)
END DO
nips(emptyElem) = 0

CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, &
                  voigtForm=VoigtFormPlaneStrainFull, &
                  engine=engineopt%native_serial, voigtType=StrainTypeVoigt)

! Test 1: tensor type, Voigt form, Voigt type and 9 rows
CALL OK(obj%GetTensorType() .EQ. GeneralTensor .AND. &
        obj%GetVoigtForm() .EQ. VoigtFormPlaneStrainFull .AND. &
        obj%GetVoigtType() .EQ. StrainTypeVoigt, &
        "Initiate: tensor type, Voigt form, Voigt type")
CALL OK(obj%GetTotalComponents() .EQ. 9, "Initiate: 9 rows")

! Test 2: block shapes follow nips, and the largest block has nq points
BLOCK
  INTEGER(I4B) :: s1(fevaropt%maxRank), s2(fevaropt%maxRank), &
                  s4(fevaropt%maxRank), ssize

  CALL obj%GetShape(globalElement=1, islocal=math%yes, ans=s1, tsize=ssize)
  CALL obj%GetShape(globalElement=emptyElem, islocal=math%yes, ans=s2, &
                    tsize=ssize)
  CALL obj%GetShape(globalElement=4, islocal=math%yes, ans=s4, tsize=ssize)

  CALL OK(ALL(s1(1:2) .EQ. [9, 1]) .AND. ALL(s4(1:2) .EQ. [9, nq]), &
          "Initiate: block shape [9, nips(iel)]")
  CALL OK(ALL(s2(1:2) .EQ. [9, 0]), "Initiate: empty block [9, 0]")
  CALL OK(obj%GetMaxNNE() .EQ. nq, "Initiate: largest number of points")
END BLOCK

! Test 3: the empty block has no values
BLOCK
  REAL(DFP) :: ans(9, nq)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%GetElementValue_(globalElement=emptyElem, islocal=math%yes, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 9 .AND. ncol .EQ. 0, &
          "Initiate: the empty block has no columns")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
