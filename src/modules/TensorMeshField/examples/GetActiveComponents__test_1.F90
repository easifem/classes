!> author: Shion Shimizu
! date: 2026-12-23
! summary: Rows of the active components
!
! `GetActiveComponents_` returns the rows of the active components in
! increasing order.
!
! - `SymTensor`: the rows of the Voigt form. Plane strain gives
!   [1, 2, 4], and the axisymmetric form gives [1, 2, 3, 4].
! - `GeneralTensor`: the Voigt pair ij gives T(i, j) and T(j, i). Their
!   rows are i + 3 (j - 1) and j + 3 (i - 1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormAxisymmetric
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE GlobalData, ONLY: VoigtFormUniaxialStrain
USE GlobalData, ONLY: VoigtFormUniaxialStrainFull
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements, ii

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq

! Test 1: symmetric tensors
CALL Check(SymTensor, VoigtForm3D, [(ii, ii=1, 6)], "SymTensor, 3D")
CALL Check(SymTensor, VoigtFormPlaneStrain, [1, 2, 4], &
           "SymTensor, plane strain")
CALL Check(SymTensor, VoigtFormAxisymmetric, [1, 2, 3, 4], &
           "SymTensor, axisymmetric")
CALL Check(SymTensor, VoigtFormUniaxialStrain, [1], &
           "SymTensor, uniaxial strain")

! Test 2: general tensors
CALL Check(GeneralTensor, VoigtForm3D, [(ii, ii=1, 9)], &
           "GeneralTensor, 3D")
CALL Check(GeneralTensor, VoigtFormPlaneStrain, [1, 2, 4, 5], &
           "GeneralTensor, plane strain")
CALL Check(GeneralTensor, VoigtFormPlaneStrainFull, [1, 2, 4, 5, 9], &
           "GeneralTensor, plane strain full")
CALL Check(GeneralTensor, VoigtFormUniaxialStrainFull, [1, 5, 9], &
           "GeneralTensor, uniaxial strain full")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Initiate obj with the tensor type and the Voigt form, and compare the
! active rows with want

SUBROUTINE Check(tensorType, voigtForm, want, label)
  INTEGER(I4B), INTENT(IN) :: tensorType
  INTEGER(I4B), INTENT(IN) :: voigtForm
  INTEGER(I4B), INTENT(IN) :: want(:)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: rows(9), tsize

  CALL obj%Initiate(name="tensor", mesh=amesh, nips=nips, &
                    tensorType=tensorType, voigtForm=voigtForm, &
                    engine=engineopt%native_serial)
  rows = -1
  CALL obj%GetActiveComponents_(ans=rows, tsize=tsize)
  CALL OK(tsize .EQ. SIZE(want), "GetActiveComponents_: tsize, "//label)
  IF (tsize .EQ. SIZE(want)) THEN
    CALL OK(ALL(rows(1:tsize) .EQ. want), &
            "GetActiveComponents_: rows, "//label)
  END IF
END SUBROUTINE Check

END PROGRAM main
