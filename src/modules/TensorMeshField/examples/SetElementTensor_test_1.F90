!> author: Shion Shimizu
! date: 2026-12-23
! summary: Set the tensors of an element, inactive components zero
!
! SetElementTensor copies the active rows of val into the block of
! element 3 and sets the inactive rows to zero. val is not zero in any
! row. The other elements stay zero.
!
! - SymTensor in plane strain: rows 1, 2 and 4 are active.
! - SymTensor in plane strain, full form: rows 1 to 4 are active.
! - GeneralTensor in plane strain: rows 1, 2, 4 and 5 are active, that
!   is T11, T21, T12 and T22.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3, elem = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq

CALL Check(SymTensor, VoigtFormPlaneStrain, 6, [1, 2, 4], &
           "SymTensor, plane strain")
CALL Check(SymTensor, VoigtFormPlaneStrainFull, 6, [1, 2, 3, 4], &
           "SymTensor, plane strain full")
CALL Check(GeneralTensor, VoigtFormPlaneStrain, 9, [1, 2, 4, 5], &
           "GeneralTensor, plane strain")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Set element elem from a val without zeros, and compare the blocks
! with val in the active rows and zero elsewhere

SUBROUTINE Check(tensorType, voigtForm, ncomp, active, label)
  INTEGER(I4B), INTENT(IN) :: tensorType
  INTEGER(I4B), INTENT(IN) :: voigtForm
  INTEGER(I4B), INTENT(IN) :: ncomp
  INTEGER(I4B), INTENT(IN) :: active(:)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP) :: val(ncomp, nq), want(ncomp, nq)
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  INTEGER(I4B) :: ii, ip, nrow, ncol, n
  LOGICAL(LGT) :: isok

  CALL obj%Initiate(name="tensor", mesh=amesh, nips=nips, &
                    tensorType=tensorType, voigtForm=voigtForm, &
                    engine=engineopt%native_serial)

  want = math%zero
  DO ip = 1, nq
    DO ii = 1, ncomp
      val(ii, ip) = REAL(10 * ii + ip, DFP)
    END DO
  END DO
  want(active, :) = val(active, :)

  CALL obj%SetElementTensor(globalElement=elem, islocal=math%yes, val=val)

  ALLOCATE (ans(ncomp, nq, telements))
  CALL obj%GetElementValue_(ans=ans, nrow=nrow, ncol=ncol, n=n)

  CALL OK(ALL(ans(:, :, elem) .EQ. want), &
          "SetElementTensor: active rows set, others zero, "//label)

  isok = ALL(ans(:, :, 1:elem - 1) .EQ. math%zero) .AND. &
         ALL(ans(:, :, elem + 1:) .EQ. math%zero)
  CALL OK(isok, "SetElementTensor: other elements unchanged, "//label)
END SUBROUTINE Check

END PROGRAM main
