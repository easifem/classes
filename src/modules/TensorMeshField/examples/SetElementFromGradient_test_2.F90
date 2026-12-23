!> author: Shion Shimizu
! date: 2026-12-23
! summary: Deformation gradient of an element from the displacement
! gradient
!
! A general field gets F = I + grad, in column-major order. The values
! are binary fractions, so the comparison is exact.
!
! - Plane strain, full form, nsd = 2: the 2 x 2 block of F, and F33 = 1.
! - 3D with nsd = 3: all nine entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3, elem = 7

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements
REAL(DFP) :: grad(3, 3, nq)

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq
grad = Gradient()

! Test 1: plane strain, full form, nsd = 2
BLOCK
  REAL(DFP) :: want(3, 3, nq)

  want = Identity()
  want(1:2, 1:2, :) = want(1:2, 1:2, :) + grad(1:2, 1:2, :)
  CALL Check(VoigtFormPlaneStrainFull, 2, want, "plane strain full")
END BLOCK

! Test 2: 3D, nsd = 3
CALL Check(VoigtForm3D, 3, Identity() + grad, "3D")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Set element elem of a general field from grad, and compare the block
! with want(:, :, ip) in column-major order

SUBROUTINE Check(voigtForm, n, want, label)
  INTEGER(I4B), INTENT(IN) :: voigtForm
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP), INTENT(IN) :: want(3, 3, nq)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP) :: ans(9, nq)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                    tensorType=GeneralTensor, voigtForm=voigtForm, &
                    engine=engineopt%native_serial)
  CALL obj%SetElementFromGradient(globalElement=elem, islocal=math%yes, &
                                  grad=grad, nsd=n)
  CALL obj%GetElementValue_(globalElement=elem, islocal=math%yes, &
                            ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 9 .AND. ncol .EQ. nq .AND. &
          ALL(ans .EQ. RESHAPE(want, [9, nq])), &
          "SetElementFromGradient: F = I + grad, "//label)
END SUBROUTINE Check

!> Identity at each point

PURE FUNCTION Identity() RESULT(ans)
  REAL(DFP) :: ans(3, 3, nq)

  INTEGER(I4B) :: ip

  DO ip = 1, nq
    ans(:, :, ip) = math%eye3
  END DO
END FUNCTION Identity

!> Displacement gradients with binary fractions,
! grad(i, j, ip) = i / 8 - j / 16 + ip / 4

PURE FUNCTION Gradient() RESULT(ans)
  REAL(DFP) :: ans(3, 3, nq)

  INTEGER(I4B) :: ii, jj, ip

  DO ip = 1, nq
    DO jj = 1, 3
      DO ii = 1, 3
        ans(ii, jj, ip) = 0.125_DFP * ii - 0.0625_DFP * jj + 0.25_DFP * ip
      END DO
    END DO
  END DO
END FUNCTION Gradient

END PROGRAM main
