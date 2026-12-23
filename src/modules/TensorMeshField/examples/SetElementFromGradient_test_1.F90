!> author: Shion Shimizu
! date: 2026-12-23
! summary: Small strain of an element from the displacement gradient
!
! A strain-like symmetric field gets the small strain. Its shear entries
! are engineering shears: [g11, g22, g33, g12 + g21, g23 + g32,
! g13 + g31]. The values are binary fractions, so the comparison is
! exact.
!
! - Plane strain with nsd = 2: the method reads grad(1:2, 1:2, :). The
!   other rows are zero.
! - 3D with nsd = 3: all six entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3, elem = 5

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements
REAL(DFP) :: grad(3, 3, nq), ans(6, nq)

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq
grad = Gradient()

! Test 1: plane strain, nsd = 2
BLOCK
  REAL(DFP) :: want(6, nq)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%Initiate(name="strain", mesh=amesh, nips=nips, &
                    tensorType=SymTensor, voigtForm=VoigtFormPlaneStrain, &
                    engine=engineopt%native_serial, &
                    voigtType=StrainTypeVoigt)
  CALL obj%SetElementFromGradient(globalElement=elem, islocal=math%yes, &
                                  grad=grad, nsd=2)
  CALL obj%GetElementValue_(globalElement=elem, islocal=math%yes, &
                            ans=ans, nrow=nrow, ncol=ncol)

  want = math%zero
  want(1, :) = grad(1, 1, :)
  want(2, :) = grad(2, 2, :)
  want(4, :) = grad(1, 2, :) + grad(2, 1, :)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. nq .AND. ALL(ans .EQ. want), &
          "SetElementFromGradient: small strain, plane strain")
END BLOCK

! Test 2: 3D, nsd = 3
BLOCK
  REAL(DFP) :: want(6, nq)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%Initiate(name="strain", mesh=amesh, nips=nips, &
                    tensorType=SymTensor, voigtForm=VoigtForm3D, &
                    engine=engineopt%native_serial, &
                    voigtType=StrainTypeVoigt)
  CALL obj%SetElementFromGradient(globalElement=elem, islocal=math%yes, &
                                  grad=grad, nsd=3)
  CALL obj%GetElementValue_(globalElement=elem, islocal=math%yes, &
                            ans=ans, nrow=nrow, ncol=ncol)

  want(1, :) = grad(1, 1, :)
  want(2, :) = grad(2, 2, :)
  want(3, :) = grad(3, 3, :)
  want(4, :) = grad(1, 2, :) + grad(2, 1, :)
  want(5, :) = grad(2, 3, :) + grad(3, 2, :)
  want(6, :) = grad(1, 3, :) + grad(3, 1, :)
  CALL OK(ALL(ans .EQ. want), "SetElementFromGradient: small strain, 3D")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Displacement gradients with binary fractions,
! grad(i, j, ip) = i / 2 - j / 8 + ip / 4

PURE FUNCTION Gradient() RESULT(ans)
  REAL(DFP) :: ans(3, 3, nq)

  INTEGER(I4B) :: ii, jj, ip

  DO ip = 1, nq
    DO jj = 1, 3
      DO ii = 1, 3
        ans(ii, jj, ip) = math%half * ii - 0.125_DFP * jj + 0.25_DFP * ip
      END DO
    END DO
  END DO
END FUNCTION Gradient

END PROGRAM main
