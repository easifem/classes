!> author: Shion Shimizu
! date: 2026-12-23
! summary: Invariants of symmetric stress and strain tensors
!
! Element 1 has 2 quadrature points. Point 1 holds a tensor and point 2
! holds twice that tensor. The test computes the expected invariants
! from the 3 x 3 matrix: trace, mean, Frobenius norm, equivalent value
! and determinant.
!
! - The stress gives the von Mises stress, sqrt(3/2 s : s).
! - The strain has engineering shear entries. The matrix holds half of
!   them, and the equivalent value is sqrt(2/3 e : e).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtForm3D
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE TensorMeshField_Class, ONLY: opt => TypeTensorMeshFieldOpt
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: sig(6) = [100.0_DFP, 40.0_DFP, 10.0_DFP, &
                                  20.0_DFP, 5.0_DFP, -8.0_DFP]
!! stress, [11, 22, 33, 12, 23, 13]
REAL(DFP), PARAMETER :: eps(6) = [1.0E-3_DFP, -4.0E-4_DFP, 2.0E-4_DFP, &
                                  6.0E-4_DFP, -2.0E-4_DFP, 1.0E-4_DFP]
!! strain with engineering shear entries
CHARACTER(10), PARAMETER :: names(5) = [CHARACTER(10) :: "trace", &
                                        "mean", "norm", "equivalent", "det"]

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

! Test 1: stress
CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial, voigtType=StressTypeVoigt)
CALL obj%SetElementTensor(globalElement=1, islocal=math%yes, &
                          val=RESHAPE([sig, math%two * sig], [6, nq]))
CALL Check(Matrix(sig, math%one), 1.5_DFP, "stress")

! Test 2: strain with engineering shear entries
CALL obj%Initiate(name="strain", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial, voigtType=StrainTypeVoigt)
CALL obj%SetElementTensor(globalElement=1, islocal=math%yes, &
                          val=RESHAPE([eps, math%two * eps], [6, nq]))
CALL Check(Matrix(eps, math%half), math%two_by_three, "strain")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Compare the invariants of element 1 with those of m at point 1 and of
! 2 m at point 2; fac is the factor of the equivalent value

SUBROUTINE Check(m, fac, label)
  REAL(DFP), INTENT(IN) :: m(3, 3)
  REAL(DFP), INTENT(IN) :: fac
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B), PARAMETER :: invs(5) = [opt%trace, opt%mean, opt%norm, &
                                        opt%equivalent, opt%det]
  REAL(DFP) :: want(5, nq), ans(nq + 1)
  INTEGER(I4B) :: ii, tsize
  LOGICAL(LGT) :: isok

  want(:, 1) = Invariants(m, fac)
  want(:, 2) = Invariants(math%two * m, fac)

  DO ii = 1, SIZE(invs)
    ans = math%minus_one
    CALL obj%GetElementInvariant_(globalElement=1, islocal=math%yes, &
                                  invariant=invs(ii), ans=ans, tsize=tsize)
    isok = tsize .EQ. nq .AND. ans(nq + 1) .EQ. math%minus_one .AND. &
           ALL(Near(ans(1:nq), want(ii, :)))
    CALL OK(isok, "GetElementInvariant_: "//label//", "//TRIM(names(ii)))
  END DO
END SUBROUTINE Check

!> 3 x 3 matrix of a Voigt vector, shear entries times shear

PURE FUNCTION Matrix(v, shear) RESULT(ans)
  REAL(DFP), INTENT(IN) :: v(6)
  REAL(DFP), INTENT(IN) :: shear
  REAL(DFP) :: ans(3, 3)

  ans(1, 1) = v(1)
  ans(2, 2) = v(2)
  ans(3, 3) = v(3)
  ans(1, 2) = shear * v(4)
  ans(2, 3) = shear * v(5)
  ans(1, 3) = shear * v(6)
  ans(2, 1) = ans(1, 2)
  ans(3, 2) = ans(2, 3)
  ans(3, 1) = ans(1, 3)
END FUNCTION Matrix

!> Trace, mean, norm, sqrt(fac dev : dev) and determinant of m

PURE FUNCTION Invariants(m, fac) RESULT(ans)
  REAL(DFP), INTENT(IN) :: m(3, 3)
  REAL(DFP), INTENT(IN) :: fac
  REAL(DFP) :: ans(5)

  REAL(DFP) :: dev(3, 3), tr
  INTEGER(I4B) :: ii

  tr = m(1, 1) + m(2, 2) + m(3, 3)
  dev = m
  DO ii = 1, 3
    dev(ii, ii) = m(ii, ii) - tr / math%three
  END DO

  ans(1) = tr
  ans(2) = tr / math%three
  ans(3) = SQRT(SUM(m**2))
  ans(4) = SQRT(fac * SUM(dev**2))
  ans(5) = m(1, 1) * (m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2)) &
           - m(1, 2) * (m(2, 1) * m(3, 3) - m(2, 3) * m(3, 1)) &
           + m(1, 3) * (m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1))
END FUNCTION Invariants

!> True if a and b agree to the relative tolerance tol

ELEMENTAL FUNCTION Near(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a
  REAL(DFP), INTENT(IN) :: b
  LOGICAL(LGT) :: ans

  ans = ABS(a - b) .LE. tol * MAX(ABS(b), TINY(b))
END FUNCTION Near

END PROGRAM main
