!> author: Shion Shimizu
! date: 2026-12-23
! summary: Invariants of a general tensor
!
! Element 1 holds a deformation gradient F at each of its 2 points. The
! rows are in column-major order. The test checks the trace, the mean,
! the norm and the det against values from F. Element 2 has an empty
! block, so it gives no values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: VoigtForm3D
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE TensorMeshField_Class, ONLY: opt => TypeTensorMeshFieldOpt
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 2, emptyElem = 2
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: f1(3, 3) = RESHAPE([ &
                        1.1_DFP, 0.1_DFP, 0.05_DFP, &
                        0.2_DFP, 0.9_DFP, 0.15_DFP, &
                        0.3_DFP, -0.2_DFP, 1.2_DFP], [3, 3])
!! F at point 1, given by columns
REAL(DFP), PARAMETER :: f2(3, 3) = RESHAPE([ &
                        math%one, math%zero, math%zero, &
                        0.25_DFP, 1.5_DFP, math%zero, &
                        math%zero, math%zero, 0.8_DFP], [3, 3])
!! F at point 2, given by columns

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
nips(emptyElem) = 0

CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, voigtForm=VoigtForm3D, &
                  engine=engineopt%native_serial)
CALL obj%SetElementTensor(globalElement=1, islocal=math%yes, &
                          val=RESHAPE([f1, f2], [9, nq]))

! Test 1: trace, mean, norm and determinant at both points
CALL Check(opt%trace, [Trace(f1), Trace(f2)], "trace")
CALL Check(opt%mean, [Trace(f1), Trace(f2)] / math%three, "mean")
CALL Check(opt%norm, [SQRT(SUM(f1**2)), SQRT(SUM(f2**2))], "norm")
CALL Check(opt%det, [Det3(f1), Det3(f2)], "det")

! Test 2: an empty block has no invariants
BLOCK
  REAL(DFP) :: ans(nq)
  INTEGER(I4B) :: tsize

  ans = math%minus_one
  CALL obj%GetElementInvariant_(globalElement=emptyElem, &
                                islocal=math%yes, invariant=opt%det, &
                                ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0 .AND. ALL(ans .EQ. math%minus_one), &
          "GetElementInvariant_: empty block, tsize = 0")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Compare the invariant of element 1 with want

SUBROUTINE Check(invariant, want, label)
  INTEGER(I4B), INTENT(IN) :: invariant
  REAL(DFP), INTENT(IN) :: want(nq)
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP) :: ans(nq)
  INTEGER(I4B) :: tsize
  LOGICAL(LGT) :: isok

  CALL obj%GetElementInvariant_(globalElement=1, islocal=math%yes, &
                                invariant=invariant, ans=ans, tsize=tsize)
  isok = tsize .EQ. nq .AND. &
         ALL(ABS(ans - want) .LE. tol * MAX(ABS(want), math%one))
  CALL OK(isok, "GetElementInvariant_: general tensor, "//label)
END SUBROUTINE Check

!> Trace of a 3 x 3 matrix

PURE FUNCTION Trace(m) RESULT(ans)
  REAL(DFP), INTENT(IN) :: m(3, 3)
  REAL(DFP) :: ans

  ans = m(1, 1) + m(2, 2) + m(3, 3)
END FUNCTION Trace

!> det of a 3 x 3 matrix, by the first row

PURE FUNCTION Det3(m) RESULT(ans)
  REAL(DFP), INTENT(IN) :: m(3, 3)
  REAL(DFP) :: ans

  ans = m(1, 1) * (m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2)) &
        - m(1, 2) * (m(2, 1) * m(3, 3) - m(2, 3) * m(3, 1)) &
        + m(1, 3) * (m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1))
END FUNCTION Det3

END PROGRAM main
