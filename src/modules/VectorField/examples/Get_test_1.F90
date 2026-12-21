!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Get the vectors of a 2D field with three components
!
! u has two space components on the six nodes of square_3x2.h5.
! Get(VALUE, nrow, ncol, storageFMT, force3D) returns the vectors of all
! nodes, Get(..., globalNode, islocal, force3D) those of a list of nodes.
!
! With force3D = true each vector has three components. The third one is
! zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
REAL(DFP) :: want(2, 6), nodes(3, 6), dofs(6, 3)
INTEGER(I4B) :: ii, nrow, ncol

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

want = RESHAPE([(REAL(ii, DFP), ii=1, 12)], [2, 6])
DO ii = 1, 6
  CALL u%Set(VALUE=want(:, ii), globalNode=ii, islocal=math%yes)
END DO

! Test 1: all nodes, one column for each node
BLOCK
  nodes = -1.0_DFP
  CALL u%Get(VALUE=nodes, nrow=nrow, ncol=ncol, &
             storageFMT=TypeFieldOpt%storageFormatNodes)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 6, "nodes: 2 x 6")
  CALL OK(ALL(ABS(nodes(1:2, :) - want) .LT. tol), "nodes: values")

  nodes = -1.0_DFP
  CALL u%Get(VALUE=nodes, nrow=nrow, ncol=ncol, &
             storageFMT=TypeFieldOpt%storageFormatNodes, &
             force3D=math%yes)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 6, "nodes, force3D: 3 x 6")
  CALL OK(ALL(ABS(nodes(1:2, :) - want) .LT. tol), &
          "nodes, force3D: values")
  CALL OK(ALL(ABS(nodes(3, :)) .LT. tol), "nodes, force3D: z = 0")
END BLOCK

! Test 2: all nodes, one column for each component
BLOCK
  dofs = -1.0_DFP
  CALL u%Get(VALUE=dofs, nrow=nrow, ncol=ncol, &
             storageFMT=TypeFieldOpt%storageFormatDOF, force3D=math%yes)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 3, "DOF, force3D: 6 x 3")
  CALL OK(ALL(ABS(dofs(:, 1:2) - TRANSPOSE(want)) .LT. tol), &
          "DOF, force3D: values")
  CALL OK(ALL(ABS(dofs(:, 3)) .LT. tol), "DOF, force3D: z = 0")
END BLOCK

! Test 3: the nodes 5 and 2
BLOCK
  nodes = -1.0_DFP
  CALL u%Get(VALUE=nodes, nrow=nrow, ncol=ncol, &
             storageFMT=TypeFieldOpt%storageFormatNodes, &
             globalNode=[5_I4B, 2_I4B], islocal=math%yes, &
             force3D=math%yes)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 2, "list, force3D: 3 x 2")
  CALL OK(ALL(ABS(nodes(1:2, 1:2) - want(:, [5, 2])) .LT. tol), &
          "list, force3D: values")
  CALL OK(ALL(ABS(nodes(3, 1:2)) .LT. tol), "list, force3D: z = 0")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
