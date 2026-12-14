!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set nodal values of all or some degrees of freedom
!
! vec_set7 takes node numbers, not entry indices. A Vector_ with one
! variable "V", 2 space components and 3 nodes is used. It is stored
! in FMT_DOF: entries 1:3 hold dof 1, entries 4:6 hold dof 2.
!
! The tests check:
!
! - value in FMT_DOF order is copied as it is,
! - value in FMT_NODES order is reordered to FMT_DOF,
! - with dofs, only the listed dofs at the listed nodes change,
! - with dofs and FMT_NODES order, values are picked per node.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: Vector_
IMPLICIT NONE

TYPE(Vector_) :: obj
TYPE(ParameterList_) :: param
REAL(DFP), ALLOCATABLE :: val(:)
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[3_I4B])
ierr = param%Set(key="names", VALUE="V")
ierr = param%Set(key="spaceCompo", VALUE=[2_I4B])
CALL obj%Initiate(param)

! Test 1: value in FMT_DOF order
BLOCK
  REAL(DFP) :: expected(6)
  expected = [11.0_DFP, 12.0_DFP, 13.0_DFP, 21.0_DFP, 22.0_DFP, 23.0_DFP]
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(nodeNum=[1, 2, 3], VALUE=expected, storageFMT=FMT_DOF)
  val = obj%Get()
  CALL OK(ALL(val .EQ. expected), "Set7: FMT_DOF value copied")
END BLOCK

! Test 2: value in FMT_NODES order (dof 1, dof 2 of node 1, ...)
BLOCK
  REAL(DFP) :: nodeValue(6)
  nodeValue = [11.0_DFP, 21.0_DFP, 12.0_DFP, 22.0_DFP, 13.0_DFP, 23.0_DFP]
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(nodeNum=[1, 2, 3], VALUE=nodeValue, storageFMT=FMT_NODES)
  val = obj%Get()
  CALL OK(ALL(val .EQ. [11.0_DFP, 12.0_DFP, 13.0_DFP, 21.0_DFP, &
                        22.0_DFP, 23.0_DFP]), &
          "Set7: FMT_NODES value reordered")
END BLOCK

! Test 3: only dof 2 at nodes 1 and 3
BLOCK
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(nodeNum=[1, 3], VALUE=[7.0_DFP, 8.0_DFP], &
               storageFMT=FMT_DOF, dofs=[2])
  val = obj%Get()
  CALL OK(ALL(val .EQ. [0.0_DFP, 0.0_DFP, 0.0_DFP, 7.0_DFP, &
                        0.0_DFP, 8.0_DFP]), "Set7: dofs=[2]")
END BLOCK

! Test 4: both dofs at node 2, value in FMT_NODES order
BLOCK
  CALL obj%Set(VALUE=0.0_DFP)
  CALL obj%Set(nodeNum=[2], VALUE=[5.0_DFP, 6.0_DFP], &
               storageFMT=FMT_NODES, dofs=[1, 2])
  val = obj%Get()
  CALL OK(ALL(val .EQ. [0.0_DFP, 5.0_DFP, 0.0_DFP, 0.0_DFP, &
                        6.0_DFP, 0.0_DFP]), "Set7: dofs=[1,2], node 2")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main
