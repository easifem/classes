!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: GetConnectivity reads the first letter of opt
!
! The mesh has 2 cells of order 3. Cell 2 has the vertex DOFs 2 and 3 and
! the cell DOFs 6 and 7. The size of the result follows opt.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)
CALL obj%Initiate(order=3_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical")

CALL Check("V", [2, 3])
CALL Check("v", [2, 3])
CALL Check("Vertex", [2, 3])
CALL Check("C", [6, 7])
CALL Check("Cell", [6, 7])
CALL Check("A", [2, 3, 6, 7])
CALL Check("All", [2, 3, 6, 7])

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE Check(opt, want)
  CHARACTER(*), INTENT(IN) :: opt
  INTEGER(I4B), INTENT(IN) :: want(:)
  INTEGER(I4B), ALLOCATABLE :: found(:)
  INTEGER(I4B) :: ans(10), tsize

  found = obj%GetConnectivity(globalElement=2, opt=opt, islocal=math%yes)
  CALL OK(SIZE(found) .EQ. SIZE(want), opt//": size")
  CALL OK(ALL(found(1:SIZE(want)) .EQ. want), opt//": GetConnectivity")

  CALL obj%GetConnectivity_(globalElement=2, opt=opt, islocal=math%yes, &
                            ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. SIZE(want), opt//": tsize")
  CALL OK(ALL(ans(1:SIZE(want)) .EQ. want), opt//": GetConnectivity_")
END SUBROUTINE Check
END PROGRAM main
