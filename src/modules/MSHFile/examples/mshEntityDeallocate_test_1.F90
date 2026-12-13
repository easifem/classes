!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an entity
!
! Deallocate sets the scalars of an entity to zero and deallocates
! its arrays. The generic DEALLOCATE(obj) does the same as
! obj%DEALLOCATE(). The getters then return 0 or empty arrays.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: DEALLOCATE
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/mshEntity_data_1.msh"
TYPE(mshEntity_) :: obj
TYPE(TxtFile_) :: mshfile
INTEGER(I4B) :: error, tp, tc, ts, tv

CALL e%SetQuietMode(math%yes)

! Test 1: obj%DEALLOCATE() clears a curve entity with elements
BLOCK
  CALL mshfile%Initiate(filename=filename, status="OLD", &
                        action="READ")
  CALL mshfile%OPEN()
  CALL obj%GotoTag(mshFile=mshfile, error=error)
  READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
  CALL obj%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
  CALL obj%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
  CALL obj%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
  CALL mshfile%DEALLOCATE()

  CALL obj%SetElemType(1)
  CALL obj%SetElemNumber([1])
  CALL obj%SetConnectivity(RESHAPE([1, 2], [2, 1]))
  CALL obj%SetIntNodeNumber([3])
  CALL obj%SetNodeCoord(RESHAPE([1.0_DFP, 0.0_DFP, 0.0_DFP], [3, 1]))

  CALL obj%DEALLOCATE()

  CALL OK(obj%GetUid() .EQ. 0, "Deallocate: uid is 0")
  CALL OK(obj%GetXiDim() .EQ. 0, "Deallocate: xiDim is 0")
  CALL OK(obj%GetElemType() .EQ. 0, "Deallocate: elemType is 0")
  CALL OK(obj%GetMaxX() .EQ. 0.0_DFP, "Deallocate: maxX is 0")
  CALL OK(obj%GetTotalPhysicalTags() .EQ. 0, &
          "Deallocate: no physical tags")
  CALL OK(obj%GetTotalBoundingTags() .EQ. 0, &
          "Deallocate: no bounding tags")
  CALL OK(obj%GetTotalElements() .EQ. 0, "Deallocate: no elements")
  CALL OK(obj%GetTotalIntNodes() .EQ. 0, "Deallocate: no nodes")
  CALL OK(SIZE(obj%GetConnectivity()) .EQ. 0, &
          "Deallocate: no connectivity")
  CALL OK(SIZE(obj%GetNodeCoord()) .EQ. 0, &
          "Deallocate: no node coordinates")
END BLOCK

! Test 2: the generic DEALLOCATE(obj)
BLOCK
  CALL obj%SetElemNumber([5, 6])
  CALL DEALLOCATE(obj)
  CALL OK(obj%GetTotalElements() .EQ. 0, &
          "DEALLOCATE(obj): no elements")
END BLOCK

END PROGRAM main
