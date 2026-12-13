!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the cell, face and edge orientation of an element
!
! Elemdata_GetOrientation returns the cell, face and edge orientation
! of an element. The cell orientation is always [1, 1, 1].
! Elemdata_GetFaceOrient, Elemdata_GetEdgeOrient and
! Elemdata_GetCellOrient return one of them. The mesh sets edgeOrient
! and faceOrient when it builds the edges and faces; here the test
! sets them directly. The element is a Quadrangle4 with 4 edges and
! one face.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_GetCellOrient
  USE Elemdata_Class, ONLY: Elemdata_GetEdgeOrient
  USE Elemdata_Class, ONLY: Elemdata_GetFaceOrient
  USE Elemdata_Class, ONLY: Elemdata_GetOrientation
  USE Elemdata_Class, ONLY: Elemdata_GetTotalEdgeOrient
  USE Elemdata_Class, ONLY: Elemdata_GetTotalFaceOrient
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: INT8
  USE GlobalData, ONLY: Quadrangle4
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj, globalElemNum=13_I4B, &
                    globalNodes=[1, 5, 9, 7], name=Quadrangle4)
  obj%edgeOrient = INT([1, 1, -1, -1], kind=INT8)
  ALLOCATE (obj%faceOrient(3, 1))
  obj%faceOrient(:, 1) = INT([1, -1, 1], kind=INT8)

  ! Test 1: sizes
  BLOCK
    CALL OK(Elemdata_GetTotalEdgeOrient(obj) .EQ. 4_I4B, &
            "GetTotalEdgeOrient")
    CALL OK(Elemdata_GetTotalFaceOrient(obj) .EQ. 3_I4B, &
            "GetTotalFaceOrient")
  END BLOCK

  ! Test 2: one orientation at a time
  BLOCK
    INTEGER(I4B) :: buf(4), fo(3, 6), tsize, nrow, ncol
    CALL Elemdata_GetEdgeOrient(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 4_I4B .AND. ALL(buf .EQ. [1, 1, -1, -1]), &
            "GetEdgeOrient")
    CALL Elemdata_GetFaceOrient(obj=obj, ans=fo, nrow=nrow, ncol=ncol)
    CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 1_I4B, &
            "GetFaceOrient: shape")
    CALL OK(ALL(fo(:, 1) .EQ. [1, -1, 1]), "GetFaceOrient: values")
    CALL Elemdata_GetCellOrient(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 3_I4B .AND. ALL(buf(1:3) .EQ. 1), &
            "GetCellOrient")
  END BLOCK

  ! Test 3: all orientations at once
  BLOCK
    INTEGER(I4B) :: co(3), fo(3, 6), eo(12), tco, tfo(2), teo
    CALL Elemdata_GetOrientation(obj=obj, cellOrient=co, faceOrient=fo, &
                                 edgeOrient=eo, tCellOrient=tco, &
                                 tFaceOrient=tfo, tEdgeOrient=teo)
    CALL OK(tco .EQ. 3_I4B .AND. ALL(co .EQ. 1), &
            "GetOrientation: cell")
    CALL OK(ALL(tfo .EQ. [3, 1]) .AND. ALL(fo(:, 1) .EQ. [1, -1, 1]), &
            "GetOrientation: face")
    CALL OK(teo .EQ. 4_I4B .AND. ALL(eo(1:4) .EQ. [1, 1, -1, -1]), &
            "GetOrientation: edge")
  END BLOCK

  CALL Elemdata_Deallocate(obj)
END PROGRAM main
