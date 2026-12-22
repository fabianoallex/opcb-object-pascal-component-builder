unit UControlCreatorTests;

interface

uses
  DUnitX.TestFramework, Vcl.Forms, Vcl.Controls, Vcl.ExtCtrls, Vcl.StdCtrls, OPCB;

type
  [TestFixture]
  TControlCreatorTest = class
  private
    FForm: TForm;
    procedure ExternalMethod(const ACreator: TControlCreator);
    procedure DummyOnClickHandler(Sender: TObject);
    procedure AssertInsideCellAndCentered(const AWhat: string; AControl: TControl;
      ACellTop, ACellHeight: Integer);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test] procedure TestTopLeft;
    [Test] procedure TestTopLeftHorizontally;
    [Test] procedure TestTopLeftVertically;
    [Test] procedure TestIncTop;
    [Test] procedure TestIncLeft;
    [Test] procedure TestBreakHorizontally;
    [Test] procedure TestBreakVertically;
    [Test] procedure TestBreakHorizontallyWithIncrement;
    [Test] procedure TestBreakVerticallyWithIncrement;
    [Test] procedure TestBreakLineWithIncrement;
    [Test] procedure TestBreakColumnWithIncrement;
    [Test] procedure TestBreakAfterTopLeft;
    [Test] procedure TestTopAfterDiferentControlsHightsAndBreak;
    [Test] procedure TestLeftAfterDiferentControlsWidthsAndBreak;
    [Test] procedure TestSpaceHorizontally;
    [Test] procedure TestSpaceVertically;
    [Test] procedure TestSetControlHeight;
    [Test] procedure TestUnsetControlHeight;
    [Test] procedure TestSetControlWidth;
    [Test] procedure TestUnsetControlWidth;
    [Test] procedure TestExternal;
    [Test] procedure TestAddToRegistry;
    [Test] procedure TestRemoveControlFromRegistryOnDestroy;
    [Test] procedure TestReturnLastControlOnEmptyCreatorDoesNotRaise;
    [Test] procedure TestControlsIsolatedPerCreatorInSharedContext;
    [Test] procedure TestSubLevel;
    [Test] procedure TestSubLevelSubLevel;
    [Test] procedure TestSubLevelSuperLevel;
    [Test] procedure TestSubLevelEmpty;
    [Test] procedure TestSubLevelDirectionSuperLevelDirection;
    [Test] procedure TestSiblingSubLevelWithOptionsMatchesPositionalOverload;
    [Test] procedure TestSiblingSubLevelWithOptionsWithoutDirectionKeepsInheritedDirection;
    [Test] procedure TestSiblingSubLevelWithOptionsAndBuilderMatchesPositionalOverload;
    [Test] procedure TestRecalcParentSize;
    [Test] procedure TestRecalcParentSizeWithExtraSizes;
    [Test] procedure TestGridMode;
    [Test] procedure TestGridModeIgnoreAddAfterEndOfGrid;
    [Test] procedure TestGridModeNotIgnoreAddAfterEndOfGridWhenAutoExpand;
    [Test] procedure TestGridModeAutoExpandRows;
    [Test] procedure TestGridModeAutoExpandCols;
    [Test] procedure TestGridModeAutoExpandOnlyRows;
    [Test] procedure TestGridModeAutoExpandOnlyCols;
    [Test] procedure TestGridModeWithSubLevel;
    [Test] procedure TestGridSkipCell;
    [Test] procedure TestGridSkipCells;
    [Test] procedure TestGridRowHeight;
    [Test] procedure TestGridColWidth;
    [Test] procedure TestGridRowSpan;
    [Test] procedure TestGridColSpan;
    [Test] procedure TestGridRowSpanOnlyOnce;
    [Test] procedure TestGridColSpanOnlyOnce;
    [Test] procedure TestGridRowSpanOutOfBounds;
    [Test] procedure TestGridColSpanOutOfBounds;
    [Test] procedure TestGridRowSpanExpandGridRows;
    [Test] procedure TestGridColSpanExpandGridCols;
    [Test] procedure TestGridGotoCell;
    [Test] procedure TestGridRowSpanWithSpace;
    [Test] procedure TestGridColSpanWithSpace;
    [Test] procedure TestCellStrechHorizontal;
    [Test] procedure TestCellStrechVertical;
    [Test] procedure TestCellStrechAll;
    [Test] procedure TestCellNoStrech;
    [Test] procedure TestCellNoStrechCenter;
    [Test] procedure TestCellNoStrechTop;
    [Test] procedure TestCellNoStrechTopRight;
    [Test] procedure TestCellNoStrechRight;
    [Test] procedure TestCellNoStrechBottomRight;
    [Test] procedure TestCellNoStrechBottom;
    [Test] procedure TestCellNoStrechBottomLeft;
    [Test] procedure TestCellNoStrechLeft;
    [Test] procedure TestCellNoStrechTopLeft;
    [Test] procedure TestGridRowOffset;
    [Test] procedure TestGridColOffset;
    [Test] procedure TestGridBreakLine;
    [Test] procedure TestGridBreakColumn;
    [Test] procedure TestGrid1x1;
    [Test] procedure TestGridGoToLastCell;
    [Test] procedure TestGridSpanOverlapRaises;
    [Test] procedure TestBreakLineOnLastRowIsNoOp;
    [Test] procedure TestBreakColumnOnLastColIsNoOp;
    [Test] procedure TestSubLevelWithNonWinControlRaises;
    [Test] procedure TestAddWithGridFullDiscardsOutReference;
    [Test] procedure TestAlignControlsRight;
    [Test] procedure TestAlignControlsRightWithPadding;
    [Test] procedure TestMoveControlsSingleControlAppliesDelta;
    [Test] procedure TestMoveControlsByNamesAppliesDeltaToEach;
    [Test] procedure TestMoveControlsByNamesRaisesWhenControlNotFound;
    [Test] procedure TestSetTopLeftNearControlBelow;
    [Test] procedure TestSetTopLeftNearControlRight;
    [Test] procedure TestSetTopLeftNearControlsBelow;
    [Test] procedure TestSetTopLeftNearControlsRight;
    [Test] procedure TestSetTopLeftNearGroupBelow;
    [Test] procedure TestSetTopLeftNearGroupRight;
    [Test] procedure TestRecalcParentHeightOnly;
    [Test] procedure TestRecalcParentWidthOnly;
    [Test] procedure TestCenterControlsHorizontally;
    [Test] procedure TestCenterControlsVertically;
    [Test] procedure TestCenterControlsInParentHorizontally;
    [Test] procedure TestCenterControlsInParentVertically;
    [Test] procedure TestCenterControlInParentHorizontally;
    [Test] procedure TestCopyHeightAppliesReferenceHeight;
    [Test] procedure TestCopyWidthAppliesReferenceWidth;
    [Test] procedure TestCopySizeAppliesReferenceWidthAndHeight;
    [Test] procedure TestCopyHeightRaisesWhenControlNotFound;
    [Test] procedure TestCopyWidthRaisesWhenControlNotFound;
    [Test] procedure TestCopySizeRaisesWhenControlNotFound;
    [Test] procedure TestReturnCurrentLevel;
    [Test] procedure TestAddControlBuilderIsFreedNotLeaked;
    [Test] procedure TestAddControlBuilderExceptionDuringBuildStillFreesBuilder;
    [Test] procedure TestAddControlBuilderExceptionDuringBuildNullsOutReference;
    [Test] procedure TestSetDefaultPropAppliesToMatchingClass;
    [Test] procedure TestSetDefaultPropDoesNotOverrideExplicitGenericProp;
    [Test] procedure TestSetDefaultPropDoesNotOverrideExplicitTypedProp;
    [Test] procedure TestSetDefaultPropAppliesTypedPropWhenUnset;
    [Test] procedure TestSetDefaultPropMatchesSubclasses;
    [Test] procedure TestSetDefaultPropDoesNotMatchUnrelatedClass;
    [Test] procedure TestSetDefaultPropInheritsIntoSubLevel;
    [Test] procedure TestUnsetDefaultPropsRemovesForClass;
    [Test] procedure TestSetDefaultPropInSubLevelDoesNotLeakToParentAfterSuperLevel;
    [Test] procedure TestSetDefaultPropAppliesToTop;
    [Test] procedure TestSetDefaultPropDoesNotOverrideExplicitWithPropForTypedName;
    [Test] procedure TestSetDefaultPropAppliesInGridMode;
    [Test] procedure TestSetDefaultPropDoesNotOverrideGridComputedSize;
    [Test] procedure TestSetDefaultPropAppliesViaSubLevelWithBuilder;
    [Test] procedure TestSetDefaultPropInSubLevelOverridesParentForSameProp;
    [Test] procedure TestSetDefaultPropCalledTwiceAtSameLevelLastOneWins;
    [Test] procedure TestSetControlHeightOverridesSetDefaultPropForSameProp;
    [Test] procedure TestSetDefaultPropMoreSpecificClassWinsWhenRegisteredFirst;
    [Test] procedure TestSetDefaultPropMoreSpecificClassWinsWhenRegisteredLast;
    [Test] procedure TestSetDefaultPropIgnoresTagNameOwner;
    [Test] procedure TestSetDefaultPropIgnoresParent;
    [Test] procedure TestSetDefaultPropIgnoresOnClick;
    [Test] procedure TestSetDefaultHeightAppliesWhenBuilderHasNone;
    [Test] procedure TestSetDefaultHeightIsInheritedBySubLevel;
    [Test] procedure TestSetDefaultHeightCalledTwiceReplacesAndUnsetRemoves;
    [Test] procedure TestUnsetDefaultPropRemovesOnlyThatProp;
    [Test] procedure TestSetDefaultWidthAndHeight;
    [Test] procedure TestGridSetDefaultHeightPlacesAndSizesControls;
    [Test] procedure TestGridBuilderHeightWinsOverSetDefaultHeight;
    [Test] procedure TestGridCloserClassDefaultWinsOverSetDefaultHeight;
    [Test] procedure TestGridWithPropHeightIsNotPlacedWithDefaultHeight;
    [Test] procedure TestControlBuilderNewFillsTypedReference;
    [Test] procedure TestControlBuilderNewChainsLikeCreate;
    [Test] procedure TestSetOwnerAndParentDirectly;
    [Test] procedure TestSetParentDirectly;
    [Test] procedure TestGetControlGeneric;
    [Test] procedure TestGridControlWithoutHeightIsCenteredInsideCell;
    [Test] procedure TestGridDefaultHeightSetInsideGridPlacesAndSizesControls;
    [Test] procedure TestGridDefaultHeightSetBeforeGridInitReachesGridControls;
    [Test] procedure TestGridBuilderHeightWinsOverDefaultHeight;
    [Test] procedure TestGridStretchKeepsCellHeightOverDefaultHeight;
    [Test] procedure TestGridControlAfterFinishAndBreakLineStartsBelowGrid;
    [Test] procedure TestRecalcParentSizeSetsFormClientSize;
    [Test] procedure TestRecalcParentSizeSetsPanelClientSize;
  end;

implementation

uses
  System.SysUtils, System.TypInfo, System.Rtti;

type
  TCountingControlBuilder = class(TControlBuilder)
  public
    destructor Destroy; override;
  end;

var
  GControlBuilderDestroyCount: Integer = 0;

destructor TCountingControlBuilder.Destroy;
begin
  Inc(GControlBuilderDestroyCount);
  inherited;
end;

procedure TControlCreatorTest.ExternalMethod(const ACreator: TControlCreator);
var
  ControlBuilder: TControlBuilder;
begin
  ControlBuilder := TControlBuilder.Create(TPanel, 'PanelTest');
  ControlBuilder.WithCaption('EXTERNAL-TEST');
  ACreator.Add<TControl>(ControlBuilder);
end;

procedure TControlCreatorTest.DummyOnClickHandler(Sender: TObject);
begin
  // Vazio de proposito - so serve pra ter um endereco de metodo concreto
  // pra comparar com B.OnClick nos testes de SetDefaultProp('OnClick', ...).
end;

procedure TControlCreatorTest.Setup;
begin
  FForm := TForm.Create(nil);
end;

procedure TControlCreatorTest.TearDown;
begin
  FForm.Free;
end;

procedure TControlCreatorTest.TestTopLeft;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .Add(TControlBuilder.Create(TPanel, P));

    Assert.AreEqual(10, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(20, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestTopLeftHorizontally;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .SetDirection(cpdHorizontal)
      .Add(TControlBuilder.Create(TPanel).WithWidth(15).WithHeight(15))
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(10 + 0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(20 + 15, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestTopLeftVertically;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .SetDirection(cpdVertical)
      .Add(TControlBuilder.Create(TPanel).WithWidth(15).WithHeight(15))
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(10 + 15, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(20 + 0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestIncTop;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .IncTop(13)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(10 + 13, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(20, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestIncLeft;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .IncLeft(13)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(10, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(20 + 13, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakHorizontally;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Break
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(10, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakVertically;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Break
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(15, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakHorizontallyWithIncrement;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Break(5)
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(10 + 5, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakVerticallyWithIncrement;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Break(5)
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(15 + 5, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakLineWithIncrement;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .BreakLine(5)
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(10 + 5, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakColumnWithIncrement;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .BreakColumn(5)
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(15 + 5, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakAfterTopLeft;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .SetTopLeft(40, 30) // muda o local de referencia do break
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(5, 5))
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(5, 5))
      .Break
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(40 + 5, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(30, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestTopAfterDiferentControlsHightsAndBreak;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithHeight(15))
      .Add(TControlBuilder.Create(TPanel).WithHeight(25)) // maior incluido primeiro
      .Break
      .Add(TControlBuilder.Create(TPanel, P1).WithHeight(5))
    ;
    Assert.AreEqual(25, P1.Top, 'Propriedade Top diferente da esperada para P1');

    ControlCreator
      .Add(TControlBuilder.Create(TPanel).WithHeight(25)) // maior incluido segundo
      .Add(TControlBuilder.Create(TPanel).WithHeight(15))
      .Break
      .Add(TControlBuilder.Create(TPanel, P2))
    ;
    Assert.AreEqual(25 + 25, P2.Top, 'Propriedade Top diferente da esperada para P2');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestLeftAfterDiferentControlsWidthsAndBreak;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .Add(TControlBuilder.Create(TPanel).WithWidth(15))
      .Add(TControlBuilder.Create(TPanel).WithWidth(25)) // maior incluido primeiro
      .Break
      .Add(TControlBuilder.Create(TPanel, P1).WithWidth(5))
    ;
    Assert.AreEqual(25, P1.Left, 'Propriedade Left diferente da esperada para P1');

    ControlCreator
      .Add(TControlBuilder.Create(TPanel).WithWidth(25)) // maior incluido segundo
      .Add(TControlBuilder.Create(TPanel).WithWidth(15))
      .Break
      .Add(TControlBuilder.Create(TPanel, P2))
    ;
    Assert.AreEqual(25 + 25, P2.Left, 'Propriedade Left diferente da esperada para P2');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSpaceHorizontally;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(7, 8)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(15 + 8, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSpaceVertically;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .SetSpace(7, 8)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    Assert.AreEqual(10 + 7, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetControlHeight;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .SetControlHeight(33)
      .Add(TControlBuilder.Create(TPanel, P1).WithHeight(44)) // tem que sobrepor com 33
      .Add(TControlBuilder.Create(TPanel, P2))
    ;

    Assert.AreEqual(33, P1.Height, 'Propriedade Height de P1 diferente da esperada');
    Assert.AreEqual(33, P2.Height, 'Propriedade Height de P2 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestUnsetControlHeight;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
  DefaultPanel: TPanel;
begin
  // O valor default de Height de um TPanel recem-criado difere entre VCL e
  // LCL, entao comparamos contra um TPanel de referencia em vez de um
  // literal fixo.
  DefaultPanel := TPanel.Create(nil);
  try
    ControlCreator := TControlCreator.Create;
    try
      ControlCreator
        .SetOwnerAndParent(FForm, FForm)
        .SetTopLeft(10, 20)
        .SetControlHeight(33)
        .Add(TControlBuilder.Create(TPanel).WithHeight(44))
        .Add(TControlBuilder.Create(TPanel))
        .UnsetControlHeight
        .Add(TControlBuilder.Create(TPanel, P1).WithHeight(44)) // agora tem que ser considerado os 44
        .Add(TControlBuilder.Create(TPanel, P2))
      ;

      Assert.AreEqual(44, P1.Height, 'Propriedade Height de P1 diferente da esperada');
      Assert.AreEqual(DefaultPanel.Height, P2.Height, 'Propriedade Height de P2 diferente da esperada');
    finally
      ControlCreator.Free;
    end;
  finally
    DefaultPanel.Free;
  end;
end;

procedure TControlCreatorTest.TestSetControlWidth;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .SetControlWidth(33)
      .Add(TControlBuilder.Create(TPanel, P1).WithWidth(44)) // tem que sobrepor com 33
      .Add(TControlBuilder.Create(TPanel, P2))
    ;

    Assert.AreEqual(33, P1.Width, 'Propriedade Width de P1 diferente da esperada');
    Assert.AreEqual(33, P2.Width, 'Propriedade Width de P2 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestUnsetControlWidth;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
  DefaultPanel: TPanel;
begin
  // Ver comentario em TestUnsetControlHeight: Width default tambem difere
  // entre VCL e LCL.
  DefaultPanel := TPanel.Create(nil);
  try
    ControlCreator := TControlCreator.Create;
    try
      ControlCreator
        .SetOwnerAndParent(FForm, FForm)
        .SetTopLeft(10, 20)
        .SetControlWidth(33)
        .Add(TControlBuilder.Create(TPanel).WithWidth(44))
        .Add(TControlBuilder.Create(TPanel))
        .UnsetControlWidth
        .Add(TControlBuilder.Create(TPanel, P1).WithWidth(44)) // agora tem que ser considerado os 44
        .Add(TControlBuilder.Create(TPanel, P2))
      ;

      Assert.AreEqual(44, P1.Width, 'Propriedade Width de P1 diferente da esperada');
      Assert.AreEqual(DefaultPanel.Width, P2.Width, 'Propriedade Width de P2 diferente da esperada');
    finally
      ControlCreator.Free;
    end;
  finally
    DefaultPanel.Free;
  end;
end;

procedure TControlCreatorTest.TestExternal;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    P := nil;

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .External(ExternalMethod) // inclui um Panel com Caption 'EXTERNAL-TEST'
    ;

    P := ControlCreator.GetControl('PanelTest') as TPanel;

    Assert.IsNotNull(P, 'Variavel P nao deveria ser nil');
    Assert.AreEqual('EXTERNAL-TEST', P.Caption, 'Propriedade Caption diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAddToRegistry;
var
  ControlCreator: TControlCreator;
begin
  ControlCreator := TControlCreator.Create;
  try
    Assert.AreEqual(0, ControlCreator.Controls.Count,
      'A quantidade de controles no registro diferente do esperado');

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel))
    ;

    Assert.AreEqual(1, ControlCreator.Controls.Count,
      'A quantidade de controles no registro diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestRemoveControlFromRegistryOnDestroy;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    Assert.AreEqual(0, ControlCreator.Controls.Count,
      'A quantidade de controles no registro diferente do esperado');

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'panel_test'))
    ;

    P := ControlCreator.GetControl('panel_test') as TPanel;
    Assert.AreEqual(1, ControlCreator.Controls.Count,
      'A quantidade de controles no registro diferente do esperado');

    // ao destruir o objeto, automaticamente deve ser removido do registro
    P.Free;

    Assert.AreEqual(0, ControlCreator.Controls.Count,
      'A quantidade de controles no registro diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestReturnLastControlOnEmptyCreatorDoesNotRaise;
var
  ControlCreator: TControlCreator;
  Ctrl: TControl;
begin
  // Regressao: "if Self.Controls.Count > 0 then;" tinha um ";" solto que
  // tornava a guarda inerte, causando excecao ao acessar .Last de uma
  // lista vazia.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator.ReturnLastControl(Ctrl);
    Assert.IsNull(Ctrl, 'Ctrl deveria ser nil quando nao ha nenhum controle criado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestControlsIsolatedPerCreatorInSharedContext;
var
  CreatorA, CreatorB: TControlCreator;
begin
  // Regressao: Controls devolvia Registry.Controls (todo o contexto
  // compartilhado), entao um creator enxergava controles criados por outro
  // creator que usasse a mesma chave de contexto.
  CreatorA := TControlCreator.Create('SharedContextTest');
  CreatorB := TControlCreator.Create('SharedContextTest');
  try
    CreatorA
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel))
    ;
    CreatorB
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel))
      .Add(TControlBuilder.Create(TPanel))
    ;

    Assert.AreEqual(1, CreatorA.Controls.Count,
      'CreatorA deveria ver so os controles que ele mesmo criou');
    Assert.AreEqual(2, CreatorB.Controls.Count,
      'CreatorB deveria ver so os controles que ele mesmo criou');
  finally
    CreatorA.Free;
    CreatorB.Free;
  end;
end;

procedure TControlCreatorTest.TestSubLevel;
var
  ControlCreator: TControlCreator;
  InitialLevel, NewLevel: TControlCreatorLevel;
begin
  ControlCreator := TControlCreator.Create;
  try
    InitialLevel := ControlCreator.CurrentLevel;

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithHeight(50).WithLeft(60))
      .SubLevel;

    NewLevel := ControlCreator.CurrentLevel;

    Assert.IsTrue(InitialLevel <> NewLevel,
      Format('Level inicial deve ser diferente do level atual. [%s, %s]',
        [InitialLevel.GroupName, NewLevel.GroupName]));
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSubLevelSubLevel;
var
  ControlCreator: TControlCreator;
  InitialLevel, NewLevel_01, NewLevel_02: TControlCreatorLevel;
begin
  ControlCreator := TControlCreator.Create;
  try
    InitialLevel := ControlCreator.CurrentLevel;

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel).WithHeight(50).WithLeft(60))
      .SubLevel;

    NewLevel_01 := ControlCreator.CurrentLevel;

    ControlCreator.SubLevel;

    NewLevel_02 := ControlCreator.CurrentLevel;

    Assert.IsTrue(InitialLevel <> NewLevel_01,
      Format('Level inicial deve ser diferente do novo level 01. [%s, %s]',
        [InitialLevel.GroupName, NewLevel_01.GroupName]));

    Assert.IsTrue(NewLevel_01 <> NewLevel_02,
      Format('Novo Level 01 deve ser diferente do novo level 02. [%s, %s]',
        [NewLevel_01.GroupName, NewLevel_02.GroupName]));
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSubLevelSuperLevel;
var
  ControlCreator: TControlCreator;
  InitialLevel, InitialLevelBack: TControlCreatorLevel;
begin
  ControlCreator := TControlCreator.Create;
  try
    InitialLevel := ControlCreator.CurrentLevel;

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel
      .SuperLevel;

    InitialLevelBack := ControlCreator.CurrentLevel;

    Assert.IsTrue(InitialLevel = InitialLevelBack,
      Format('Level inicial deve ser igual ao level atual. [%s, %s]',
        [InitialLevel.GroupName, InitialLevelBack.GroupName]));
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSubLevelEmpty;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .SubLevel
      .SuperLevel
      .Add(TControlBuilder.Create(TPanel, P));

    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSubLevelDirectionSuperLevelDirection;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
  InitialDirection, SubLevelDirection, SuperLevelDirection: TControlCreatorDirection;
begin
  ControlCreator := TControlCreator.Create;
  try
    InitialDirection := ControlCreator.CurrentLevel.Direction;

    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetControlWidth(80)
      .SetControlHeight(50)
      .SetDirection(cpdHorizontal)
      .Add(TControlBuilder.Create(TPanel))
      .SubLevel
        .SetControlWidth(80)
        .SetControlHeight(50)
        .SetDirection(cpdVertical)
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel, P1))
    ;

    SubLevelDirection := ControlCreator.CurrentLevel.Direction;

    ControlCreator
      .SuperLevel
      .Add(TControlBuilder.Create(TPanel, P2))
    ;

    SuperLevelDirection := ControlCreator.CurrentLevel.Direction;

    Assert.IsTrue(SuperLevelDirection = cpdHorizontal, 'InitialLevel com direcao diferente da esperada.');
    Assert.IsTrue(SubLevelDirection = cpdVertical, 'SubLevel com direcao diferente da esperada.');
    Assert.IsTrue(SuperLevelDirection = cpdHorizontal, 'SuperLevel com direcao diferente da esperada.');
    Assert.IsTrue(InitialDirection = SuperLevelDirection,
      'InitialLevel e SuperLevel deveriam ter a mesma direcao');

    Assert.AreEqual(50, P1.Top, 'Propriedade Top do Panel diferente da esperada');
    Assert.AreEqual(80 + 80, P2.Left, 'Propriedade Left do Panel diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSiblingSubLevelWithOptionsMatchesPositionalOverload;
var
  CreatorOptions, CreatorPositional: TControlCreator;
  POptions, PPositional: TPanel;
begin
  // O overload TControlCreatorSiblingSubLevelOptions existe so pra evitar a
  // explosao combinatoria de overloads posicionais (Direction/GroupName/
  // Break); ele precisa produzir exatamente o mesmo resultado que o
  // overload posicional equivalente.
  CreatorOptions := TControlCreator.Create;
  CreatorPositional := TControlCreator.Create;
  try
    CreatorOptions
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .SubLevel('first')
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .SiblingSubLevel(
        TControlCreatorSiblingSubLevelOptions.Create
          .WithDirection(cpdVertical)
          .WithGroup('second')
          .WithBreak
      )
      .Add(TControlBuilder.Create(TPanel, POptions))
    ;

    CreatorPositional
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .SubLevel('first')
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .SiblingSubLevel(cpdVertical, 'second', True)
      .Add(TControlBuilder.Create(TPanel, PPositional))
    ;

    Assert.AreEqual(PPositional.Top, POptions.Top, 'Top diferente entre o overload de Options e o posicional equivalente');
    Assert.AreEqual(PPositional.Left, POptions.Left, 'Left diferente entre o overload de Options e o posicional equivalente');
    Assert.AreEqual(CreatorPositional.CurrentLevel.GroupName, CreatorOptions.CurrentLevel.GroupName, 'GroupName do level diferente entre Options e posicional');
    Assert.IsTrue(CreatorPositional.CurrentLevel.Direction = CreatorOptions.CurrentLevel.Direction, 'Direction do level diferente entre Options e posicional');
  finally
    CreatorOptions.Free;
    CreatorPositional.Free;
  end;
end;

procedure TControlCreatorTest.TestSiblingSubLevelWithOptionsWithoutDirectionKeepsInheritedDirection;
var
  ControlCreator: TControlCreator;
  P: TPanel;
  DirectionBefore, DirectionAfter: TControlCreatorDirection;
begin
  // Quando Options nao chama WithDirection, HasDirection fica False e o
  // level novo deve herdar a direcao do level pai, igual ao overload
  // posicional SiblingSubLevel(AGroupName, ABreak) (sem ADirection).
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
      .SubLevel('first')
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(15, 10))
    ;
    DirectionBefore := ControlCreator.CurrentLevel.Direction;

    // SiblingSubLevel sai do level 'first' (SuperLevel) antes de abrir o
    // novo level 'g' - por isso precisa estar dentro de algum SubLevel
    // antes de ser chamado, senao levanta "SuperLevel chamado no nivel raiz".
    ControlCreator
      .SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithGroup('g'))
      .Add(TControlBuilder.Create(TPanel, P))
    ;
    DirectionAfter := ControlCreator.CurrentLevel.Direction;

    Assert.IsTrue(DirectionBefore = DirectionAfter, 'Direcao deveria ser herdada do level pai quando Options nao chama WithDirection');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSiblingSubLevelWithOptionsAndBuilderMatchesPositionalOverload;
var
  CreatorOptions, CreatorPositional: TControlCreator;
  ContainerOptions, ContainerPositional: TPanel;
  POptions, PPositional: TPanel;
begin
  // Mesma equivalencia de TestSiblingSubLevelWithOptionsMatchesPositionalOverload,
  // mas para o overload de SiblingSubLevel que recebe um TControlBuilder
  // (o caminho que tambem cobre a especializacao generica IControlBuilder<TBuild>,
  // ja que o overload concreto delega pra SiblingSubLevel<TControl>).
  CreatorOptions := TControlCreator.Create;
  CreatorPositional := TControlCreator.Create;
  try
    CreatorOptions
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, ContainerOptions).WithWidthAndHeight(100, 100))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
      .SiblingSubLevel(
        TControlBuilder.Create(TPanel),
        TControlCreatorSiblingSubLevelOptions.Create.WithDirection(cpdVertical).WithBreak
      )
      .Add(TControlBuilder.Create(TPanel, POptions))
    ;

    CreatorPositional
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, ContainerPositional).WithWidthAndHeight(100, 100))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
      .SiblingSubLevel(TControlBuilder.Create(TPanel), cpdVertical, True)
      .Add(TControlBuilder.Create(TPanel, PPositional))
    ;

    Assert.AreEqual(PPositional.Top, POptions.Top, 'Top diferente entre o overload de Options com builder e o posicional equivalente');
    Assert.AreEqual(PPositional.Left, POptions.Left, 'Left diferente entre o overload de Options com builder e o posicional equivalente');
  finally
    CreatorOptions.Free;
    CreatorPositional.Free;
  end;
end;

procedure TControlCreatorTest.TestRecalcParentSize;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, P).WithHeight(10).WithLeft(15))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Break
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .RecalcParentSize
      .SuperLevel
    ;

    Assert.AreEqual(25 * 2, P.Height, 'Propriedade Height diferente da esperada');
    Assert.AreEqual(20 * 5, P.Width, 'Propriedade Width diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestRecalcParentSizeWithExtraSizes;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, P).WithHeight(10).WithLeft(15))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Break
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .RecalcParentSize(12, 17)
      .SuperLevel
    ;

    Assert.AreEqual(25 * 2 + 12, P.Height, 'Propriedade Height diferente da esperada');
    Assert.AreEqual(20 * 5 + 17, P.Width, 'Propriedade Width diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridMode;
var
  ControlCreator: TControlCreator;
  P1, P2, P3, P4: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 2)
        .GridSetCellWidthAndHeight(6, 7)
        .Add(TControlBuilder.Create(TPanel, P1))
        .Add(TControlBuilder.Create(TPanel, P2))
        .Add(TControlBuilder.Create(TPanel, P3))
        .Add(TControlBuilder.Create(TPanel, P4))
      .GridFinish
    ;

    Assert.AreEqual(0, P1.Top, 'Propriedade Top diferente da esperada para P1');
    Assert.AreEqual(0, P2.Top, 'Propriedade Top diferente da esperada para P2');
    Assert.AreEqual(7, P3.Top, 'Propriedade Top diferente da esperada para P3');
    Assert.AreEqual(7, P4.Top, 'Propriedade Top diferente da esperada para P4');

    Assert.AreEqual(0, P1.Left, 'Propriedade Left diferente da esperada para P1');
    Assert.AreEqual(6, P2.Left, 'Propriedade Left diferente da esperada para P2');
    Assert.AreEqual(0, P3.Left, 'Propriedade Left diferente da esperada para P3');
    Assert.AreEqual(6, P4.Left, 'Propriedade Left diferente da esperada para P4');

    Assert.AreEqual(7, P1.Height, 'Propriedade Height diferente da esperada para P1');
    Assert.AreEqual(7, P2.Height, 'Propriedade Height diferente da esperada para P2');
    Assert.AreEqual(7, P3.Height, 'Propriedade Height diferente da esperada para P3');
    Assert.AreEqual(7, P4.Height, 'Propriedade Height diferente da esperada para P4');

    Assert.AreEqual(6, P1.Width, 'Propriedade Width diferente da esperada para P1');
    Assert.AreEqual(6, P2.Width, 'Propriedade Width diferente da esperada para P2');
    Assert.AreEqual(6, P3.Width, 'Propriedade Width diferente da esperada para P3');
    Assert.AreEqual(6, P4.Width, 'Propriedade Width diferente da esperada para P4');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeIgnoreAddAfterEndOfGrid;
var
  ControlCreator: TControlCreator;
  P1, P2, P3, P4, P5: TPanel;
begin
  P1 := nil;
  P2 := nil;
  P3 := nil;
  P4 := nil;
  P5 := nil;

  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 2)
        .GridSetCellWidthAndHeight(6, 7)
        .Add(TControlBuilder.Create(TPanel, P1))
        .Add(TControlBuilder.Create(TPanel, P2))
        .Add(TControlBuilder.Create(TPanel, P3))
        .Add(TControlBuilder.Create(TPanel, P4))
        .Add(TControlBuilder.Create(TPanel, P5)) // deve ignorar pois ja finalizou o grid
      .GridFinish
    ;

    Assert.IsNotNull(P1, 'P1 nao deveria ser nil');
    Assert.IsNotNull(P2, 'P2 nao deveria ser nil');
    Assert.IsNotNull(P3, 'P3 nao deveria ser nil');
    Assert.IsNotNull(P4, 'P4 nao deveria ser nil');
    Assert.IsNull(P5, 'P5 deveria ser nil');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeNotIgnoreAddAfterEndOfGridWhenAutoExpand;
var
  ControlCreator: TControlCreator;
  P1, P2, P3, P4, P5: TPanel;
begin
  P1 := nil;
  P2 := nil;
  P3 := nil;
  P4 := nil;
  P5 := nil;

  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 2)
        .GridAutoExpand
        .GridSetCellWidthAndHeight(6, 7)
        .Add(TControlBuilder.Create(TPanel, P1))
        .Add(TControlBuilder.Create(TPanel, P2))
        .Add(TControlBuilder.Create(TPanel, P3))
        .Add(TControlBuilder.Create(TPanel, P4))
        .Add(TControlBuilder.Create(TPanel, P5)) // ao adicionar esse registro grid se expande
      .GridFinish
    ;

    Assert.IsNotNull(P1, 'P1 nao deveria ser nil');
    Assert.IsNotNull(P2, 'P2 nao deveria ser nil');
    Assert.IsNotNull(P3, 'P3 nao deveria ser nil');
    Assert.IsNotNull(P4, 'P4 nao deveria ser nil');
    Assert.IsNotNull(P5, 'P5 nao deveria ser nil');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeAutoExpandRows;
var
  ControlCreator: TControlCreator;
  RowsBeforeExpand: Integer;
  RowsAfterExpand: Integer;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 2)
        .GridAutoExpand
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .GridReturnNumberOfRows(RowsBeforeExpand)
        .Add(TControlBuilder.Create(TPanel)) // ao adicionar esse registro grid se expande
        .GridReturnNumberOfRows(RowsAfterExpand)
      .GridFinish
    ;

    Assert.AreEqual(2, RowsBeforeExpand,
      'O numero de linhas do grid antes de expandir esta diferente do esperado');
    Assert.AreEqual(3, RowsAfterExpand,
      'O numero de linhas do grid depois de expandir esta diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeAutoExpandCols;
var
  ControlCreator: TControlCreator;
  ColsBeforeExpand: Integer;
  ColsAfterExpand: Integer;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(2, 2)
        .GridAutoExpand
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .GridReturnNumberOfCols(ColsBeforeExpand)
        .Add(TControlBuilder.Create(TPanel)) // ao adicionar esse registro grid se expande
        .GridReturnNumberOfCols(ColsAfterExpand)
      .GridFinish
    ;

    Assert.AreEqual(2, ColsBeforeExpand,
      'O numero de colunas do grid antes de expandir esta diferente do esperado');
    Assert.AreEqual(3, ColsAfterExpand,
      'O numero de colunas do grid depois de expandir esta diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeAutoExpandOnlyRows;
var
  ControlCreator: TControlCreator;
  RowsBeforeExpand: Integer;
  RowsAfterExpand: Integer;
  ColsBeforeExpand: Integer;
  ColsAfterExpand: Integer;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  P := nil;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 2)
        .GridAutoExpandRows // aqui define que apenas expande Linhas
        .Add(TControlBuilder.Create(TPanel).WithCaption('1'))
        .Add(TControlBuilder.Create(TPanel).WithCaption('2'))
        .Add(TControlBuilder.Create(TPanel).WithCaption('3'))
        .Add(TControlBuilder.Create(TPanel).WithCaption('4'))

        .GridReturnNumberOfRows(RowsBeforeExpand)
        .Add(TControlBuilder.Create(TPanel).WithCaption('5')) // aqui expande automaticamente linhas para 3
        .GridReturnNumberOfRows(RowsAfterExpand)

        .SetDirection(cpdVertical) // ao mudar de direcao, apos preencher a ultima celula da coluna, tenta criar nova coluna

        .Add(TControlBuilder.Create(TPanel).WithCaption('6'))
        .GridReturnNumberOfCols(ColsBeforeExpand)
        .Add(TControlBuilder.Create(TPanel, P).WithCaption('7')) // aqui ignora pois nao expande colunas
        .GridReturnNumberOfCols(ColsAfterExpand)
      .GridFinish
    ;

    Assert.AreEqual(2, RowsBeforeExpand, 'O numero de linhas do grid antes de expandir esta diferente do esperado');
    Assert.AreEqual(3, RowsAfterExpand, 'O numero de linhas do grid depois de expandir esta diferente do esperado');
    Assert.AreEqual(2, ColsBeforeExpand, 'O numero de colunas do grid antes de expandir esta diferente do esperado');
    Assert.AreEqual(2, ColsAfterExpand, 'O numero de colunas do grid depois de expandir esta diferente do esperado');

    Assert.IsNull(P, 'P deveria ser nil, pois o grid pode expandir apenas linhas e nao colunas');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeAutoExpandOnlyCols;
var
  ControlCreator: TControlCreator;
  RowsBeforeExpand: Integer;
  RowsAfterExpand: Integer;
  ColsBeforeExpand: Integer;
  ColsAfterExpand: Integer;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  P := nil;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(2, 2)
        .GridAutoExpandCols // aqui define que apenas expande Colunas
        .Add(TControlBuilder.Create(TPanel).WithCaption('1'))
        .Add(TControlBuilder.Create(TPanel).WithCaption('2'))
        .Add(TControlBuilder.Create(TPanel).WithCaption('3'))
        .Add(TControlBuilder.Create(TPanel).WithCaption('4'))

        .GridReturnNumberOfCols(ColsBeforeExpand)
        .Add(TControlBuilder.Create(TPanel).WithCaption('5')) // aqui expande automaticamente colunas para 3
        .GridReturnNumberOfCols(ColsAfterExpand)

        .SetDirection(cpdHorizontal)

        .Add(TControlBuilder.Create(TPanel).WithCaption('6'))
        .GridReturnNumberOfRows(RowsBeforeExpand)
        .Add(TControlBuilder.Create(TPanel, P).WithCaption('7')) // aqui ignora pois nao expande linhas
        .GridReturnNumberOfRows(RowsAfterExpand)
      .GridFinish
    ;

    Assert.AreEqual(2, ColsBeforeExpand, 'O numero de colunas do grid antes de expandir esta diferente do esperado');
    Assert.AreEqual(3, ColsAfterExpand, 'O numero de colunas do grid depois de expandir esta diferente do esperado');
    Assert.AreEqual(2, RowsBeforeExpand, 'O numero de linhas do grid antes de expandir esta diferente do esperado');
    Assert.AreEqual(2, RowsAfterExpand, 'O numero de linhas do grid depois de expandir esta diferente do esperado');

    Assert.IsNull(P, 'P deveria ser nil, pois o grid pode expandir apenas colunas e nao linhas');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridModeWithSubLevel;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(4, 4)
        .GridSetCellWidthAndHeight(20, 25)
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        // sublevel na segunda linha e na segunda coluna
        .SubLevel
          // P1 e P2 estao em um sublevel dentro de uma celula, mas nao
          // devem se comportar como conteudo da celula
          .Add(TControlBuilder.Create(TPanel, P1).WithWidthAndHeight(6, 7))
          .Add(TControlBuilder.Create(TPanel, P2))
        .SuperLevel
      .GridFinish
    ;

    Assert.AreEqual(25, P1.Top, 'Propriedade Top de P1 diferente da esperada');
    Assert.AreEqual(20, P1.Left, 'Propriedade Left de P1 diferente da esperada');

    Assert.AreEqual(25, P2.Top, 'Propriedade Top de P2 diferente da esperada');
    Assert.AreEqual(20 + 6, P2.Left, 'Propriedade Left de P2 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridSkipCell;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 3)
        .GridSetCellWidthAndHeight(10, 15)
        .Add(TControlBuilder.Create(TPanel))
        .GridSkipCell
        .Add(TControlBuilder.Create(TPanel, P))
      .GridFinish
    ;

    Assert.AreEqual(10 + 10, P.Left, 'Propriedade Left diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridSkipCells;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(1, 4)
        .GridSetCellWidthAndHeight(10, 15)
        .Add(TControlBuilder.Create(TPanel))
        .GridSkipCells(2)
        .Add(TControlBuilder.Create(TPanel, P))
      .GridFinish
    ;

    Assert.AreEqual(10 * 3, P.Left, 'Propriedade Left diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowHeight;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60) // altura padrao da linha = 60
        .GridSetRowHeight(0, 100) // altera a linha 0 para altura = 100

        .Add(TControlBuilder.Create(TPanel, P1)) // p1 esta na linha 0
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel, P2)) // p2 esta na linha 2
      .GridFinish
    ;

    Assert.AreEqual(100, P1.Height, 'Propriedade Height de P1 diferente do esperada');
    Assert.AreEqual(60, P2.Height, 'Propriedade Height de P2 diferente do esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColWidth;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60) // largura padrao da coluna = 50
        .GridSetColWidth(0, 90) // altera a coluna 0 para largura = 90

        .Add(TControlBuilder.Create(TPanel, P1)) // p1 esta na coluna 0
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel, P2)) // p2 esta na coluna 2
      .GridFinish
    ;

    Assert.AreEqual(90, P1.Width, 'Propriedade Width de P1 diferente do esperada');
    Assert.AreEqual(50, P2.Width, 'Propriedade Width de P2 diferente do esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowSpan;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel, P1)) // sem rowspan
        .GridRowSpan(2)
        .Add(TControlBuilder.Create(TPanel, P2)) // com rowspan=2
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(60, P1.Height, 'Propriedade Height de P1 diferente da esperada');
    Assert.AreEqual(60 * 2, P2.Height, 'Propriedade Height de P2 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColSpan;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel, P1)) // sem colspan
        .GridColSpan(2)
        .Add(TControlBuilder.Create(TPanel, P2)) // com colspan=2
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(50, P1.Width, 'Propriedade Width de P1 diferente da esperada');
    Assert.AreEqual(50 * 2, P2.Width, 'Propriedade Width de P2 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowSpanOnlyOnce;
var
  ControlCreator: TControlCreator;
  P1, P2, P3: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(4, 2)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel, P1)) // sem rowspan
        .GridRowSpan(2)
        .Add(TControlBuilder.Create(TPanel, P2)) // com rowspan=2
        .Add(TControlBuilder.Create(TPanel, P3)) // sem rowspan automaticamente
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(60, P1.Height, 'Propriedade Height de P1 diferente da esperada');
    Assert.AreEqual(60 * 2, P2.Height, 'Propriedade Height de P2 diferente da esperada');
    Assert.AreEqual(60, P3.Height, 'Propriedade Height de P3 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColSpanOnlyOnce;
var
  ControlCreator: TControlCreator;
  P1, P2, P3: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 4)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel, P1)) // sem colspan
        .GridColSpan(2)
        .Add(TControlBuilder.Create(TPanel, P2)) // com colspan=2
        .Add(TControlBuilder.Create(TPanel, P3)) // sem colspan automaticamente
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(50, P1.Width, 'Propriedade Width de P1 diferente da esperada');
    Assert.AreEqual(50 * 2, P2.Width, 'Propriedade Width de P2 diferente da esperada');
    Assert.AreEqual(50, P3.Width, 'Propriedade Width de P3 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowSpanOutOfBounds;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel)) // sem rowspan

        // span 3 vai ultrapassar o limite da ultima linha do grid;
        // espera-se que limite a 2
        .GridRowSpan(3)

        .Add(TControlBuilder.Create(TPanel, P))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(60 * 2, P.Height, 'Propriedade Height de P diferente do esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColSpanOutOfBounds;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel))

        // span 3 vai ultrapassar o limite da ultima coluna do grid;
        // espera-se que limite a 2
        .GridColSpan(3)

        .Add(TControlBuilder.Create(TPanel, P))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(50 * 2, P.Width, 'Propriedade Width de P diferente do esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowSpanExpandGridRows;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(3, 3)
        .GridAutoExpand
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel)) // sem rowspan

        // span 3 vai ultrapassar o limite da ultima linha do grid;
        // espera-se que expanda o grid para 4 linhas
        .GridRowSpan(3)

        .Add(TControlBuilder.Create(TPanel, P)) // com rowspan=3
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(60 * 3, P.Height, 'Propriedade Height de P diferente do esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColSpanExpandGridCols;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(3, 3)
        .GridAutoExpand
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel))

        // span 3 vai ultrapassar o limite da ultima coluna do grid;
        // espera-se que expanda as colunas do grid
        .GridColSpan(3)

        .Add(TControlBuilder.Create(TPanel, P)) // com colspan=3
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(50 * 3, P.Width, 'Propriedade Width de P diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridGotoCell;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(5, 5)
        .GridSetCellWidthAndHeight(30, 42)
        .GridGotoCell(2, 3)
        .Add(TControlBuilder.Create(TPanel, P))
      .GridFinish
    ;

    Assert.AreEqual(42 * 2, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(30 * 3, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowSpanWithSpace;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .SetVerticalSpace(7) // espacamento entre duas linhas
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel))
        .GridRowSpan(2)
        .Add(TControlBuilder.Create(TPanel, P)) // com rowspan=2
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(60 * 2 + 7, P.Height, 'Propriedade Height diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColSpanWithSpace;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .SetHorizontalSpace(9) // espacamento entre as colunas
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .Add(TControlBuilder.Create(TPanel))
        .GridColSpan(2)
        .Add(TControlBuilder.Create(TPanel, P)) // com colspan=2
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
      .GridFinish
    ;

    Assert.AreEqual(50 * 2 + 9, P.Width, 'Propriedade Width diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellStrechHorizontal;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(50, 60)
        .GridCellStrechHorizontal // strech na horizontal = largura da celula
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(30, 25))
      .GridFinish
    ;

    Assert.AreEqual(50, P.Width, 'Propriedade Width diferente da esperada'); // usa largura da celula (streched)
    Assert.AreEqual(25, P.Height, 'Propriedade Height diferente da esperada'); // usa altura definida no builder (nao streched)
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellStrechVertical;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(50, 60)
        .GridCellStrechVertical // strech na vertical = altura da celula
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(30, 25))
      .GridFinish
    ;

    Assert.AreEqual(30, P.Width, 'Propriedade Width diferente da esperada'); // usa largura definida no builder (nao streched)
    Assert.AreEqual(60, P.Height, 'Propriedade Height diferente da esperada'); // usa altura da celula (streched)
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellStrechAll;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(50, 60)
        .GridCellStrechAll // strech na horizontal e vertical
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(30, 25)) // ignorados
      .GridFinish
    ;

    Assert.AreEqual(50, P.Width, 'Propriedade Width diferente da esperada');
    Assert.AreEqual(60, P.Height, 'Propriedade Height diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrech;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(50, 60)
        .GridCellNoStrech // sem strech
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(30, 25))
      .GridFinish
    ;

    Assert.AreEqual(30, P.Width, 'Propriedade Width diferente da esperada');
    Assert.AreEqual(25, P.Height, 'Propriedade Height diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechCenter;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpCenter)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual((60 div 2) - (10 div 2), P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual((50 div 2) - (14 div 2), P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechTop;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpTop)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual((60 div 2) - (10 div 2), P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechTopRight;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpTopRight)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual(60 - 10, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechRight;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpRight)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual(60 - 10, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual((50 div 2) - (14 div 2), P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechBottomRight;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpBottomRight)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual(60 - 10, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(50 - 14, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechBottom;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpBottom)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual((60 div 2) - (10 div 2), P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(50 - 14, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechBottomLeft;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpBottomLeft)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(50 - 14, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechLeft;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpLeft)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual((50 div 2) - (14 div 2), P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCellNoStrechTopLeft;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(60, 50)
        .GridCellNoStrech
        .GridCellPosition(cpTopLeft)
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(10, 14))
      .GridFinish
    ;

    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridRowOffset;
var
  ControlCreator: TControlCreator;
  P1, P2, P3, P4, P5, P6, P7, P8, P9: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .GridSetRowOffset(1, 15) // segunda linha com offset positivo de 15
        .Add(TControlBuilder.Create(TPanel, P1)) // linha 1
        .Add(TControlBuilder.Create(TPanel, P2)) // linha 1
        .Add(TControlBuilder.Create(TPanel, P3)) // linha 1

        .Add(TControlBuilder.Create(TPanel, P4)) // linha 2
        .Add(TControlBuilder.Create(TPanel, P5)) // linha 2
        .Add(TControlBuilder.Create(TPanel, P6)) // linha 2

        .Add(TControlBuilder.Create(TPanel, P7)) // linha 3
        .Add(TControlBuilder.Create(TPanel, P8)) // linha 3
        .Add(TControlBuilder.Create(TPanel, P9)) // linha 3
      .GridFinish
    ;

    // primeira coluna
    Assert.AreEqual(0, P1.Left, 'Propriedade Left de P1 diferente da esperada');
    Assert.AreEqual(15, P4.Left, 'Propriedade Left de P4 diferente da esperada'); // linha com offset
    Assert.AreEqual(0, P7.Left, 'Propriedade Left de P7 diferente da esperada');

    // segunda coluna
    Assert.AreEqual(50, P2.Left, 'Propriedade Left de P2 diferente da esperada');
    Assert.AreEqual(50 + 15, P5.Left, 'Propriedade Left de P5 diferente da esperada'); // linha com offset
    Assert.AreEqual(50, P8.Left, 'Propriedade Left de P8 diferente da esperada');

    // terceira coluna
    Assert.AreEqual(50 * 2, P3.Left, 'Propriedade Left de P3 diferente da esperada');
    Assert.AreEqual(50 * 2 + 15, P6.Left, 'Propriedade Left de P6 diferente da esperada'); // linha com offset
    Assert.AreEqual(50 * 2, P9.Left, 'Propriedade Left de P9 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridColOffset;
var
  ControlCreator: TControlCreator;
  P1, P2, P3, P4, P5, P6, P7, P8, P9: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(3, 3)
        .GridSetCellWidthAndHeight(50, 60)
        .GridSetColOffset(1, 15) // segunda coluna com offset positivo de 15
        .Add(TControlBuilder.Create(TPanel, P1)) // coluna 1
        .Add(TControlBuilder.Create(TPanel, P2)) // coluna 1
        .Add(TControlBuilder.Create(TPanel, P3)) // coluna 1

        .Add(TControlBuilder.Create(TPanel, P4)) // coluna 2
        .Add(TControlBuilder.Create(TPanel, P5)) // coluna 2
        .Add(TControlBuilder.Create(TPanel, P6)) // coluna 2

        .Add(TControlBuilder.Create(TPanel, P7)) // coluna 3
        .Add(TControlBuilder.Create(TPanel, P8)) // coluna 3
        .Add(TControlBuilder.Create(TPanel, P9)) // coluna 3
      .GridFinish
    ;

    // primeira linha
    Assert.AreEqual(0, P1.Top, 'Propriedade Top de P1 diferente da esperada');
    Assert.AreEqual(15, P4.Top, 'Propriedade Top de P4 diferente da esperada'); // coluna com offset
    Assert.AreEqual(0, P7.Top, 'Propriedade Top de P7 diferente da esperada');

    // segunda linha
    Assert.AreEqual(60, P2.Top, 'Propriedade Top de P2 diferente da esperada');
    Assert.AreEqual(60 + 15, P5.Top, 'Propriedade Top de P5 diferente da esperada'); // coluna com offset
    Assert.AreEqual(60, P8.Top, 'Propriedade Top de P8 diferente da esperada');

    // terceira linha
    Assert.AreEqual(60 * 2, P3.Top, 'Propriedade Top de P3 diferente da esperada');
    Assert.AreEqual(60 * 2 + 15, P6.Top, 'Propriedade Top de P6 diferente da esperada'); // coluna com offset
    Assert.AreEqual(60 * 2, P9.Top, 'Propriedade Top de P9 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridBreakLine;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdHorizontal)
      .GridInit(2, 4)
        .GridSetCellWidthAndHeight(10, 15)
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .BreakLine
        .Add(TControlBuilder.Create(TPanel, P)) // segunda linha, primeira coluna
      .GridFinish
    ;

    Assert.AreEqual(15, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(0, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridBreakColumn;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDirection(cpdVertical)
      .GridInit(4, 2)
        .GridSetCellWidthAndHeight(10, 15)
        .Add(TControlBuilder.Create(TPanel))
        .Add(TControlBuilder.Create(TPanel))
        .BreakColumn
        .Add(TControlBuilder.Create(TPanel, P)) // segunda coluna, primeira linha
      .GridFinish
    ;

    Assert.AreEqual(0, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(10, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGrid1x1;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    P := nil;
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(50, 50)
        .GridCellStrechAll
        .Add(TControlBuilder.Create(TPanel, P))
      .GridFinish
    ;

    Assert.IsNotNull(P, 'P nao deveria ser nil');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridGoToLastCell;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    P := nil;
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(2, 2)
        .GridGotoCell(1, 1)
        .GridSetCellWidthAndHeight(50, 50)
        .GridCellStrechAll
        .Add(TControlBuilder.Create(TPanel, P))
      .GridFinish
    ;

    Assert.IsNotNull(P, 'P nao deveria ser nil');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridSpanOverlapRaises;
// Regressao: Step so conferia se a celula INICIAL estava livre; o resto do
// span (via RowSpan/ColSpan) era marcado ocupado sem checar sobreposicao.
// Aqui a celula (0,0) esta livre, mas o span de 2 linhas invade (1,0), que
// ja foi ocupada por outro controle - deve lancar erro, nao sobrepor
// silenciosamente.
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(3, 3)
        .GridGotoCell(1, 0)
        .Add(TControlBuilder.Create(TPanel, P1)) // ocupa (1,0)
    ;

    try
      ControlCreator
        .GridGotoCell(0, 0)
        .GridRowSpan(2)
        .Add(TControlBuilder.Create(TPanel, P2)) // (0,0) livre, mas span invade (1,0) ja ocupada
      ;
    except
      on E: Exception do
        Raised := True;
    end;

    Assert.IsTrue(Raised, 'Sobreposicao de span deveria lancar excecao');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakLineOnLastRowIsNoOp;
// Regressao: BreakLine na ultima linha do grid chamava GridGotoCell(Rows,0),
// que lancava "GridGotoCell: linha fora dos limites" - um metodo que quem
// chamou BreakLine nunca invocou diretamente. Deve ser no-op, igual ao
// BreakLine fora do modo grid (que nunca lanca).
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(2, 2)
        .GridGotoCell(1, 0); // ja na ultima linha

    try
      ControlCreator.BreakLine;
    except
      on E: Exception do
        Raised := True;
    end;

    Assert.IsFalse(Raised, 'BreakLine na ultima linha nao deveria lancar excecao');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestBreakColumnOnLastColIsNoOp;
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(2, 2)
        .GridGotoCell(0, 1); // ja na ultima coluna

    try
      ControlCreator.BreakColumn;
    except
      on E: Exception do
        Raised := True;
    end;

    Assert.IsFalse(Raised, 'BreakColumn na ultima coluna nao deveria lancar excecao');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSubLevelWithNonWinControlRaises;
// Regressao: SubLevel fazia TWinControl(Control) via cast direto, sem
// checar o tipo. TLabel nao e TWinControl (e TGraphicControl) - passar um
// builder de TLabel para SubLevel deveria lancar um erro claro em vez de
// corromper o proximo Add silenciosamente. Tambem verifica que a excecao
// nao deixa FLevelStack com um nivel extra orfao (a checagem de tipo
// precisa rodar ANTES do SubLevel(AGroupName) empilhar um nivel novo) - um
// Add logo depois deve continuar criando no nivel original, com FForm
// como Parent direto.
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
  P: TPanel;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    try
      ControlCreator
        .SetOwnerAndParent(FForm, FForm)
        .SubLevel(TControlBuilder.Create(TLabel));
    except
      on E: Exception do
        Raised := True;
    end;

    Assert.IsTrue(Raised, 'SubLevel com um controle que nao e TWinControl deveria lancar excecao');

    P := nil;
    ControlCreator.Add(TControlBuilder.Create(TPanel, P));
    Assert.IsNotNull(P, 'P nao deveria ser nil');
    Assert.IsTrue(FForm = P.Parent,
      'Parent do controle criado depois deveria ser FForm diretamente (nivel nao deveria ter ficado corrompido)');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAddWithGridFullDiscardsOutReference;
// Regressao: quando o grid ja esta cheio, Add saia antes de chamar Build,
// entao o "out Reference" do builder nunca era escrito e a variavel ficava
// com o valor anterior (lixo) em vez de nil.
var
  ControlCreator: TControlCreator;
  Dummy: TPanel;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  Dummy := TPanel.Create(nil);
  try
    P2 := Dummy; // valor nao-nil conhecido, simulando "lixo" de uma referencia anterior
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .Add(TControlBuilder.Create(TPanel, P1))
        .Add(TControlBuilder.Create(TPanel, P2)) // grid ja cheio: nao deveria criar nem manter o valor antigo
    ;

    Assert.IsNotNull(P1, 'P1 deveria ter sido criado normalmente');
    Assert.IsNull(P2, 'P2 deveria ser nil (grid cheio, Build nunca chegou a ser chamado)');
  finally
    Dummy.Free;
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAlignControlsRight;
var
  ControlCreator: TControlCreator;
  RefPanel, Btn1, Btn2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(0, 10)
      .Add(TControlBuilder.Create(TPanel, 'ref_panel', RefPanel).WithWidth(250))
      .SetTopLeft(0, 0)
      .Add(TControlBuilder.Create(TPanel, 'btn1', Btn1).WithWidth(50))
      .Add(TControlBuilder.Create(TPanel, 'btn2', Btn2).WithLeft(50).WithWidth(60))
      .AlignControlsRight(['btn1', 'btn2'], ['ref_panel'])
    ;

    // borda direita do ref_panel: Left(10) + Width(250) = 260
    // grupo [btn1, btn2] tem largura total 110, deslocado para que a borda
    // direita do grupo coincida com a do ref_panel
    Assert.AreEqual(150, Btn1.Left, 'Left de btn1 diferente do esperado');
    Assert.AreEqual(200, Btn2.Left, 'Left de btn2 diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAlignControlsRightWithPadding;
var
  ControlCreator: TControlCreator;
  RefPanel, Btn1: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(0, 10)
      .Add(TControlBuilder.Create(TPanel, 'ref_panel', RefPanel).WithWidth(250))
      .SetTopLeft(0, 0)
      .Add(TControlBuilder.Create(TPanel, 'btn1', Btn1).WithWidth(50))
      .AlignControlsRight(['btn1'], ['ref_panel'], 10) // com 10px de padding
    ;

    // borda direita do ref_panel (260) - largura de btn1 (50) - padding (10)
    Assert.AreEqual(260 - 50 - 10, Btn1.Left, 'Left de btn1 diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetOwnerAndParentDirectly;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsTrue(FForm = P.Owner, 'Owner do controle diferente do esperado');
    Assert.IsTrue(FForm = P.Parent, 'Parent do controle diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetParentDirectly;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetParent(FForm)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsTrue(FForm = P.Parent, 'Parent do controle diferente do esperado');
  finally
    // SetParent (diferente de SetOwnerAndParent) nao define Owner, entao P
    // nao e liberado automaticamente pelo FForm.Free do TearDown.
    P.Free;
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGetControlGeneric;
var
  ControlCreator: TControlCreator;
begin
  // Regressao: GetControl<T> chamava Registry.GetControl<T> internamente
  // sem "specialize" (necessario apenas no FPC); no Delphi a chamada
  // generica direta ja e o padrao correto.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'painel_generico'))
    ;

    Assert.IsNotNull(ControlCreator.GetControl<TPanel>('painel_generico'),
      'GetControl<T> nao deveria devolver nil');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestMoveControlsSingleControlAppliesDelta;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, P).WithTop(10).WithLeft(20))
      .MoveControls(P, 5, 7)
    ;

    Assert.AreEqual(20 + 5, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(10 + 7, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestMoveControlsByNamesAppliesDeltaToEach;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'p1', P1).WithTop(10).WithLeft(20))
      .Add(TControlBuilder.Create(TPanel, 'p2', P2).WithTop(30).WithLeft(40))
      .MoveControls(['p1', 'p2'], 5, 7)
    ;

    Assert.AreEqual(20 + 5, P1.Left, 'Propriedade Left de P1 diferente da esperada');
    Assert.AreEqual(10 + 7, P1.Top, 'Propriedade Top de P1 diferente da esperada');
    Assert.AreEqual(40 + 5, P2.Left, 'Propriedade Left de P2 diferente da esperada');
    Assert.AreEqual(30 + 7, P2.Top, 'Propriedade Top de P2 diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestMoveControlsByNamesRaisesWhenControlNotFound;
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator.SetOwnerAndParent(FForm, FForm);

    try
      ControlCreator.MoveControls(['inexistente'], 1, 1);
    except
      on E: Exception do
        Raised := Pos('inexistente', E.Message) > 0;
    end;

    Assert.IsTrue(Raised, 'Deveria ter levantado excecao para controle inexistente');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetTopLeftNearControlBelow;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithTop(10).WithLeft(20).WithWidthAndHeight(50, 30))
      .SetTopLeftNearControl('ref', rpBelow)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(20, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(10 + 30 + 5, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetTopLeftNearControlRight;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithTop(10).WithLeft(20).WithWidthAndHeight(50, 30))
      .SetTopLeftNearControl('ref', rpRight)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(10, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(20 + 50 + 6, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetTopLeftNearControlsBelow;
var
  ControlCreator: TControlCreator;
  Ref1, Ref2, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .Add(TControlBuilder.Create(TPanel, 'ref1', Ref1).WithTop(10).WithLeft(20).WithWidthAndHeight(50, 30))
      .Add(TControlBuilder.Create(TPanel, 'ref2', Ref2).WithTop(10).WithLeft(80).WithWidthAndHeight(50, 60))
      .SetTopLeftNearControls(['ref1', 'ref2'], rpBelow)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    // Bounds envelope de [ref1, ref2]: Left=20 (min), Bottom=max(40, 70)=70
    Assert.AreEqual(20, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(70 + 5, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetTopLeftNearControlsRight;
var
  ControlCreator: TControlCreator;
  Ref1, Ref2, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .Add(TControlBuilder.Create(TPanel, 'ref1', Ref1).WithTop(10).WithLeft(20).WithWidthAndHeight(50, 30))
      .Add(TControlBuilder.Create(TPanel, 'ref2', Ref2).WithTop(10).WithLeft(80).WithWidthAndHeight(50, 60))
      .SetTopLeftNearControls(['ref1', 'ref2'], rpRight)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    // Bounds envelope de [ref1, ref2]: Right=max(70, 130)=130
    Assert.AreEqual(10, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(130 + 6, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetTopLeftNearGroupBelow;
var
  ControlCreator: TControlCreator;
  G1, G2, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .SubLevel('g')
        .Add(TControlBuilder.Create(TPanel, G1).WithTop(10).WithLeft(20).WithWidthAndHeight(50, 30))
        .Add(TControlBuilder.Create(TPanel, G2).WithTop(10).WithLeft(80).WithWidthAndHeight(50, 60))
      .SuperLevel
      .SetTopLeftNearGroup('g', rpBelow)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(20, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(70 + 5, P.Top, 'Propriedade Top diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetTopLeftNearGroupRight;
var
  ControlCreator: TControlCreator;
  G1, G2, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetSpace(5, 6)
      .SubLevel('g')
        .Add(TControlBuilder.Create(TPanel, G1).WithTop(10).WithLeft(20).WithWidthAndHeight(50, 30))
        .Add(TControlBuilder.Create(TPanel, G2).WithTop(10).WithLeft(80).WithWidthAndHeight(50, 60))
      .SuperLevel
      .SetTopLeftNearGroup('g', rpRight)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(10, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(130 + 6, P.Left, 'Propriedade Left diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestRecalcParentHeightOnly;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, P).WithWidth(999).WithHeight(10).WithLeft(15))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .RecalcParentHeight
      .SuperLevel
    ;

    Assert.AreEqual(25, P.Height, 'Propriedade Height diferente da esperada');
    Assert.AreEqual(999, P.Width, 'Propriedade Width nao deveria ser alterada por RecalcParentHeight');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestRecalcParentWidthOnly;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, P).WithHeight(999).WithWidth(10).WithLeft(15))
        .Add(TControlBuilder.Create(TPanel).WithWidthAndHeight(20, 25))
        .RecalcParentWidth
      .SuperLevel
    ;

    Assert.AreEqual(20, P.Width, 'Propriedade Width diferente da esperada');
    Assert.AreEqual(999, P.Height, 'Propriedade Height nao deveria ser alterada por RecalcParentWidth');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCenterControlsHorizontally;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithTop(0).WithLeft(0).WithWidthAndHeight(100, 10))
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithTop(50).WithLeft(0).WithWidthAndHeight(20, 10))
      .CenterControlsHorizontally(['p'], ['ref'])
    ;

    // Centro X do ref: 0 + 100/2 = 50. Left de P para centralizar: 50 - 20/2 = 40
    Assert.AreEqual(40, P.Left, 'Propriedade Left diferente da esperada');
    Assert.AreEqual(50, P.Top, 'Propriedade Top nao deveria mudar');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCenterControlsVertically;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithTop(0).WithLeft(0).WithWidthAndHeight(10, 100))
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithTop(0).WithLeft(50).WithWidthAndHeight(10, 20))
      .CenterControlsVertically(['p'], ['ref'])
    ;

    // Centro Y do ref: 0 + 100/2 = 50. Top de P para centralizar: 50 - 20/2 = 40
    Assert.AreEqual(40, P.Top, 'Propriedade Top diferente da esperada');
    Assert.AreEqual(50, P.Left, 'Propriedade Left nao deveria mudar');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCenterControlsInParentHorizontally;
var
  ControlCreator: TControlCreator;
  P: TPanel;
  ExpectedCenterX: Single;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithTop(0).WithLeft(0).WithWidthAndHeight(20, 10))
      .CenterControlsInParentHorizontally(['p'])
    ;

    // Nao fixamos o ClientWidth de FForm (depende do ambiente), entao
    // comparamos contra o valor real em runtime em vez de um literal.
    ExpectedCenterX := FForm.ClientWidth / 2;
    Assert.AreEqual(ExpectedCenterX, P.Left + (P.Width / 2), 0.5, 'Centro horizontal de P diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCenterControlsInParentVertically;
var
  ControlCreator: TControlCreator;
  P: TPanel;
  ExpectedCenterY: Single;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithTop(0).WithLeft(0).WithWidthAndHeight(10, 20))
      .CenterControlsInParentVertically(['p'])
    ;

    ExpectedCenterY := FForm.ClientHeight / 2;
    Assert.AreEqual(ExpectedCenterY, P.Top + (P.Height / 2), 0.5, 'Centro vertical de P diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCenterControlInParentHorizontally;
var
  ControlCreator: TControlCreator;
  P: TPanel;
  ExpectedCenterX: Single;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, P).WithTop(0).WithLeft(0).WithWidthAndHeight(20, 10))
      .CenterControlInParentHorizontally
    ;

    ExpectedCenterX := FForm.ClientWidth / 2;
    Assert.AreEqual(ExpectedCenterX, P.Left + (P.Width / 2), 0.5, 'Centro horizontal de P diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCopyHeightAppliesReferenceHeight;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithWidthAndHeight(50, 77))
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithWidthAndHeight(50, 10))
      .CopyHeight(['p'], ['ref'])
    ;

    Assert.AreEqual(77, P.Height, 'Propriedade Height diferente da esperada');
    Assert.AreEqual(50, P.Width, 'Propriedade Width nao deveria mudar');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCopyWidthAppliesReferenceWidth;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithWidthAndHeight(88, 30))
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithWidthAndHeight(10, 30))
      .CopyWidth(['p'], ['ref'])
    ;

    Assert.AreEqual(88, P.Width, 'Propriedade Width diferente da esperada');
    Assert.AreEqual(30, P.Height, 'Propriedade Height nao deveria mudar');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCopySizeAppliesReferenceWidthAndHeight;
var
  ControlCreator: TControlCreator;
  Ref, P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref', Ref).WithWidthAndHeight(88, 77))
      .Add(TControlBuilder.Create(TPanel, 'p', P).WithWidthAndHeight(10, 10))
      .CopySize(['p'], ['ref'])
    ;

    Assert.AreEqual(88, P.Width, 'Propriedade Width diferente da esperada');
    Assert.AreEqual(77, P.Height, 'Propriedade Height diferente da esperada');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCopyHeightRaisesWhenControlNotFound;
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref').WithWidthAndHeight(50, 77))
    ;

    try
      ControlCreator.CopyHeight(['inexistente'], ['ref']);
    except
      on E: Exception do
        Raised := Pos('inexistente', E.Message) > 0;
    end;

    Assert.IsTrue(Raised, 'Deveria ter levantado excecao para controle inexistente');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCopyWidthRaisesWhenControlNotFound;
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref').WithWidthAndHeight(50, 77))
    ;

    try
      ControlCreator.CopyWidth(['inexistente'], ['ref']);
    except
      on E: Exception do
        Raised := Pos('inexistente', E.Message) > 0;
    end;

    Assert.IsTrue(Raised, 'Deveria ter levantado excecao para controle inexistente');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestCopySizeRaisesWhenControlNotFound;
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.Create(TPanel, 'ref').WithWidthAndHeight(50, 77))
    ;

    try
      ControlCreator.CopySize(['inexistente'], ['ref']);
    except
      on E: Exception do
        Raised := Pos('inexistente', E.Message) > 0;
    end;

    Assert.IsTrue(Raised, 'Deveria ter levantado excecao para controle inexistente');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestReturnCurrentLevel;
var
  ControlCreator: TControlCreator;
  Level: TControlCreatorLevel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel('g')
      .ReturnCurrentLevel(Level)
    ;

    Assert.IsTrue(ControlCreator.CurrentLevel = Level, 'Level devolvido deveria ser o mesmo objeto do CurrentLevel');
    Assert.AreEqual('g', Level.GroupName, 'GroupName do level devolvido diferente do esperado');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAddControlBuilderIsFreedNotLeaked;
var
  ControlCreator: TControlCreator;
begin
  // Simetria com TestAddMenuBuilderIsFreedNotLeaked (UMenuCreatorTests.pas):
  // o Creator assume posse do builder em Add e deve libera-lo exatamente
  // uma vez.
  GControlBuilderDestroyCount := 0;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TCountingControlBuilder.Create(TPanel))
    ;

    Assert.AreEqual(1, GControlBuilderDestroyCount, 'O builder do controle deveria ter sido liberado exatamente uma vez');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAddControlBuilderExceptionDuringBuildStillFreesBuilder;
var
  ControlCreator: TControlCreator;
  Raised: Boolean;
begin
  // Vazamento-em-excecao e uma classe recorrente de bug nesta lib - o
  // builder precisa ser liberado mesmo quando WithProp aponta pra uma
  // propriedade inexistente e Build lanca EPropertyError, nao so no
  // caminho feliz.
  GControlBuilderDestroyCount := 0;
  Raised := False;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator.SetOwnerAndParent(FForm, FForm);

    try
      ControlCreator.Add(TCountingControlBuilder.Create(TPanel).WithProp('FooBar', 123));
    except
      on E: EPropertyError do
        Raised := True;
    end;

    Assert.IsTrue(Raised, 'Deveria ter lancado EPropertyError para propriedade inexistente');
    Assert.AreEqual(1, GControlBuilderDestroyCount, 'O builder do controle deveria ter sido liberado mesmo com Build lancando excecao');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestAddControlBuilderExceptionDuringBuildNullsOutReference;
var
  ControlCreator: TControlCreator;
  Dummy: TPanel;
  P: TPanel;
  Raised: Boolean;
begin
  // O outro ponto que chama DiscardReferences - dentro do except de
  // TObjectBuilderBase.Build, quando CreateObject ja criou o objeto mas
  // ApplyPendingProps falha - precisa deixar a referencia externa nil em
  // vez de apontar pro objeto ja liberado.
  ControlCreator := TControlCreator.Create;
  Dummy := TPanel.Create(nil);
  Raised := False;
  try
    P := Dummy; // valor nao-nil conhecido, simulando "lixo" de uma referencia anterior
    ControlCreator.SetOwnerAndParent(FForm, FForm);

    try
      ControlCreator.Add(TControlBuilder.Create(TPanel, P).WithProp('FooBar', 123));
    except
      on E: EPropertyError do
        Raised := True;
    end;

    Assert.IsTrue(Raised, 'Deveria ter lancado EPropertyError para propriedade inexistente');
    Assert.IsNull(P, 'P deveria ser nil (Build falhou depois de criar o objeto, referencia nao pode ficar pendurada)');
  finally
    Dummy.Free;
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.AssertInsideCellAndCentered(const AWhat: string;
  AControl: TControl; ACellTop, ACellHeight: Integer);
var
  GapAbove, GapBelow: Integer;
begin
  Assert.IsTrue(AControl.Height > 0,
    Format('%s: height should be > 0, got %d', [AWhat, AControl.Height]));
  Assert.IsTrue(AControl.Top >= ACellTop,
    Format('%s: top %d is above the cell top %d', [AWhat, AControl.Top, ACellTop]));
  Assert.IsTrue(AControl.Top + AControl.Height <= ACellTop + ACellHeight,
    Format('%s: bottom %d is below the cell bottom %d',
      [AWhat, AControl.Top + AControl.Height, ACellTop + ACellHeight]));
  GapAbove := AControl.Top - ACellTop;
  GapBelow := (ACellTop + ACellHeight) - (AControl.Top + AControl.Height);
  Assert.IsTrue(Abs(GapAbove - GapBelow) <= 1,
    Format('%s: not vertically centered (gap above %d, gap below %d)',
      [AWhat, GapAbove, GapBelow]));
end;

procedure TControlCreatorTest.TestGridControlWithoutHeightIsCenteredInsideCell;
var
  ControlCreator: TControlCreator;
  E: array[0..3] of TEdit;
  I: Integer;
begin
  // A 2x2 grid of edits with no height (neither on the builder nor as a
  // default): each edit keeps its own height and is centered in its cell.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .GridInit(2, 2)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E[0]))
        .Add(TControlBuilder.Create(TEdit, E[1]))
        .Add(TControlBuilder.Create(TEdit, E[2]))
        .Add(TControlBuilder.Create(TEdit, E[3]))
      .GridFinish;

    for I := 0 to 3 do
    begin
      AssertInsideCellAndCentered(Format('edit %d', [I]), E[I], 12 + 28 * (I div 2), 28);
      Assert.AreEqual(12 + 100 * (I mod 2), E[I].Left, Format('edit %d: left', [I]));
      Assert.AreEqual(100, E[I].Width, Format('edit %d: width (horizontal stretch)', [I]));
    end;
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridDefaultHeightSetInsideGridPlacesAndSizesControls;
var
  ControlCreator: TControlCreator;
  E: array[0..3] of TEdit;
  I: Integer;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .GridInit(2, 2)
        .SetControlHeight(20)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E[0]))
        .Add(TControlBuilder.Create(TEdit, E[1]))
        .Add(TControlBuilder.Create(TEdit, E[2]))
        .Add(TControlBuilder.Create(TEdit, E[3]))
      .GridFinish;

    for I := 0 to 3 do
    begin
      Assert.AreEqual(20, E[I].Height, Format('edit %d: height', [I]));
      Assert.AreEqual(12 + 28 * (I div 2) + 4, E[I].Top, Format('edit %d: top', [I]));
    end;
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridDefaultHeightSetBeforeGridInitReachesGridControls;
var
  ControlCreator: TControlCreator;
  E: array[0..3] of TEdit;
  I: Integer;
begin
  // GridInit opens an internal level; the default size set on the level the
  // grid is opened from must still apply to the grid's controls.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .SetControlHeight(20)
      .GridInit(2, 2)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E[0]))
        .Add(TControlBuilder.Create(TEdit, E[1]))
        .Add(TControlBuilder.Create(TEdit, E[2]))
        .Add(TControlBuilder.Create(TEdit, E[3]))
      .GridFinish;

    for I := 0 to 3 do
    begin
      Assert.AreEqual(20, E[I].Height, Format('edit %d: height', [I]));
      Assert.AreEqual(12 + 28 * (I div 2) + 4, E[I].Top, Format('edit %d: top', [I]));
    end;
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridBuilderHeightWinsOverDefaultHeight;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .GridInit(1, 1)
        .SetControlHeight(20)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellNoStrech
        .Add(TControlBuilder.Create(TPanel, P).WithWidthAndHeight(50, 16))
      .GridFinish;

    Assert.AreEqual(16, P.Height, 'height');
    Assert.AreEqual(50, P.Width, 'width');
    Assert.AreEqual(6, P.Top, 'top (centered)');
    Assert.AreEqual(25, P.Left, 'left (centered)');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridStretchKeepsCellHeightOverDefaultHeight;
var
  ControlCreator: TControlCreator;
  E: array[0..3] of TEdit;
  I: Integer;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .GridInit(2, 2)
        .SetControlWidthAndHeight(60, 20)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechAll
        .Add(TControlBuilder.Create(TEdit, E[0]))
        .Add(TControlBuilder.Create(TEdit, E[1]))
        .Add(TControlBuilder.Create(TEdit, E[2]))
        .Add(TControlBuilder.Create(TEdit, E[3]))
      .GridFinish;

    for I := 0 to 3 do
    begin
      Assert.AreEqual(28, E[I].Height, Format('edit %d: height (stretched)', [I]));
      Assert.AreEqual(100, E[I].Width, Format('edit %d: width (stretched)', [I]));
      Assert.AreEqual(12 + 28 * (I div 2), E[I].Top, Format('edit %d: top', [I]));
    end;
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridControlAfterFinishAndBreakLineStartsBelowGrid;
var
  ControlCreator: TControlCreator;
  E: array[0..3] of TEdit;
  B: TButton;
  I, MaxBottom: Integer;
begin
  // The probe from pascal-agenda-faa: a button row after the grid used to
  // start over the grid's last row.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .GridInit(2, 2)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E[0]))
        .Add(TControlBuilder.Create(TEdit, E[1]))
        .Add(TControlBuilder.Create(TEdit, E[2]))
        .Add(TControlBuilder.Create(TEdit, E[3]))
      .GridFinish
      .SetDirection(cpdHorizontal)
      .BreakLine(8)
      .Add(TControlBuilder.Create(TButton, B).WithWidth(80));

    MaxBottom := 0;
    for I := 0 to 3 do
      if E[I].Top + E[I].Height > MaxBottom then
        MaxBottom := E[I].Top + E[I].Height;

    Assert.IsTrue(B.Top >= MaxBottom + 8,
      Format('button top %d should be at least 8 below the last grid control (bottom %d)',
        [B.Top, MaxBottom]));
    // The grid's two rows of 28 end at 12 + 56 = 68.
    Assert.AreEqual(68 + 8, B.Top, 'button top: the grid bottom plus the BreakLine increment');
    Assert.AreEqual(12, B.Left, 'button left');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestRecalcParentSizeSetsFormClientSize;
var
  ControlCreator: TControlCreator;
  Form: TForm;
  B: TButton;
begin
  // On the VCL a form's Height/Width include its caption and borders; the
  // controls have to fit in its client area.
  Form := TForm.CreateNew(nil);
  try
    Form.BorderStyle := bsDialog;
    ControlCreator := TControlCreator.Create;
    try
      ControlCreator
        .SetOwnerAndParent(Form, Form)
        .SetTopLeft(100, 10)
        .Add(TControlBuilder.Create(TButton, B).WithWidthAndHeight(75, 25))
        .RecalcParentSize(10, 10);

      Assert.AreEqual(135, Form.ClientHeight, 'ClientHeight');
      Assert.AreEqual(B.Left + B.Width + 10, Form.ClientWidth, 'ClientWidth');
    finally
      ControlCreator.Free;
    end;
  finally
    Form.Free;
  end;
end;

procedure TControlCreatorTest.TestRecalcParentSizeSetsPanelClientSize;
var
  ControlCreator: TControlCreator;
  P: TPanel;
  B: TButton;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel(TControlBuilder.Create(TPanel, P));
    P.BorderStyle := bsSingle;
    // A window border (not BorderWidth, which only insets aligned children)
    // takes part of Height. Without a handle the VCL reports
    // ClientHeight = Height; with one it is the window's client area.
    P.HandleNeeded;
    ControlCreator
        .SetTopLeft(100, 10)
        .Add(TControlBuilder.Create(TButton, B).WithWidthAndHeight(75, 25))
        .RecalcParentSize(10, 10)
      .SuperLevel;

    Assert.AreEqual(135, P.ClientHeight, 'ClientHeight');
    Assert.AreEqual(B.Left + B.Width + 10, P.ClientWidth, 'ClientWidth');
    Assert.IsTrue(P.Height > P.ClientHeight, 'the border should take part of the panel''s Height');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropAppliesToMatchingClass;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // 'Enabled' nao tem campo dedicado (TOptional*) no builder - passa pelo
  // caminho generico (HasPendingProp/WithProp via RTTI).
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Enabled', False)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsFalse(P.Enabled, 'Enabled deveria ter sido definido pelo default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropDoesNotOverrideExplicitGenericProp;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Enabled', False)
      .Add(TControlBuilder.Create(TPanel, P).WithProp('Enabled', True))
    ;

    Assert.IsTrue(P.Enabled, 'Enabled definido explicitamente no builder deveria vencer o default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropDoesNotOverrideExplicitTypedProp;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // 'Height' TEM campo dedicado (TOptionalSingle) no builder - exercita o
  // outro caminho da checagem (HasValue em vez de HasPendingProp).
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 999)
      .Add(TControlBuilder.Create(TPanel, P).WithHeight(50))
    ;

    Assert.AreEqual(50, P.Height, 'Height definido explicitamente via WithHeight deveria vencer o default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropAppliesTypedPropWhenUnset;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 77)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(77, P.Height, 'Height deveria ter sido aplicado pelo default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropMatchesSubclasses;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Default registrado para TControl (ancestral) deve valer pra TPanel
  // (descendente), via InheritsFrom.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TControl, 'Enabled', False)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsFalse(P.Enabled, 'Default registrado pra TControl deveria valer pra TPanel (subclasse)');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropDoesNotMatchUnrelatedClass;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TButton, 'Enabled', False)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsTrue(P.Enabled, 'Default registrado pra TButton nao deveria afetar TPanel');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropInheritsIntoSubLevel;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Diferente de SetControlHeight/SetControlWidth (que o Clone reseta a
  // cada SubLevel), os defaults de propriedade sao herdados pelos levels
  // filhos - um tema definido na raiz continua valendo dentro de um
  // SubLevel aninhado.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Enabled', False)
      .SubLevel
        .Add(TControlBuilder.Create(TPanel, P))
      .SuperLevel
    ;

    Assert.IsFalse(P.Enabled, 'Default da raiz deveria valer dentro do SubLevel');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestUnsetDefaultPropsRemovesForClass;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Enabled', False)
      .UnsetDefaultProps(TPanel)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsTrue(P.Enabled, 'UnsetDefaultProps deveria ter removido o default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropInSubLevelDoesNotLeakToParentAfterSuperLevel;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Um default registrado DENTRO de um SubLevel nao deve "vazar" pro nivel
  // pai depois do SuperLevel - o Clone copia a lista, nao compartilha a
  // mesma instancia.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SubLevel
        .SetDefaultProp(TPanel, 'Enabled', False)
      .SuperLevel
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.IsTrue(P.Enabled, 'Default registrado dentro do SubLevel nao deveria valer no level pai');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropAppliesToTop;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Regressao: CreateControl preenche Top/Left (com o cursor do level)
  // ANTES de ApplyDefaultProps rodar, se a checagem de "ja setado" for
  // feita depois desse preenchimento automatico, Top/Left pareceriam
  // sempre ja setados e o default nunca seria aplicado. ApplyDefaultProps
  // agora roda no inicio de Add<TBuild>/SubLevel<TBuild>, antes de
  // qualquer preenchimento automatico.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Top', 42)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(42, P.Top, 'Top deveria ter sido aplicado pelo default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropDoesNotOverrideExplicitWithPropForTypedName;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Regressao: 'Height' tem campo dedicado (TOptionalSingle) no builder,
  // mas WithProp('Height', ...) nao passa por esse campo - so fica em
  // FProperties. IsPropSet cai pra HasPendingProp quando o campo dedicado
  // nao foi tocado.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 999)
      .Add(TControlBuilder.Create(TPanel, P).WithProp('Height', 50))
    ;

    Assert.AreEqual(50, P.Height, 'Height definido via WithProp deveria vencer o default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropAppliesInGridMode;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  // Um default pra uma propriedade NAO ligada a posicao/tamanho (Enabled)
  // deve continuar valendo dentro do modo grid - so Width/Height/Align/
  // Top/Left ficam de fora nesse modo.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Enabled', False)
      .GridInit(1, 2)
        .GridSetCellWidthAndHeight(20, 20)
        .Add(TControlBuilder.Create(TPanel, P1))
        .Add(TControlBuilder.Create(TPanel, P2))
      .GridFinish
    ;

    Assert.IsFalse(P1.Enabled, 'Default deveria ter sido aplicado a P1 mesmo em modo grid');
    Assert.IsFalse(P2.Enabled, 'Default deveria ter sido aplicado a P2 mesmo em modo grid');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropDoesNotOverrideGridComputedSize;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Um default pra 'Height' nao pode vencer o tamanho que o grid calculou
  // pra celula - senao SetDefaultProp quebraria silenciosamente qualquer
  // layout em grid que combinasse com um tema de altura/largura.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 999)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(20, 30)
        .Add(TControlBuilder.Create(TPanel, P))
      .GridFinish
    ;

    Assert.AreEqual(30, P.Height, 'Height calculado pelo grid nao deveria ser sobrescrito pelo default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropAppliesViaSubLevelWithBuilder;
var
  ControlCreator: TControlCreator;
  Container: TPanel;
begin
  // SubLevel(AControlBuilder) e o outro ponto de entrada real (alem de
  // Add) que cria um controle - precisa da mesma aplicacao de defaults.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Enabled', False)
      .SubLevel(TControlBuilder.Create(TPanel, Container))
      .SuperLevel
    ;

    Assert.IsFalse(Container.Enabled, 'Default deveria ter sido aplicado ao container criado via SubLevel');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropInSubLevelOverridesParentForSameProp;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Regressao: sem percorrer de tras pra frente, ApplyDefaultProps aplicava
  // a entrada do pai (a primeira encontrada) e pulava a entrada mais
  // especifica do SubLevel por causa do guard de IsPropSet.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 24)
      .SubLevel
        .SetDefaultProp(TPanel, 'Height', 30)
        .Add(TControlBuilder.Create(TPanel, P))
      .SuperLevel
    ;

    Assert.AreEqual(30, P.Height, 'Default mais especifico (do SubLevel) deveria vencer o herdado da raiz');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropCalledTwiceAtSameLevelLastOneWins;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 24)
      .SetDefaultProp(TPanel, 'Height', 30)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(30, P.Height, 'A segunda chamada de SetDefaultProp deveria vencer a primeira');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetControlHeightOverridesSetDefaultPropForSameProp;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  // Documentado (nao e bug): SetControlHeight ja vence ate um WithHeight
  // explicito na propria instancia - por consistencia, tambem vence um
  // SetDefaultProp para 'Height'.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetControlHeight(100)
      .SetDefaultProp(TPanel, 'Height', 50)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(100, P.Height, 'SetControlHeight deveria vencer o SetDefaultProp para a mesma propriedade');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropMoreSpecificClassWinsWhenRegisteredFirst;
var
  ControlCreator: TControlCreator;
  B: TButton;
begin
  // Regressao: o desempate entre defaults de CLASSES DIFERENTES pra mesma
  // propriedade era so "quem foi registrado por ultimo", nao "quem e mais
  // especifico". Igual CSS: TButton deveria vencer TControl aqui, nao
  // importa a ordem de registro.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TButton, 'Enabled', False)
      .SetDefaultProp(TControl, 'Enabled', True)
      .Add(TControlBuilder.Create(TButton, B))
    ;

    Assert.IsFalse(B.Enabled, 'Default de TButton (mais especifico) deveria vencer o de TControl, mesmo registrado antes');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropMoreSpecificClassWinsWhenRegisteredLast;
var
  ControlCreator: TControlCreator;
  B: TButton;
begin
  // Mesmo teste com a ordem de registro invertida - junto com o teste
  // anterior, prova que quem decide e a especificidade da classe, nao a
  // ordem de chamada.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TControl, 'Enabled', True)
      .SetDefaultProp(TButton, 'Enabled', False)
      .Add(TControlBuilder.Create(TButton, B))
    ;

    Assert.IsFalse(B.Enabled, 'Default de TButton (mais especifico) deveria vencer o de TControl, registrado antes ou depois');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropIgnoresTagNameOwner;
var
  ControlCreator: TControlCreator;
  B: TButton;
begin
  // Name/Tag/Owner nao tem TOptional* pra distinguir "nao setado" de
  // "valor padrao zero/vazio", entao SetDefaultProp simplesmente ignora
  // essas propriedades (IsUnsupportedDefaultPropName) em vez de arriscar
  // sobrescrever um valor explicito silenciosamente.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TButton, 'Tag', 999)
      .Add(TControlBuilder.Create(TButton, B).WithTag(5))
    ;

    Assert.AreEqual(NativeInt(5), B.Tag, 'Tag explicito nao pode ser sobrescrito por default');
  finally
    ControlCreator.Free;
  end;

  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TButton, 'Tag', 999)
      .Add(TControlBuilder.Create(TButton, B))
    ;

    Assert.AreEqual(NativeInt(0), B.Tag, 'Default de Tag deve ser ignorado, deixando o valor padrao da classe');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropIgnoresParent;
var
  ControlCreator: TControlCreator;
  B: TButton;
begin
  // Parent e aplicado por atribuicao direta em CreateControl (ABuilder.
  // Parent := CurrentLevel.Parent), nao via RTTI/WithProp - antes de
  // IsUnsupportedDefaultPropName excluir 'Parent', um default registrado
  // pra essa propriedade era enfileirado em FProperties e explodia em
  // EPropertyError na hora de aplicar (Parent nao e published em TControl).
  // O valor de teste e um Integer qualquer (0), nao um TWinControl real -
  // nao importa, ja que IsUnsupportedDefaultPropName ignora 'Parent' so
  // pelo nome, sem nunca olhar o valor.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TButton, 'Parent', 0)
      .Add(TControlBuilder.Create(TButton, B))
    ;

    Assert.AreSame(TWinControl(FForm), B.Parent, 'Parent deve continuar vindo do level, sem lancar excecao ao ignorar o default de Parent');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultPropIgnoresOnClick;
var
  ControlCreator: TControlCreator;
  B: TButton;
begin
  // OnClick e aplicado por atribuicao direta ao campo FOnClick tipado
  // (nao via RTTI) - qualquer valor basta pra provar que o nome 'OnClick'
  // e ignorado incondicionalmente antes de qualquer tentativa de
  // aplicacao (ver IsUnsupportedDefaultPropName).
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TButton, 'OnClick', 0)
      .Add(TControlBuilder.Create(TButton, B).WithOnClick(DummyOnClickHandler))
    ;

    Assert.IsTrue(Assigned(B.OnClick), 'OnClick explicito nao pode ser sobrescrito/afetado pelo default');
    Assert.IsTrue(
      (TMethod(B.OnClick).Code = @TControlCreatorTest.DummyOnClickHandler) and
      (TMethod(B.OnClick).Data = Pointer(Self)),
      'OnClick explicito deve permanecer o handler setado');
  finally
    ControlCreator.Free;
  end;
end;

function PanelClassDefaultHeight: Integer;
var
  P: TPanel;
begin
  P := TPanel.Create(nil);
  try
    Result := P.Height;
  finally
    P.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultHeightAppliesWhenBuilderHasNone;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  // Unlike SetControlHeight, the builder's own height wins.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(10, 20)
      .SetDefaultHeight(33)
      .Add(TControlBuilder.Create(TPanel, P1))
      .Add(TControlBuilder.Create(TPanel, P2).WithHeight(44))
    ;

    Assert.AreEqual(33, P1.Height, 'P1: the default height');
    Assert.AreEqual(44, P2.Height, 'P2: its builder''s height wins');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultHeightIsInheritedBySubLevel;
var
  ControlCreator: TControlCreator;
  Container, P: TPanel;
begin
  // Unlike SetControlHeight, a SubLevel inherits it.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultHeight(33)
      .SubLevel(TControlBuilder.Create(TPanel, Container).WithHeight(200))
        .Add(TControlBuilder.Create(TPanel, P))
      .SuperLevel
    ;

    Assert.AreEqual(200, Container.Height, 'Container: its builder''s height');
    Assert.AreEqual(33, P.Height, 'P, in the sub-level: the inherited default');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultHeightCalledTwiceReplacesAndUnsetRemoves;
var
  ControlCreator: TControlCreator;
  P1, P2: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultHeight(33)
      .SetDefaultHeight(35)
      .Add(TControlBuilder.Create(TPanel, P1))
      .UnsetDefaultHeight
      .Add(TControlBuilder.Create(TPanel, P2))
    ;

    Assert.AreEqual(35, P1.Height, 'P1: the second default replaced the first');
    Assert.AreEqual(PanelClassDefaultHeight, P2.Height, 'P2: no default left after UnsetDefaultHeight');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestUnsetDefaultPropRemovesOnlyThatProp;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultProp(TPanel, 'Height', 33)
      .SetDefaultProp(TPanel, 'Width', 44)
      .UnsetDefaultProp(TPanel, 'Height')
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(44, P.Width, 'Width: still the default');
    Assert.AreEqual(PanelClassDefaultHeight, P.Height, 'Height: its default was removed');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestSetDefaultWidthAndHeight;
var
  ControlCreator: TControlCreator;
  P: TPanel;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetDefaultWidthAndHeight(70, 30)
      .Add(TControlBuilder.Create(TPanel, P))
    ;

    Assert.AreEqual(70, P.Width, 'Width');
    Assert.AreEqual(30, P.Height, 'Height');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridSetDefaultHeightPlacesAndSizesControls;
var
  ControlCreator: TControlCreator;
  E: array[0..3] of TEdit;
  I: Integer;
begin
  // The same layout as with SetControlHeight(20) before GridInit
  // (TestGridDefaultHeightSetBeforeGridInitReachesGridControls).
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .SetDefaultHeight(20)
      .GridInit(2, 2)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E[0]))
        .Add(TControlBuilder.Create(TEdit, E[1]))
        .Add(TControlBuilder.Create(TEdit, E[2]))
        .Add(TControlBuilder.Create(TEdit, E[3]))
      .GridFinish;

    for I := 0 to 3 do
    begin
      Assert.AreEqual(20, E[I].Height, Format('edit %d: height', [I]));
      Assert.AreEqual(12 + 28 * (I div 2) + 4, E[I].Top, Format('edit %d: top', [I]));
    end;
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridBuilderHeightWinsOverSetDefaultHeight;
var
  ControlCreator: TControlCreator;
  E0, E1: TEdit;
begin
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .SetDefaultHeight(20)
      .GridInit(1, 2)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E0).WithHeight(24))
        .Add(TControlBuilder.Create(TEdit, E1))
      .GridFinish;

    Assert.AreEqual(24, E0.Height, 'E0: its builder''s height');
    Assert.AreEqual(12 + 2, E0.Top, 'E0: centered in the cell');
    Assert.AreEqual(20, E1.Height, 'E1: the default height');
    Assert.AreEqual(12 + 4, E1.Top, 'E1: centered in the cell');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridCloserClassDefaultWinsOverSetDefaultHeight;
var
  ControlCreator: TControlCreator;
  E: TEdit;
begin
  // SetDefaultHeight is a default for TControl: one for TEdit is closer.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .SetDefaultProp(TEdit, 'Height', 16)
      .SetDefaultHeight(20)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E))
      .GridFinish;

    Assert.AreEqual(16, E.Height, 'Height: the TEdit default');
    Assert.AreEqual(12 + 6, E.Top, 'Top: centered in the cell');
  finally
    ControlCreator.Free;
  end;
end;


procedure TControlCreatorTest.TestControlBuilderNewFillsTypedReference;
var
  ControlCreator: TControlCreator;
  E: TEdit;
begin
  E := nil;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.New<TEdit>(E, 'TypedEdit'))
    ;

    Assert.IsNotNull(E, 'E should be filled');
    Assert.AreEqual(TEdit, E.ClassType, 'The class comes from the variable''s type');
    Assert.AreEqual('TypedEdit', E.Name, 'Name');
    Assert.AreSame(FForm, E.Parent, 'Parent');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestControlBuilderNewChainsLikeCreate;
var
  ControlCreator: TControlCreator;
  B: TButton;
begin
  B := nil;
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .Add(TControlBuilder.New(B).WithCaption('OK').WithWidth(77)) // T inferred from B
    ;

    Assert.IsNotNull(B, 'B should be filled');
    Assert.AreEqual('OK', B.Caption, 'Caption');
    Assert.AreEqual(77, B.Width, 'Width');
  finally
    ControlCreator.Free;
  end;
end;

procedure TControlCreatorTest.TestGridWithPropHeightIsNotPlacedWithDefaultHeight;
var
  ControlCreator: TControlCreator;
  E: TEdit;
begin
  // WithProp('Height') doesn't fill the builder's typed Height: the default
  // must not be used to place it, or the cell is computed for 20 and the
  // edit is built 24 high, off-center.
  ControlCreator := TControlCreator.Create;
  try
    ControlCreator
      .SetOwnerAndParent(FForm, FForm)
      .SetTopLeft(12, 12)
      .SetDefaultHeight(20)
      .GridInit(1, 1)
        .GridSetCellWidthAndHeight(100, 28)
        .GridCellStrechHorizontal
        .Add(TControlBuilder.Create(TEdit, E).WithProp('Height', 24))
      .GridFinish;

    Assert.AreEqual(24, E.Height, 'Height: its WithProp height');
    Assert.AreEqual(12 + 2, E.Top, 'Top: centered in the cell');
  finally
    ControlCreator.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TControlCreatorTest);

end.
