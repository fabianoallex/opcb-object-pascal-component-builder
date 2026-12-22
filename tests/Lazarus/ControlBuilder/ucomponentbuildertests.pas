unit UComponentBuilderTests;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, OPCB, Dialogs, Menus;

type

  { TComponentBuilderHelper }

  TComponentBuilderHelper = class helper for TComponentBuilder
  public
    function WithOpenFileOptions(AValue: TOpenOptions): TComponentBuilder;
  end;

  { TComponentBuilderTests }

  TComponentBuilderTests = class(TTestCase)
  private
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestComponentBuilder;
    procedure TestComponentBuilderDescendent;
    procedure TestComponentBuilderWithName;
    procedure TestComponentBuilderWithProp;
    procedure TestComponentBuilderFluentWithCalls;
    procedure TestMenuItemBuilderCreateWithNameAndReference;
    procedure TestComponentBuilderNewFillsTypedReference;
    procedure TestMenuBuilderNewFillsTypedReference;
    procedure TestMenuItemBuilderNewFillsTypedReference;
  end;

implementation

{ TComponentBuilderHelper }

function TComponentBuilderHelper.WithOpenFileOptions(AValue: TOpenOptions
  ): TComponentBuilder;
begin
  Result := Self;
  WithPropSet('Options', Integer(AValue));
end;

procedure TComponentBuilderTests.TestComponentBuilder;
var
  Builder: TComponentBuilder;
  Obj: TComponent;
begin
  Obj := nil;
  Builder := TComponentBuilder.Create;
  try
    Obj := Builder.Build;
    AssertNotNull('Obj não deveria ser nil', Obj);
  finally
    Obj.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestComponentBuilderDescendent;
var
  Builder: TComponentBuilder;
  Obj: TOpenDialog;
begin
  Obj := nil;
  Builder := TComponentBuilder.Create(TOpenDialog);
  try
    Obj := Builder.Build as TOpenDialog;
    AssertNotNull('Obj não deveria ser nil', Obj);
    AssertEquals(
      'Obj deveria ser exatamente da classe TObjectDescendent',
      TOpenDialog, Obj.ClassType);
  finally
    Obj.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestComponentBuilderWithName;
var
  Builder: TComponentBuilder;
  Obj: TOpenDialog;
begin
  Obj := nil;
  Builder := TComponentBuilder.Create(TOpenDialog);
  Builder.WithName('MyOpenDialog');
  try
    Obj := Builder.Build as TOpenDialog;
    AssertNotNull('Obj não deveria ser nil', Obj);
    AssertEquals('Propriedade Name de Obj diferente da esperada', 'MyOpenDialog', Obj.Name);
  finally
    Obj.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestComponentBuilderWithProp;
var
  Builder: TComponentBuilder;
  Obj: TOpenDialog;
begin
  Obj := nil;
  Builder := TComponentBuilder.Create(TOpenDialog);
  Builder.WithProp('DefaultExt', '.exe'); // altera via rtti
  try
    Obj := Builder.Build as TOpenDialog;
    AssertNotNull('Obj não deveria ser nil', Obj);
    AssertEquals('Propriedade DefaultExt de Obj diferente da esperada', '.exe', Obj.DefaultExt);
  finally
    Obj.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestComponentBuilderFluentWithCalls;
var
  Builder: TComponentBuilder;
  Obj: TOpenDialog;
begin
  Obj := nil;
  Builder := TComponentBuilder.Create(TOpenDialog);
  Builder
    .WithName('MyOpenDialog')
    .WithProp('DefaultExt', '.exe')
      // definido no helper TComponentBuilderHelper declara aqui nos testes
    .WithOpenFileOptions([ofOverwritePrompt, ofHideReadOnly, ofShowHelp])
    .WithTag(55)
  ;
  try
    Obj := Builder.Build as TOpenDialog;
    AssertNotNull('Obj não deveria ser nil', Obj);
    AssertEquals('Propriedade Name de Obj diferente da esperada', 'MyOpenDialog', Obj.Name);
    AssertEquals('Propriedade Tag de Obj diferente da esperada', 55, Obj.Tag);
    AssertEquals('Propriedade DefaultExt de Obj diferente da esperada', '.exe', Obj.DefaultExt);
    AssertEquals(
      'Propriedade Options de Obj diferente da esperada',
      Integer([ofOverwritePrompt, ofHideReadOnly, ofShowHelp]),
      Integer(Obj.Options)
    );
  finally
    Obj.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestMenuItemBuilderCreateWithNameAndReference;
var
  Builder: TMenuItemBuilder;
  Item: TMenuItem;
begin
  Item := nil;
  // Regressão: este overload (AClass, AName, out Reference) chamava a si mesmo
  // em vez de "inherited Create", causando recursão infinita (stack overflow).
  Builder := TMenuItemBuilder.Create(TMenuItem, 'MyMenuItem', Item);
  try
    Builder.Build;
    AssertNotNull('Item (out Reference) deveria ter sido preenchido', Item);
    AssertEquals('Nome do item diferente do esperado', 'MyMenuItem', Item.Name);
  finally
    Item.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.SetUp;
begin

end;

procedure TComponentBuilderTests.TearDown;
begin

end;

procedure TComponentBuilderTests.TestComponentBuilderNewFillsTypedReference;
var
  Builder: TComponentBuilder;
  D: TOpenDialog;
begin
  D := nil;
  Builder := TComponentBuilder.specialize New<TOpenDialog>(D, 'Dlg');
  try
    Builder.Build;
    AssertNotNull('D should be filled', D);
    AssertEquals('The class comes from the variable''s type', TOpenDialog, D.ClassType);
    AssertEquals('Name', 'Dlg', D.Name);
  finally
    D.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestMenuBuilderNewFillsTypedReference;
var
  Builder: TMenuBuilder;
  M: TPopupMenu;
begin
  M := nil;
  Builder := TMenuBuilder.specialize New<TPopupMenu>(M, 'Popup');
  try
    Builder.Build;
    AssertNotNull('M should be filled', M);
    AssertEquals('The class comes from the variable''s type', TPopupMenu, M.ClassType);
    AssertEquals('Name', 'Popup', M.Name);
  finally
    M.Free;
    Builder.Free;
  end;
end;

procedure TComponentBuilderTests.TestMenuItemBuilderNewFillsTypedReference;
var
  Builder: TMenuItemBuilder;
  I: TMenuItem;
begin
  I := nil;
  Builder := TMenuItemBuilder.specialize New<TMenuItem>(I, 'Item');
  try
    Builder.Build;
    AssertNotNull('I should be filled', I);
    AssertEquals('The class comes from the variable''s type', TMenuItem, I.ClassType);
    AssertEquals('Name', 'Item', I.Name);
  finally
    I.Free;
    Builder.Free;
  end;
end;

initialization

  RegisterTest(TComponentBuilderTests);
end.

