program fpcunitproject1;

{$mode objfpc}{$H+}

uses
  Interfaces, Forms, GuiTestRunner, UControlCreatorTests, UControlBuilderTests,
  UObjectBuilderTests, UComponentBuilderTests, UComponentRegistryTest,
  UMenuCreatorTests, UComponentCreatorTests, UButtonBuilderTests,
  UVersionTests;

{$R *.res}

begin
  {$IF DECLARED(UseHeapTrace)}
  // heaptrc is on in the project options. In a GUI app it would show the
  // report in a dialog; write it to a file instead, and only when it leaks.
  GlobalSkipIfNoLeaks := True;
  SetHeapTraceOutput('heaptrc.log');
  {$ENDIF}
  Application.Initialize;
  Application.CreateForm(TGuiTestRunner, TestRunner);
  Application.Run;
end.

