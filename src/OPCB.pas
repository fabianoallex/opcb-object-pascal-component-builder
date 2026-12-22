unit OPCB;

{**************************************************************************
  This file is part of OPCB - Object Pascal Component Builder
  Copyright (c) 2025 Fabiano Arndt

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
**************************************************************************}

{$IFDEF FPC}
{$mode objfpc}{$H+}
{$LONGSTRINGS ON}{$MODESWITCH TYPEHELPERS}{$MODESWITCH ADVANCEDRECORDS}
{$ENDIF}

interface

uses
  {$IFDEF FPC}Controls, ExtCtrls, Menus,
  {$ELSE}
    {$IFDEF FRAMEWORK_FMX}
    FMX.Controls, FMX.StdCtrls, Fmx.Types, FMX.ExtCtrls, FMX.TabControl,
    FMX.Forms, FMX.Menus, System.Types,
    {$ELSE}
    Vcl.Controls, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Menus, Types,
    {$ENDIF}
  {$ENDIF}
  Classes, SysUtils, Generics.Collections, Generics.Defaults, RTTI,
  TypInfo, OPCB.Optionals;

const
  // Version of this OPCB release, for code that needs to check it. The same
  // number is in packages/opcb_pkg.lpk (a Lazarus test checks they match)
  // and in CHANGELOG.md.
  OPCB_VERSION = '0.3.0';
  OPCB_VERSION_MAJOR = 0;
  OPCB_VERSION_MINOR = 3;
  OPCB_VERSION_PATCH = 0;

type
  {$IFNDEF FPC}
    {$IFDEF FRAMEWORK_FMX}
    TWinControl = TControl;
    TMenu = TFmxObject;
    {$ENDIF}
  {$ENDIF}

  TProtectedControl = class(TControl);

  TObjectClass = class of TObject;
  TControlClass = class of TControl;
  TWinControlClass = class of TWinControl;
  TMenuClass = class of TMenu;
  TMenuItemClass = class of TMenuItem;

  {$IFDEF FPC}generic{$ENDIF} TSetupProcObj<TBuild> = procedure(AObj: TBuild) of object;
  {$IFDEF FPC}generic{$ENDIF} TSetupRefProc<TBuild> = {$IFNDEF FPC}reference to{$ENDIF} procedure(AObj: TBuild);

  TObjectSetupProcObj = {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TObject>;
  TObjectSetupRefProc = {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TObject>;
  TComponentSetupProcObj = {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TComponent>;
  TComponentSetupRefProc = {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TComponent>;
  TMenuSetupProcObj = {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TMenu>;
  TMenuSetupRefProc = {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TMenu>;
  TMenuItemSetupProcObj = {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TMenuItem>;
  TMenuItemSetupRefProc = {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TMenuItem>;
  TControlSetupProcObj = {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TControl>;
  TControlSetupRefProc = {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TControl>;

  { TPropertySetup }

  {$IFDEF FPC}generic{$ENDIF}
  TPropertySetup<T, TControlType> = class abstract
  protected
    FValue: T;
  public
    constructor Create(const AValue: T);
    procedure Apply(AControl: TControlType); virtual; abstract;
  end;

  { TPropValue }

  TPropertyValue = record
    PropName: string;
    Value: TValue;
    {$IFDEF FPC}generic{$ENDIF}
    class function Create<E>(const APropName: string; const AValue: E): TPropertyValue; static;
  end;

  TPropValueList = {$IFDEF FPC}specialize{$ENDIF} TList<TPropertyValue>;

  TEventValue = record
    EventName: string;
    Method: TMethod;
  end;

  TEventValueList = {$IFDEF FPC}specialize{$ENDIF} TList<TEventValue>;

  // ATENÇÃO - GUID compartilhado entre especializações: em Delphi/FPC, o
  // GUID de uma interface genérica é fixo no template e não varia por
  // especialização - IObjectBuilder<TButton> e IObjectBuilder<TPanel> (e
  // qualquer outro T) compartilham o MESMO GUID abaixo. Isso é uma
  // limitação da linguagem, não um bug corrigível aqui: não há como o
  // Object Pascal gerar um GUID distinto por instanciação genérica.
  // Na prática isso não afeta o uso normal da API (os parâmetros
  // IObjectBuilder<T>/IControlBuilder<T> etc. são resolvidos em tempo de
  // compilação pelo próprio genérico), mas significa que `Supports`/`as`
  // usados explicitamente contra um desses tipos podem "aceitar" um
  // objeto de uma especialização diferente da esperada - não use
  // Supports/as para distinguir entre especializações diferentes destas
  // interfaces. O mesmo vale para IComponentBuilder<T>, IMenuBuilder<T> e
  // IMenuItemBuilder<T> logo abaixo, que nem declaram GUID próprio.
  {$IFDEF FPC}generic{$ENDIF}
  IObjectBuilder<TBuild> = interface
    ['{1FD2411F-05F7-4132-A10D-C06A2CA95781}']
    function Build: TBuild;
    procedure AssignReference(out Reference);
    procedure DiscardReferences;
    function GetObjectClass: TObjectClass;
    // Exposto na interface (não só na classe TObjectBuilderBase) para que
    // código que só enxerga o builder via IObjectBuilder<T>/IControlBuilder
    // <T> - como TControlCreator.CreateControl<TBuild> - consiga descobrir
    // a classe concreta que será instanciada ANTES de chamar .Build, sem
    // precisar de um cast pro tipo genérico da classe base. Usado por
    // TControlCreator.SetDefaultProp para casar defaults por classe.
    property ObjectClass: TObjectClass read GetObjectClass;
    // As duas a seguir também existem só pra dar a TControlCreator.
    // SetDefaultProp acesso à mesma engrenagem de WithProp (FProperties)
    // sem expor WithProp em si na interface - WithProp devolve TSelf, que
    // não faz sentido numa interface genérica compartilhada por builders
    // de classes concretas diferentes.
    function HasPendingProp(const APropName: string): Boolean;
    procedure AddPendingProp(const AProp: TPropertyValue);
  end;

  { TObjectBuilderBase }

  // ATENÇÃO - posse de memória: esta classe (e todos os *Builder que dela
  // descendem: TObjectBuilder, TComponentBuilder, TControlBuilder,
  // TMenuBuilder, TMenuItemBuilder etc.) implementa IObjectBuilder<T> (e
  // especializações como IControlBuilder<T>) - o tipo de parâmetro recebido
  // por TControlCreator.Add/SubLevel/SiblingSubLevel e equivalentes em
  // TComponentCreator/TMenuCreator - mas _AddRef/_Release são sobrescritos
  // abaixo para NÃO fazer contagem de referência de verdade. Ou seja: o
  // ciclo de vida do builder NÃO é automático, é posse explícita do
  // Creator que o recebe.
  //
  // Contrato: ao passar um builder para Add/SubLevel/SiblingSubLevel/
  // AddMenu/AddMenuItem, o Creator assume a posse e libera (Free) o
  // builder internamente assim que termina de usá-lo (logo após Build).
  // Depois dessa chamada o builder está destruído - não o reutilize, não
  // guarde a referência, não chame .Free nele. O padrão idiomático
  // continua sendo criar o builder inline no próprio parâmetro:
  //   Creator.Add(TControlBuilder.Create(TButton).WithCaption('OK'));
  // Antes desta classe desabilitar o refcounting, esse mesmo código já
  // funcionava (e continua funcionando) - a diferença é que agora a
  // liberação é determinística (feita explicitamente pelo Creator) em vez
  // de depender do refcount da interface cair a zero ao sair de escopo,
  // o que destruía o builder de forma silenciosa e surpreendente sempre
  // que ele estivesse guardado numa variável em vez de criado inline.
  {$IFDEF FPC}generic{$ENDIF}
  TObjectBuilderBase<TBuild: {$IFDEF FPC}TObject{$ELSE}class{$ENDIF}; TSelf: class> =
    class abstract(TInterfacedObject, {$IFDEF FPC}specialize{$ENDIF} IObjectBuilder<TBuild>)
  type
    TSetupProcObjBuild = {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TBuild>;
    TSetupRefProcBuild = {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TBuild>;
    TSetupProcObjList = {$IFDEF FPC}specialize{$ENDIF} TList<TSetupProcObjBuild>;
    TSetupRefProcList = {$IFDEF FPC}specialize{$ENDIF} TList<TSetupRefProcBuild>;
    TPointerList = {$IFDEF FPC}specialize{$ENDIF} TList<Pointer>;
  protected
    FObjectClass: TObjectClass;
    FTargetFields: TPointerList;
    FSetupProcList: TSetupProcObjList;
    FSetupRefProcList: TSetupRefProcList;
    FProperties: TPropValueList;
    FEvents: TEventValueList;
    // Desabilita a contagem de referência herdada de TInterfacedObject -
    // ver comentário de posse de memória acima da declaração da classe.
    {$IFDEF FPC}
    function _AddRef: Longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    function _Release: Longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    {$ELSE}
    function _AddRef: Integer; stdcall;
    function _Release: Integer; stdcall;
    {$ENDIF}
    function CreateObject: TBuild; virtual; abstract;
    procedure ConfigureObject(AObject: TBuild); virtual;
    procedure ApplyPropPath(Instance: TObject; AProp: TPropertyValue);
    procedure ApplyPendingProps(Instance: TObject);
    procedure ApplyPendingEvents(Instance: TObject);
    procedure SetupProc(AProcObj: {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TBuild>); overload;
    procedure SetupProc(ARefProc: {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TBuild>); overload;
  public
    constructor Create; overload;
    constructor Create(AClass: TObjectClass); overload;
    constructor Create(AClass: TObjectClass; out Reference); overload;
    destructor Destroy; override;
    procedure AssignReference(out Reference);
    procedure ResetReferences;
    procedure DiscardReferences;
    function Assign(out Reference): TSelf; overload;
    function WithProp(const APropName: string; const AValue: TValue): TSelf; overload;
    function WithProp(const APropValue: TPropertyValue): TSelf; overload;
    function WithPropObj(const APropName: string; AObj: TObject): TSelf; overload;  // for lazarus
    function WithPropSet(const APropName: string; const AValue: Integer): TSelf;
    function WithEvent(const AEventName: string; const AMethod: TMethod): TSelf; overload;
    function WithEvent(const AEventName: string; const AInstance: TObject;
      const AMethod: Pointer): TSelf; overload;
    function Setup(AProc: TSetupProcObjBuild): TSelf; overload;
    function Setup(AProc: TSetupRefProcBuild): TSelf; overload;
    function Build: TBuild;
    function GetObjectClass: TObjectClass;
    function HasPendingProp(const APropName: string): Boolean;
    procedure AddPendingProp(const AProp: TPropertyValue);
    property ObjectClass: TObjectClass read FObjectClass;
  end;

  { TComponentBuilder }

  TObjectBuilder = class;
  TObjectBuilder = class({$IFDEF FPC}specialize{$ENDIF} TObjectBuilderBase<TObject, TObjectBuilder>)
  protected
    function CreateObject: TObject; override;
  public
    constructor Create; overload;
    constructor Create(out Reference); overload;
    constructor Create(AClass: TObjectClass); overload;
    constructor Create(AClass: TObjectClass; out Reference); overload;
  end;

  { IComponentBuilder }

  {$IFDEF FPC}generic{$ENDIF}
  IComponentBuilder<TBuild> = interface({$IFDEF FPC}specialize{$ENDIF} IObjectBuilder<TBuild>)
    function GetName: string;
    function GetOwner: TComponent;
    function GetTag: NativeInt;
    procedure SetName(AValue: string);
    procedure SetOwner(AValue: TComponent);
    procedure SetTag(AValue: NativeInt);
    property Name: string read GetName write SetName;
    property Tag: NativeInt read GetTag write SetTag;
    property Owner: TComponent read GetOwner write SetOwner;
  end;

  { TComponentBuilderBase }

  {$IFDEF FPC}generic{$ENDIF}
  TComponentBuilderBase<TBuild: TComponent; TSelf: class> = class abstract (
    {$IFDEF FPC}specialize{$ENDIF} TObjectBuilderBase<TBuild, TSelf>,
    {$IFDEF FPC}specialize{$ENDIF} IComponentBuilder<TBuild>
  )
  private
  protected
    FName: string;
    FTag: NativeInt;
    FOwner: TComponent;
    procedure ConfigureObject(AObject: TBuild); override;
  public
    constructor Create(AClass: TComponentClass; const AName: string=''); overload;
    constructor Create(AClass: TComponentClass; const AName: string; out Reference); overload;
    constructor Create(AClass: TComponentClass; out Reference); overload;
    function GetName: string;
    function GetOwner: TComponent;
    function GetTag: NativeInt;
    procedure SetName(AValue: string);
    procedure SetOwner(AValue: TComponent);
    procedure SetTag(AValue: NativeInt);
    // WithOwner/WithName/WithTag (e, na classe descendente
    // TControlBuilderBase, WithParent/WithOwnerAndParent) NÃO seguem a
    // depreciação With*->Set* aplicada nos Creators (TComponentCreator,
    // TMenuCreator, TControlCreator). Não é um esquecimento: os nomes
    // SetOwner/SetName/SetTag/SetParent já estão ocupados logo acima
    // pelos setters não-fluentes (procedure, sem TSelf) que implementam
    // as properties Owner/Name/Tag/Parent das interfaces IComponentBuilder
    // <T>/IControlBuilder<T> - uma versão fluente "function SetOwner(...):
    // TSelf" colidiria de verdade com "procedure SetOwner(AValue: ...)"
    // (mesma assinatura de parâmetro, só o retorno muda, o que o Object
    // Pascal não aceita como overload). Portanto os Builders continuam
    // com o prefixo With* propositalmente.
    function WithOwner(AOwner: TComponent): TSelf;
    function WithName(AName: string): TSelf;
    function WithTag(ATag: NativeInt): TSelf;
    property Name: string read FName write FName;
    property Tag: NativeInt read FTag write FTag;
    property Owner: TComponent read FOwner write FOwner;
  end;

  { TComponentBuilder }

  TComponentBuilder = class;
  TComponentBuilder = class({$IFDEF FPC}specialize{$ENDIF} TComponentBuilderBase<TComponent, TComponentBuilder>)
  protected
    function CreateObject: TComponent; override;
  public
    constructor Create; overload;
    constructor Create(AClass: TComponentClass; const AName: string=''); overload;
    constructor Create(AClass: TComponentClass; const AName: string; out Reference); overload;
    constructor Create(AClass: TComponentClass; out Reference); overload;
    // Typed alternative to Create(AClass, out Reference), like
    // TControlBuilder.New<T>.
    {$IFDEF FPC}generic{$ENDIF} class function New<T: TComponent>(out ARef: T; const AName: string = ''): TComponentBuilder; static;
  end;

  {$IFDEF FPC}generic{$ENDIF}
  IMenuBuilder<TBuild> = interface({$IFDEF FPC}specialize{$ENDIF} IComponentBuilder<TBuild>)
  end;

  { TMenuBuilderBase }

  {$IFDEF FPC}generic{$ENDIF}
  TMenuBuilderBase<TBuild: TMenu; TSelf: class> =
    class abstract (
       {$IFDEF FPC}specialize{$ENDIF}
       TComponentBuilderBase<TBuild, TSelf>,
       {$IFDEF FPC}specialize{$ENDIF} IMenuBuilder<TBuild>
     )
  end;

  { TMenuBuilder }

  TMenuBuilder = class;
  TMenuBuilder = class({$IFDEF FPC}specialize{$ENDIF} TMenuBuilderBase<TMenu, TMenuBuilder>)
  protected
    function CreateObject: TMenu; override;
  public
    constructor Create; overload;
    constructor Create(AClass: TMenuClass; const AName: string=''); overload;
    constructor Create(AClass: TMenuClass; const AName: string; out Reference); overload;
    constructor Create(AClass: TMenuClass; out Reference); overload;
    // Typed alternative to Create(AClass, out Reference), like
    // TControlBuilder.New<T>.
    {$IFDEF FPC}generic{$ENDIF} class function New<T: TMenu>(out ARef: T; const AName: string = ''): TMenuBuilder; static;
  end;

  { IMenuItemBuilder }

  {$IFDEF FPC}generic{$ENDIF}
  IMenuItemBuilder<TBuild> = interface({$IFDEF FPC}specialize{$ENDIF} IObjectBuilder<TBuild>)
    function GetCaption: TOptionalString;
    function GetImageIndex: TOptionalInteger;
    function GetOnClick: TNotifyEvent;
    procedure SetCaption(AValue: TOptionalString);
    procedure SetImageIndex(AValue: TOptionalInteger);
    procedure SetOnClick(AValue: TNotifyEvent);
    property Caption: TOptionalString read GetCaption write SetCaption;
    property ImageIndex: TOptionalInteger read GetImageIndex write SetImageIndex;
    property OnClick: TNotifyEvent read GetOnClick write SetOnClick;
  end;

  { TMenuItemBuilderBase }

  {$IFDEF FPC}generic{$ENDIF}
  TMenuItemBuilderBase<TBuild: TMenuItem; TSelf: class> = class abstract (
    {$IFDEF FPC}specialize{$ENDIF}
    TComponentBuilderBase<TBuild, TSelf>,
    {$IFDEF FPC}specialize{$ENDIF} IMenuItemBuilder<TBuild>
  )
  protected
    FOnClick: TNotifyEvent;
    FCaption: TOptionalString;
    FImageIndex: TOptionalInteger;
    procedure ConfigureObject(AObject: TBuild); override;
  public
    constructor Create; overload;
    function WithCaption(ACaption: string): TSelf;
    function WithImageIndex(AImageIndex: Integer): TSelf;
    function WithOnClick(AOnClick: TNotifyEvent): TSelf;
    function GetCaption: TOptionalString;
    function GetImageIndex: TOptionalInteger;
    function GetOnClick: TNotifyEvent;
    procedure SetCaption(AValue: TOptionalString);
    procedure SetImageIndex(AValue: TOptionalInteger);
    procedure SetOnClick(AValue: TNotifyEvent);
    property Caption: TOptionalString read GetCaption write SetCaption;
    property ImageIndex: TOptionalInteger read GetImageIndex write SetImageIndex;
    property OnClick: TNotifyEvent read GetOnClick write SetOnClick;
  end;

  { TMenuItemBuilder }

  TMenuItemBuilder = class;
  TMenuItemBuilder = class({$IFDEF FPC}specialize{$ENDIF} TMenuItemBuilderBase<TMenuItem, TMenuItemBuilder>)
  protected
    function CreateObject: TMenuItem; override;
  public
    constructor Create; overload;
    constructor Create(AClass: TMenuItemClass; const AName: string=''); overload;
    constructor Create(AClass: TMenuItemClass; const AName: string; out Reference); overload;
    constructor Create(AClass: TMenuItemClass; out Reference); overload;
    // Typed alternative to Create(AClass, out Reference), like
    // TControlBuilder.New<T>.
    {$IFDEF FPC}generic{$ENDIF} class function New<T: TMenuItem>(out ARef: T; const AName: string = ''): TMenuItemBuilder; static;
  end;

  { IControlBuilder }

  {$IFDEF FPC}generic{$ENDIF}
  IControlBuilder<TBuild> = interface({$IFDEF FPC}specialize{$ENDIF} IComponentBuilder<TBuild>)
    ['{96747920-C27C-4846-BE48-76D1763D45B3}']
    function GetAlign: TOptionalAlign;
    function GetCaption: TOptionalString;
    function GetHeight: TOptionalSingle;
    function GetLeft: TOptionalSingle;
    function GetOnClick: TNotifyEvent;
    function GetParent: TWinControl;
    function GetText: TOptionalString;
    function GetTop: TOptionalSingle;
    function GetWidth: TOptionalSingle;
    procedure SetAlign(AValue: TOptionalAlign);
    procedure SetCaption(AValue: TOptionalString);
    procedure SetHeight(AValue: TOptionalSingle);
    procedure SetLeft(AValue: TOptionalSingle);
    procedure SetOnClick(AValue: TNotifyEvent);
    procedure SetParent(AValue: TWinControl);
    procedure SetText(AValue: TOptionalString);
    procedure SetTop(AValue: TOptionalSingle);
    procedure SetWidth(AValue: TOptionalSingle);
    property Caption: TOptionalString read GetCaption write SetCaption;
    property Text: TOptionalString read GetText write SetText;
    property Align: TOptionalAlign read GetAlign write SetAlign;
    property Width: TOptionalSingle read GetWidth write SetWidth;
    property Height: TOptionalSingle read GetHeight write SetHeight;
    property Top: TOptionalSingle read GetTop write SetTop;
    property Left: TOptionalSingle read GetLeft write SetLeft;
    property OnClick: TNotifyEvent read GetOnClick write SetOnClick;
    property Parent: TWinControl read GetParent write SetParent;
    // Única checagem "essa propriedade já foi setada, por qualquer via?"
    // usada por TControlCreator.SetDefaultProp - cobre tanto os campos
    // dedicados acima (Caption/Text/Align/Width/Height/Top/Left, via
    // HasValue) quanto qualquer outra propriedade setada via WithProp (via
    // HasPendingProp, herdado de IObjectBuilder<T>). Implementada aqui (em
    // TControlBuilderBase, não em TControlCreator) de propósito: quem
    // adicionar um novo campo dedicado no futuro (ex.: um WithVisible)
    // mexe nessa mesma classe, então é o lugar natural pra lembrar de
    // atualizar essa checagem também - ao contrário de uma lista de nomes
    // hardcoded do lado de fora, que é fácil esquecer de manter em dia.
    function IsPropSet(const APropName: string): Boolean;
  end;

  { TControlBuilderBase }

  {$IFDEF FPC}generic{$ENDIF}
  TControlBuilderBase<TBuild: TControl; TSelf: class> =
    class abstract (
      {$IFDEF FPC}specialize{$ENDIF}
      TComponentBuilderBase<TBuild, TSelf>,
      {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>
    )
  protected
    FParent: TWinControl;
    FCaption: TOptionalString;
    FText: TOptionalString;
    FAlign: TOptionalAlign;
    FWidth: TOptionalSingle;
    FHeight: TOptionalSingle;
    FTop: TOptionalSingle;
    FLeft: TOptionalSingle;
    FOnClick: TNotifyEvent;
    procedure ConfigureObject(AObject: TBuild); override;
  public
    constructor Create; overload;
    function GetParent: TWinControl;
    procedure SetParent(AValue: TWinControl);
    function GetAlign: TOptionalAlign;
    function GetCaption: TOptionalString;
    function GetHeight: TOptionalSingle;
    function GetLeft: TOptionalSingle;
    function GetOnClick: TNotifyEvent;
    function GetText: TOptionalString;
    function GetTop: TOptionalSingle;
    function GetWidth: TOptionalSingle;
    procedure SetAlign(AValue: TOptionalAlign);
    procedure SetCaption(AValue: TOptionalString);
    procedure SetHeight(AValue: TOptionalSingle);
    procedure SetLeft(AValue: TOptionalSingle);
    procedure SetOnClick(AValue: TNotifyEvent);
    procedure SetText(AValue: TOptionalString);
    procedure SetTop(AValue: TOptionalSingle);
    procedure SetWidth(AValue: TOptionalSingle);
    function WithAlign(AAlign: {$IFDEF FRAMEWORK_FMX}TAlignLayout{$ELSE}TAlign{$ENDIF}): TSelf;
    function WithName(AName: string): TSelf;
    function WithTag(ATag: NativeInt): TSelf;
    function WithWidth(AWidth: Single): TSelf;
    function WithHeight(AHeight: Single): TSelf;
    function WithWidthAndHeight(AWidth: Single; AHeight: Single): TSelf;
    function WithTop(ATop: Single): TSelf;
    function WithLeft(ALeft: Single): TSelf;
    function WithCaption(ACaption: string): TSelf;
    function WithText(AText: string): TSelf;
    function WithOnClick(AOnClick: TNotifyEvent): TSelf;
    function WithParent(AParent: TWinControl): TSelf;
    function IsPropSet(const APropName: string): Boolean;
    // Naming rule (0.9 on): a builder configures the object it builds with
    // With*; a creator configures its own state with Set*. So the fluent
    // name here is WithOwnerAndParent, like every other builder method.
    // SetOwnerAndParent only existed on the builder between 0.1 and 0.8, to
    // mirror TControlCreator.SetOwnerAndParent; it goes in 1.0.
    function WithOwnerAndParent(AOwner: TComponent; AParent: TWinControl): TSelf;
    function SetOwnerAndParent(AOwner: TComponent; AParent: TWinControl): TSelf; deprecated 'Use WithOwnerAndParent instead (builders use With*, creators Set*)';
    property Parent: TWinControl read GetParent write SetParent;
    property Caption: TOptionalString read FCaption write FCaption;
    property Text: TOptionalString read FText write FText;
    property Align: TOptionalAlign read FAlign write FAlign;
    property Width: TOptionalSingle read FWidth write FWidth;
    property Height: TOptionalSingle read FHeight write FHeight;
    property Top: TOptionalSingle read FTop write FTop;
    property Left: TOptionalSingle read FLeft write FLeft;
    property OnClick: TNotifyEvent read FOnClick write FOnClick;
  end;

  TControlBuilder = class;
  TControlBuilder = class({$IFDEF FPC}specialize{$ENDIF} TControlBuilderBase<TControl, TControlBuilder>)
  protected
    function CreateObject: TControl; override;
  public
    constructor Create; overload;
    constructor Create(AClass: TControlClass; const AName: string=''); overload;
    constructor Create(AClass: TControlClass; const AName: string; out Reference); overload;
    constructor Create(AClass: TControlClass; out Reference); overload;
    // Typed alternative to Create(AClass, out Reference): the class comes
    // from ARef's type, so a TEdit variable can't be filled with a TButton
    // (Create(TButton, AnEdit) compiles and fails at run time). On FPC:
    // TControlBuilder.specialize New<TEdit>(AnEdit).
    {$IFDEF FPC}generic{$ENDIF} class function New<T: TControl>(out ARef: T; const AName: string = ''): TControlBuilder; static;
  end;

  TComponentRegistry = class;

  IRegistryContextHandle = interface
    ['{6EEC3518-D8A0-4E8E-A92A-D5D34E5838C3}']
    function GetRegistry: TComponentRegistry;
    property Registry: TComponentRegistry read GetRegistry;
    procedure ReleaseContext;
  end;

  { TRegistryContextHandle }

  TRegistryContextHandle = class(TInterfacedObject, IRegistryContextHandle)
  private
    FIsReleased: Boolean;
    FContextKey: string;
    FRegistry: TComponentRegistry;
    class var FAutoCounter: Integer;
    class function GenerateAutoKey: string; static;
  public
    constructor Create(const AContextKey: string); overload;
    constructor Create; overload;
    destructor Destroy; override;
    function GetRegistry: TComponentRegistry;
    procedure ReleaseContext;
    property Registry: TComponentRegistry read GetRegistry;
  end;

  TComponentRegistryEntry = record
    Registry: TComponentRegistry;
    RefCount: Integer;
  end;

  TStrComponentRegistryEntryDictionary = {$IFDEF FPC}specialize{$ENDIF} TDictionary<string, TComponentRegistryEntry>;
  TStrComponentDictionary = {$IFDEF FPC}specialize{$ENDIF} TDictionary<string, TComponent>;
  TStrControlDictionary = {$IFDEF FPC}specialize{$ENDIF} TDictionary<string, TControl>;
  TComponentStrDictionary = {$IFDEF FPC}specialize{$ENDIF} TDictionary<TComponent, string>;
  TControlList = {$IFDEF FPC}specialize{$ENDIF} TList<TControl>;
  TComponentList = {$IFDEF FPC}specialize{$ENDIF} TList<TComponent>;
  TControlGroupMap = {$IFDEF FPC}specialize{$ENDIF} TDictionary<string, TControlList>;

  TRegistryNotifier = class(TComponent)
  private
    FOwnerRegistry: TComponentRegistry;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponentRegistry);
  end;

  TRegistryLifetime = (rlTransient, rlPersistent);  // rlTimeout (future)

  TComponentRegistry = class
  private
  protected
    class var FInstances: TStrComponentRegistryEntryDictionary;
    class function GetContextComponents(const AContext, AName: string): TComponent; static;
    class function ForContext(const AKey: string): TComponentRegistry; static;
    class procedure ReleaseContext(const AKey: string); static;
    class procedure Finalize; static;
  public
    class function GetContextHandle(AKey: string): IRegistryContextHandle;
    class procedure ClearAll; static;
    {$IFDEF FPC}generic{$ENDIF}
    class function GetControlFromContext<T: TControl>(const AContextKey: string; const AControlName: string): T; overload;
    class function GetControlFromContext(const AContextKey: string; const AControlName: string): TControl; overload;
    {$IFDEF FPC}generic{$ENDIF}
    class function GetComponentFromContext<T: TComponent>(const AContextKey: string; const AComponentlName: string): T; overload;
    class function GetComponentFromContext(const AContextKey: string; const AComponentlName: string): TComponent; overload;
    class property ContextComponents[const AContext, AName: string]: TComponent read GetContextComponents;
  private
    FNotifier: TRegistryNotifier;
    FComponents: TComponentList;
    FControls: TControlList;
    FNamedComponents: TStrComponentDictionary;
    FNamedControls: TStrControlDictionary;
    // Índice reverso (componente -> nome sob o qual foi registrado) para
    // permitir remoção O(1) em UnregisterComponentForNotification sem
    // depender de AComp.Name (que pode ter mudado desde o registro).
    FRegisteredNames: TComponentStrDictionary;
    FRegistryLifetime: TRegistryLifetime;
    constructor CreatePrivate;
    function GetItem(ACompName: string): TComponent;
    procedure SetRegistryLifetime(const Value: TRegistryLifetime);
    procedure CheckRelease;
    function UniqueName(const ABaseName: string): string;
    function GetContextKey: string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Add(AControl: TControl; const AName: string = '');
    procedure AddComponent(AComponent: TComponent; const AName: string = '');
    {$IFDEF FPC}generic{$ENDIF}
    function GetComponent<T: TComponent>(const AName: string): T; overload;
    function GetComponent(const AName: string): TComponent; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function TryGetComponent<T: TComponent>(const AName: string; out AComponent: T): Boolean; overload;
    function TryGetComponent(const AName: string; out AComponent: TComponent): Boolean; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function GetControl<T: TControl>(const AName: string): T; overload;
    function GetControl(const AName: string): TControl; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function TryGetControl<T: TControl>(const AName: string; out AControl: T): Boolean; overload;
    function TryGetControl(const AName: string; out AControl: TControl): Boolean; overload;
    procedure RegisterComponentForNotification(AComp: TComponent);
    procedure UnregisterComponentForNotification(AComp: TComponent);
    property Components: TComponentList read FComponents;
    property Controls: TControlList read FControls;
    property NamedComponents: TStrComponentDictionary read FNamedComponents;
    property Items[ACompName: string]: TComponent read GetItem; default;
    property RegistryLifetime: TRegistryLifetime read FRegistryLifetime write SetRegistryLifetime;
    property ContextKey: string read GetContextKey;
  end;

  TControlGroupBounds = record
    Left: Single;
    Top: Single;
    Right: Single;
    Bottom: Single;
    procedure Include(Control: TControl); overload;
    procedure Reset;
    function Width: Single;
    function Height: Single;
  end;

  TControlCreatorDirection = (cpdHorizontal, cpdVertical);

  { TControlCreatorSiblingSubLevelOptions }

  // Agrupa os parâmetros opcionais de SiblingSubLevel/SiblingSubLevelWithBreak
  // (Direction/GroupName/Break) num único valor encadeável. Object Pascal
  // não tem parâmetros nomeados nem permite pular um opcional no meio da
  // lista, então cada combinação usada na prática vinha exigindo um overload
  // posicional próprio (Direction sozinho, Break sozinho, Direction+Break,
  // etc.) - daí a explosão de ~12 assinaturas de SiblingSubLevel. Os
  // overloads posicionais antigos continuam existindo (nada foi removido);
  // este é só mais um jeito de chamar, e o único que não precisa crescer
  // combinatorialmente se um novo parâmetro opcional for adicionado no
  // futuro.
  TControlCreatorSiblingSubLevelOptions = record
    Direction: TControlCreatorDirection;
    HasDirection: Boolean;
    GroupName: string;
    Break: Boolean;
    class function Create: TControlCreatorSiblingSubLevelOptions; static;
    function WithDirection(ADirection: TControlCreatorDirection): TControlCreatorSiblingSubLevelOptions;
    function WithGroup(const AGroupName: string): TControlCreatorSiblingSubLevelOptions;
    function WithBreak(ABreak: Boolean = True): TControlCreatorSiblingSubLevelOptions;
  end;

  TRelativePosition = (rpRight, rpBelow);
  TGridFillDirection = (gfdRowFirst, gfdColFirst);
  TGridCellStatus = (csEmpty, csOccupied);

  { TGridCellCoord }

  TGridCellCoord = record
    Row: Integer;
    Col: Integer;
    class function Create(ARow, ACol: Integer): TGridCellCoord; static;
  end;

  TCellCordStatusDictionary
    = {$IFDEF FPC}specialize{$ENDIF} TDictionary<TGridCellCoord, TGridCellStatus>;

  TGridAutoExpand = set of (gaeRows, gaeCols);
  TCellStrech = set of (csVertical, csHorizontal);
  TCellPosition = (cpCenter, cpTop, cpRight, cpBottom, cpLeft,
    cpTopRight, cpTopLeft, cpBottomRight, cpBottomLeft);

  TIntSingleDictionary = {$IFDEF FPC}specialize{$ENDIF} TDictionary<Integer, Single>;

  { TGridMode }

  TGridMode = class
  private
    FActive: Boolean;
    FAutoExpand: TGridAutoExpand;
    FCellHeight: Single;
    FCellWidth: Single;
    FColSpan: Integer;
    FRows: Integer;
    FCols: Integer;
    FOriginLeft: Single;
    FOriginTop: Single;
    FCurrentCol: Integer;
    FCurrentRow: Integer;
    FColWidths: TIntSingleDictionary;
    FRowHeights: TIntSingleDictionary;
    FColOffsets: TIntSingleDictionary;
    FRowOffsets: TIntSingleDictionary;
    FOccupation: TCellCordStatusDictionary;
    FRowSpan: Integer;
    FDirection: TGridFillDirection;
    FCellStrech: TCellStrech;
    FCellPosition: TCellPosition;
    function GetNextCol: Integer;
    function GetNextRow: Integer;
    procedure SetCellHeight(AValue: Single);
    procedure SetCellPosition(AValue: TCellPosition);
    procedure SetCellStrech(AValue: TCellStrech);
    procedure SetCellWidth(AValue: Single);
    procedure SetColSpan(AValue: Integer);
    procedure SetDirection(AValue: TGridFillDirection);
    procedure SetRowSpan(AValue: Integer);
    function GetColSpanForFill: Integer;
    function GetRowSpanForFill: Integer;
    procedure ExpandIfNeeded(ARow, ACol: Integer);
    procedure ExpandForSpan(ARow, ACol, ARowSpan, AColSpan: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetColWidth(ACol: Integer; AWidth: Single);
    procedure SetRowHeight(ARow: Integer; AHeight: Single);
    procedure SetColOffset(ACol: Integer; AOffset: Single);
    procedure SetRowOffset(ARow: Integer; AOffset: Single);
    function GetColWidth(ACol: Integer): Single;
    function GetRowHeight(ARow: Integer): Single;
    function GetColOffset(ACol: Integer): Single;
    function GetRowOffset(ARow: Integer): Single;
    procedure Activate(ARows, ACols: Integer; AOriginLeft, AOriginTop: Single);
    procedure Inactivate;
    function PeekNext(out NextRow, NextCol: Integer): Boolean;
    function Next: Boolean;
    function Step(out ARowSpan, AColSpan: Integer; out ARow, ACol: Integer; AMark: Boolean = True): Boolean;
    procedure ResetOccupation;
    procedure MarkOccupied(ARow, ACol, ARowSpan, AColSpan: Integer);
    function IsCellFree(ARow, ACol: Integer): Boolean;
    function IsSpanFree(ARow, ACol, ARowSpan, AColSpan: Integer): Boolean;
    function AdjustRectForCellLayout(
      const CellRect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
        AControlWidth, AControlHeight: Single
      ): {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
    function CalcCellRectAbsolute(
      ARow, ACol, ARowSpan, AColSpan: Integer;
      AHorizontalSpace, AVerticalSpace: Single;
      out R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF}
    ): Boolean;
    procedure ResetSpans;
    // The area covered by the occupied cells, False if none is occupied.
    function CalcOccupiedRect(AHorizontalSpace, AVerticalSpace: Single;
      out R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF}): Boolean;
    property Active: Boolean read FActive;
    property Rows: Integer read FRows;
    property Cols: Integer read FCols;
    property CellWidth: Single read FCellWidth write SetCellWidth;
    property CellHeight: Single read FCellHeight write SetCellHeight;
    property RowSpan: Integer write SetRowSpan;
    property ColSpan: Integer write SetColSpan;
    property CurrentRow: Integer read FCurrentRow;
    property CurrentCol: Integer read FCurrentCol;
    property NextRow: Integer read GetNextRow;
    property NextCol: Integer read GetNextCol;
    property Direction: TGridFillDirection read FDirection write SetDirection;
    property AutoExpand: TGridAutoExpand read FAutoExpand write FAutoExpand;
    property CellStrech: TCellStrech read FCellStrech write SetCellStrech;
    property CellPosition: TCellPosition read FCellPosition write SetCellPosition;
  end;

  // Um default de propriedade registrado via TControlCreator.SetDefaultProp,
  // pareado com a classe-alvo que ele deve casar (por herança, via
  // InheritsFrom - um default para TControl casa com qualquer descendente).
  TControlCreatorDefaultProp = record
    TargetClass: TClass;
    Prop: TPropertyValue;
  end;

  TControlCreatorDefaultPropList = {$IFDEF FPC}specialize{$ENDIF} TList<TControlCreatorDefaultProp>;

  { TControlCreatorLevel }

  TControlCreatorLevel = class
  private
    class var FGroupCounter: Integer;
  public
    Parent: TWinControl;
    GroupName: string;
    Direction: TControlCreatorDirection;
    InitialTop: Single;
    InitialLeft: Single;
    CurrentTop: Single;
    CurrentLeft: Single;
    MaxControlHeight: Single;
    MaxControlWidth: Single;
    VerticalSpace: Single;
    HorizontalSpace: Single;
    ControlHeight: TOptionalSingle;
    ControlWidth: TOptionalSingle;
    GridMode: TGridMode;
    // Defaults de propriedade por classe (TControlCreator.SetDefaultProp).
    // Diferente de ControlHeight/ControlWidth (que o Clone reseta
    // deliberadamente a cada SubLevel), esta lista É herdada pelos levels
    // filhos - um tema definido no nível raiz deve continuar valendo dentro
    // de um GroupBox aninhado, por exemplo, a menos que o filho registre
    // seu próprio default para a mesma classe/propriedade.
    DefaultProps: TControlCreatorDefaultPropList;
    constructor Create;
    destructor Destroy; override;
    function Clone: TControlCreatorLevel;
  end;

  TControlCreatorLevelStack = {$IFDEF FPC}specialize{$ENDIF} TObjectList<TControlCreatorLevel>;

  TMenuCreatorLevel = class
  public
    {$IFDEF FRAMEWORK_FMX}
    Parent: TFmxObject;
    {$ELSE}
    Parent: TMenuItem;
    {$ENDIF}
  end;

  TMenuCreatorLevelStack = {$IFDEF FPC}specialize{$ENDIF} TObjectList<TMenuCreatorLevel>;
  TComponentCreator = class;
  TComponentCreatorObjProc = procedure(const ABuilder: TComponentCreator) of object;
  TComponentCreatorProc = procedure(const ABuilder: TComponentCreator);

  TComponentCreator = class
  private
    FOwner: TComponent;
    FRegistryContextHandle: IRegistryContextHandle;
    function GetComponentRegistry: TComponentRegistry;
    function GetComponents: TComponentList;
    function GetItem(const AName: string): TComponent;
  public
    constructor Create(ARegistryContextKey: string=''); overload;
    constructor Create(ARegistryContextHandle: IRegistryContextHandle); overload;
    destructor Destroy; override;
    function External(const AProc: TComponentCreatorObjProc): TComponentCreator; overload;
    function External(const AProc: TComponentCreatorProc): TComponentCreator; overload;
    {$IFDEF FPC}generic{$ENDIF} function GetComponent<T: TComponent>(const AName: string): T; overload;
    function GetComponent(const AName: string): TComponent; overload;
    function WithOwner(AOwner: TComponent): TComponentCreator; deprecated 'Use SetOwner instead';
    function SetOwner(AOwner: TComponent): TComponentCreator;
    function Add(const AComponentBuilder: {$IFDEF FPC}specialize{$ENDIF} IComponentBuilder<TComponent>): TComponentCreator; overload;
    property Registry: TComponentRegistry read GetComponentRegistry;
    property Items[const AName: string]: TComponent read GetItem; default;
  end;

  TMenuCreator = class;
  TMenuCreatorObjProc = procedure(const ABuilder: TMenuCreator) of object;
  TMenuCreatorProc = procedure(const ABuilder: TMenuCreator);

  TMenuCreator = class
  private
    FOwner: TComponent;
    FRegistryContextHandle: IRegistryContextHandle;
    FLevelStack: TMenuCreatorLevelStack;
    function GetComponentRegistry: TComponentRegistry;
    function GetCurrentLevel: TMenuCreatorLevel;
  public
    constructor Create(ARegistryContextKey: string=''); overload;
    constructor Create(ARegistryContextHandle: IRegistryContextHandle); overload;
    destructor Destroy; override;
    function WithOwner(AOwner: TComponent): TMenuCreator; deprecated 'Use SetOwner instead';
    function SetOwner(AOwner: TComponent): TMenuCreator;
    function External(const AProc: TMenuCreatorObjProc): TMenuCreator; overload;
    function External(const AProc: TMenuCreatorProc): TMenuCreator; overload;
    function AddMenu(AMenuBuilder: TMenuBuilder): TMenuCreator;
    function AddMenuItem(AMenuItemBuilder: TMenuItemBuilder): TMenuCreator;
    function SubLevel(AMenuItemBuilder: TMenuItemBuilder): TMenuCreator;
    function SuperLevel: TMenuCreator;
    {$IFDEF FPC}generic{$ENDIF}
    function GetMenu<T: TMenu>(const AName: string): T; overload;
    function GetMenu(const AName: string): TMenu; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function GetMenuItem<T: TMenuItem>(const AName: string): T; overload;
    function GetMenuItem(const AName: string): TMenuItem; overload;
    property CurrentLevel: TMenuCreatorLevel read GetCurrentLevel;
    property Registry: TComponentRegistry read GetComponentRegistry;
  end;

  TControlCreator = class;
  TControlCreatorObjProc = procedure(const ABuilder: TControlCreator) of object;
  TControlCreatorProc = {$IFNDEF FPC}reference to{$ENDIF} procedure(ABuilder: TControlCreator);

  TControlCreator = class
  private
    FOwner: TComponent;
    FRegistryContextHandle: IRegistryContextHandle;
    FGroups: TControlGroupMap;
    FLevelStack: TControlCreatorLevelStack;
    FOwnControls: TControlList;
    function GetControls: TControlList;
    procedure MoveTopLeftAfterControl(AControl: TControl);
    procedure MoveTopLeftAfterRect(
      const ARect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
      AAlign: {$IFDEF FRAMEWORK_FMX}TAlignLayout{$ELSE}TAlign{$ENDIF});
    procedure MoveTopLeftAfterBound(ABounds: TControlGroupBounds);
    procedure AddToGroups(AControl: TControl; const AGroups: array of string);
    function GetGroupBounds(const AGroupName: string): TControlGroupBounds;
    function GetCurrentLevel: TControlCreatorLevel;
    function GetContentWidth: Single;
    function GetFContentHeight: Single;
    function GetComponentRegistry: TComponentRegistry;
    function GetItem(const AName: string): TControl;
    procedure ApplyDefaultControlSize(AControl: TControl);
    procedure PlaceControlInGridCell(AControl: TControl;
      const ACell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF});
    procedure MoveFlowPastRect(
      const ARect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF});
    function CanAddToGrid: Boolean;
  public
    constructor Create(ARegistryContextKey: string=''); overload;
    constructor Create(ARegistryContextHandle: IRegistryContextHandle); overload;
    destructor Destroy; override;
    {$IFDEF FPC}generic{$ENDIF} function GetControl<T: TControl>(const AName: string): T; overload;
    function GetControl(const AName: string): TControl; overload;
    function GetControlsBounds(AControlsNames: array of string): TControlGroupBounds;
    function GetNamedControl(const AName: string): TControl;
    property NamedControls[const AName: string]: TControl read GetNamedControl;
    property ContentWidth: Single read GetContentWidth;
    property ContentHeight: Single read GetFContentHeight;
    property CurrentLevel: TControlCreatorLevel read GetCurrentLevel;
    property Controls: TControlList read GetControls;
    property Registry: TComponentRegistry read GetComponentRegistry;
    property Items[const AName: string]: TControl read GetItem; default;
  end;

  // Métodos fluentes de TControlCreator ficam num class helper, não direto
  // na classe, porque movê-los para dentro de TControlCreator reproduz um
  // bug de geração de código do FPC 3.2.2: a unit compila sem erro, mas o
  // linker falha com "Undefined symbol: .La<N>" (símbolos internos do
  // assembler) referentes a esta classe. Reproduzido e confirmado em
  // 2026-08-09 fundindo manualmente este helper de volta em TControlCreator
  // e recompilando; revertendo o merge, o link volta a funcionar. Gatilho
  // exato (contagem de métodos? overloads genéricos específicos? nível de
  // otimização?) não foi isolado. Não mover este código para dentro da
  // classe, nem para uma interface implementada diretamente por ela, sem
  // antes confirmar que o bug não volta a ocorrer.
  TControlCreatorHelper = class helper for TControlCreator
  private
    // What Break does (BreakLine or BreakColumn by the level's Direction),
    // kept for SiblingSubLevel's ABreak now that Break is deprecated.
    // Private, so it doesn't become Break under another name.
    function BreakByDirection: TControlCreator;
  public
    // Fills the builder's position and size from the grid's next cell.
    // ACell/AHasCell return that cell so the caller can place the control
    // again with PlaceControlInGridCell once it's built (see there).
    {$IFDEF FPC}generic{$ENDIF}
    procedure SetupControlBuilderForGridMode<TBuild>(
      const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
      out ACell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
      out AHasCell: Boolean);
    // Envolve SetupControlBuilderForGridMode num try/except que libera o
    // builder (já sob posse do Creator) e relança, caso Step detecte
    // sobreposição de span e lance antes de CreateControl/Build sequer
    // rodar. Centralizado aqui em vez de duplicado em cada chamador
    // (Add<TBuild>/SubLevel<TBuild>) para não depender de lembrar de
    // repetir o try/except em cada novo caminho que precisar chamar
    // SetupControlBuilderForGridMode.
    {$IFDEF FPC}generic{$ENDIF}
    procedure SetupControlBuilderForGridModeOrFreeBuilder<TBuild>(
      const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
      out ACell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
      out AHasCell: Boolean);
    {$IFDEF FPC}generic{$ENDIF}
    function CreateControl<TBuild>(const ABuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; AOwner: TComponent = nil): TBuild;
    {$IFDEF FPC}generic{$ENDIF}
    procedure ApplyDefaultProps<TBuild>(const ABuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>);
    // Métodos normais (não genéricos) de propósito - chamar uma function
    // solta de escopo de unit (com parâmetro "array of string" ou não) de
    // dentro de ApplyDefaultProps<TBuild> faz o FPC 3.2.2 recusar compilar
    // com "Global Generic template references static symtable". Vira
    // método da própria classe em vez disso.
    function IsGridComputedPropName(const APropName: string): Boolean;
    function IsUnsupportedDefaultPropName(const APropName: string): Boolean;
    function ClassDistance(AClass, ATargetClass: TClass): Integer;
    // The value of the SetDefaultProp default for APropName ('Width' or
    // 'Height') that applies to AClass (closest class wins, then the last
    // one registered), as a size. False when there is none.
    function FindDefaultSize(AClass: TClass; const APropName: string; out ASize: Single): Boolean;
    function External(const AProc: TControlCreatorObjProc): TControlCreator; overload;
    function External(const AProc: TControlCreatorProc): TControlCreator; overload;
    function SetSpace(AVerticalSpace, AHorizontalSpace: Single): TControlCreator;
    function SubLevel(AGroupName: string=''): TControlCreator; overload;  // xx
    function SubLevel(ADirection: TControlCreatorDirection;
      AGroupName: string=''): TControlCreator; overload;
    function SuperLevel: TControlCreator;
    function SiblingSubLevel(AGroupName: string='';
      ABreak: Boolean=False): TControlCreator; overload;
    function SiblingSubLevel(ADirection: TControlCreatorDirection;
      AGroupName: string=''; ABreak: Boolean=False): TControlCreator; overload;
    function SiblingSubLevel(ABreak: Boolean=False): TControlCreator; overload;
    function SiblingSubLevel(ADirection: TControlCreatorDirection;
      ABreak: Boolean): TControlCreator; overload;
    function SiblingSubLevel(const AOptions: TControlCreatorSiblingSubLevelOptions): TControlCreator; overload;
    function SiblingSubLevelWithBreak(AGroupName: string=''): TControlCreator; overload; deprecated 'Use SiblingSubLevel(..., True) or SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak) instead';
    function SiblingSubLevelWithBreak(ADirection: TControlCreatorDirection;
      AGroupName: string=''): TControlCreator; overload; deprecated 'Use SiblingSubLevel(..., True) or SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak) instead';
    // main
    {$IFDEF FPC}generic{$ENDIF}
    function SubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; AGroupName: string=''): TControlCreator; overload;
    function SubLevel(AControlBuilder: TControlBuilder; AGroupName: string=''): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; ADirection: TControlCreatorDirection; AGroupName: string=''): TControlCreator; overload;
    function SubLevel(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; AGroupName: string=''): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; AGroupName: string=''; ABreak: Boolean=False): TControlCreator; overload;
    function SiblingSubLevel(AControlBuilder: TControlBuilder; AGroupName: string=''; ABreak: Boolean=False): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; ADirection: TControlCreatorDirection; AGroupName: string=''; ABreak: Boolean=False): TControlCreator; overload;
    function SiblingSubLevel(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; AGroupName: string=''; ABreak: Boolean=False): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; ABreak: Boolean=False): TControlCreator; overload;
    function SiblingSubLevel(AControlBuilder: TControlBuilder; ABreak: Boolean=False): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; ADirection: TControlCreatorDirection; ABreak: Boolean): TControlCreator; overload;
    function SiblingSubLevel(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; ABreak: Boolean): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevel<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; const AOptions: TControlCreatorSiblingSubLevelOptions): TControlCreator; overload;
    function SiblingSubLevel(AControlBuilder: TControlBuilder; const AOptions: TControlCreatorSiblingSubLevelOptions): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevelWithBreak<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; AGroupName: string=''): TControlCreator; overload; deprecated 'Use SiblingSubLevel(..., True) or SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak) instead';
    function SiblingSubLevelWithBreak(AControlBuilder: TControlBuilder; AGroupName: string=''): TControlCreator; overload; deprecated 'Use SiblingSubLevel(..., True) or SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak) instead';
    {$IFDEF FPC}generic{$ENDIF}
    function SiblingSubLevelWithBreak<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; ADirection: TControlCreatorDirection; AGroupName: string=''): TControlCreator; overload; deprecated 'Use SiblingSubLevel(..., True) or SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak) instead';
    function SiblingSubLevelWithBreak(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; AGroupName: string=''): TControlCreator; overload; deprecated 'Use SiblingSubLevel(..., True) or SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak) instead';
    function SetVerticalSpace(AVerticalSpace: Single): TControlCreator;
    function SetHorizontalSpace(AHorizontalSpace: Single): TControlCreator;
    function SetTopLeft(ATop, ALeft: Single): TControlCreator;
    function SetTopLeftNearControl(AControlName: string; APosition: TRelativePosition): TControlCreator;
    function SetTopLeftNearControls(AControlsNames: array of string; APosition: TRelativePosition): TControlCreator;
    function SetTopLeftNearGroup(const AGroupName: string; APosition: TRelativePosition): TControlCreator;
    function SetTop(ATop: Single): TControlCreator; overload;
    function SetLeft(ALeft: Single): TControlCreator; overload;
    function SetTop(AControlName: string): TControlCreator; overload;
    function SetLeft(AControlName: string): TControlCreator; overload;
    function IncTop(AIncTop: Single): TControlCreator;
    function IncLeft(AIncLeft: Single): TControlCreator;
    function IncTopLeft(AIncTop, AIncLeft: Single): TControlCreator;
    function SetDirection(ADirection: TControlCreatorDirection): TControlCreator;
    // SetControlHeight/SetControlWidth force their size on every control of
    // the level, over a WithHeight/WithWidth of the builder too (outside a
    // grid), and a SubLevel doesn't inherit them. That is the one place
    // where a level setting beats the builder, so they go in 1.0;
    // SetDefaultHeight/SetDefaultWidth follow the SetDefaultProp rules.
    function SetControlHeight(AHeight: Single): TControlCreator; deprecated 'Use SetDefaultHeight instead: the builder''s own size wins over it, and sub-levels inherit it';
    function SetControlWidth(AWidth: Single): TControlCreator; deprecated 'Use SetDefaultWidth instead: the builder''s own size wins over it, and sub-levels inherit it';
    function SetControlWidthAndHeight(AWidth, AHeight: Single): TControlCreator; deprecated 'Use SetDefaultWidthAndHeight instead: the builder''s own size wins over it, and sub-levels inherit it';
    function UnsetControlHeight: TControlCreator; deprecated 'Use UnsetDefaultHeight instead';
    function UnsetControlWidth: TControlCreator; deprecated 'Use UnsetDefaultWidth instead';
    function UnsetControlWidthAndHeight: TControlCreator; deprecated 'Use UnsetDefaultWidthAndHeight instead';
    function SetDefaultProp(AClass: TClass; const APropName: string; const AValue: TValue): TControlCreator;
    function UnsetDefaultProps(AClass: TClass): TControlCreator;
    // Removes the default of one property registered for exactly AClass.
    function UnsetDefaultProp(AClass: TClass; const APropName: string): TControlCreator;
    // SetDefaultProp(TControl, 'Height'/'Width', ...): every control of this
    // level and its sub-levels gets this size unless its builder sets one
    // (WithHeight, WithWidth, WithProp), or a default for a closer class
    // does. In a grid it is the size a control is placed in its cell with
    // when the grid doesn't stretch that dimension and the builder has none.
    function SetDefaultHeight(AHeight: Single): TControlCreator;
    function SetDefaultWidth(AWidth: Single): TControlCreator;
    function SetDefaultWidthAndHeight(AWidth, AHeight: Single): TControlCreator;
    function UnsetDefaultHeight: TControlCreator;
    function UnsetDefaultWidth: TControlCreator;
    function UnsetDefaultWidthAndHeight: TControlCreator;
    function GridInit(ARows, ACols: Integer): TControlCreator;
    function GridFinish: TControlCreator;
    function GridCellSpan(ACellSpan: Integer): TControlCreator;
    function GridRowSpan(ARowSpan: Integer): TControlCreator;
    function GridColSpan(AColSpan: Integer): TControlCreator;
    function GridSetCellWidthAndHeight(AWidth, AHeight: Integer): TControlCreator;
    function GridSetColWidth(ACol: Integer; AWidth: Single): TControlCreator;
    function GridSetRowHeight(ARow: Integer; AHeight: Single): TControlCreator;
    function GridSetColOffset(ACol: Integer; AOffset: Single): TControlCreator;
    function GridSetRowOffset(ARow: Integer; AOffset: Single): TControlCreator;
    function GridSkipCell: TControlCreator;
    function GridSkipCells(ANumCells: Integer): TControlCreator;
    function GridGotoCell(ARow, ACol: Integer): TControlCreator;
    function GridAutoExpand: TControlCreator;
    function GridAutoExpandRows: TControlCreator;
    function GridAutoExpandCols: TControlCreator;
    function GridCellPosition(ACellPosition: TCellPosition): TControlCreator;
    function GridCellNoStrech: TControlCreator;
    function GridCellStrechAll: TControlCreator;
    function GridCellStrechHorizontal: TControlCreator;
    function GridCellStrechVertical: TControlCreator;
    function GridReturnNumberOfRows(out ARows: Integer): TControlCreator;
    function GridReturnNumberOfCols(out ACols: Integer): TControlCreator;
    function BreakLine: TControlCreator; overload;
    function BreakColumn: TControlCreator; overload;
    // Break follows the level's Direction (BreakLine when cpdHorizontal,
    // BreakColumn when cpdVertical), which surprised more than one caller
    // after a SetDirection(cpdVertical). It goes in 1.0: say which one.
    function Break: TControlCreator; overload; deprecated 'Use BreakLine or BreakColumn instead (Break follows the Direction)';
    function Break(AIncTopOrLeft: Single): TControlCreator; overload; deprecated 'Use BreakLine(AIncTop) or BreakColumn(AIncLeft) instead (Break follows the Direction)';
    function BreakLine(AIncTop: Single): TControlCreator; overload;
    function BreakColumn(AIncLeft: Single): TControlCreator; overload;
    {$IFDEF FRAMEWORK_FMX}
    function WithOwnerAndParent(AOwner: TComponent; AParent: TFmxObject): TControlCreator; deprecated 'Use SetOwnerAndParent instead';
    function SetOwnerAndParent(AOwner: TComponent; AParent: TFmxObject): TControlCreator;
    {$ELSE}
    function WithOwnerAndParent(AOwner: TComponent; AParent: TWinControl): TControlCreator; deprecated 'Use SetOwnerAndParent instead';
    function SetOwnerAndParent(AOwner: TComponent; AParent: TWinControl): TControlCreator;
    {$ENDIF}
    function WithParent(AParent: TWinControl): TControlCreator; deprecated 'Use SetParent instead';
    function SetParent(AParent: TWinControl): TControlCreator;
    // main
    {$IFDEF FPC}generic{$ENDIF}
    function Add<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; const AGroups: array of string): TControlCreator; overload;
    {$IFDEF FPC}generic{$ENDIF}
    function Add<TBuild: class>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>): TControlCreator; overload;
    function Add(AControlBuilder: TControlBuilder): TControlCreator; overload;
    function Add(AClass: TControlClass; const AName: string=''): TControlCreator; overload;
    function Add(AClass: TControlClass; const AName: string; out Reference): TControlCreator; overload;
    function Add(AClass: TControlClass; out Reference): TControlCreator; overload;
    function Add(AClass: TControlClass; const AName: string; AProc: TControlSetupProcObj): TControlCreator; overload;
    function Add(AClass: TControlClass; const AName: string; out Reference; AProc: TControlSetupProcObj): TControlCreator; overload;
    function Add(AClass: TControlClass; out Reference; AProc: TControlSetupProcObj): TControlCreator; overload;
    function MoveControls(const AControl: TControl; const ADX,
      ADY: Single): TControlCreator; overload;
    function MoveControls(const AControlNames: array of string;
      const ADX, ADY: Single): TControlCreator; overload;
    function AlignControlsRight(const AControlNames, AReferenceGroup: array of string;
      const ARightPadding: Single = 0): TControlCreator;
    function CenterControlsHorizontally(const AControlNames, AReferenceGroup:
      array of string): TControlCreator;
    function CenterControlsVertically(const AControlNames, AReferenceGroup:
      array of string): TControlCreator;
    function CenterControlsInParentVertically(
      const AControlNames: array of string): TControlCreator;
    function CenterControlsInParentHorizontally(
      const AControlNames: array of string): TControlCreator;
    function CenterControlInParentHorizontally: TControlCreator;
    function RecalcParentHeight(AExtraHeight: Single = 0): TControlCreator;
    function RecalcParentWidth(AExtraWidth: Single = 0): TControlCreator;
    function RecalcParentSize(AExtraHeight: Single = 0; AExtraWidth: Single = 0): TControlCreator;
    function CopyHeight(const AControlNames,
      AReferenceGroup: array of string): TControlCreator;
    function CopyWidth(const AControlNames,
      AReferenceGroup: array of string): TControlCreator;
    function CopySize(const AControlNames,
      AReferenceGroup: array of string): TControlCreator;
    function ReturnCurrentLevel(var ACurrentLevel: TControlCreatorLevel): TControlCreator;
    function ReturnLastControl(out AControl: TControl): TControlCreator;
  end;

  TOPCBCreators = class
  private
    FRegistryContextHandle: IRegistryContextHandle;
    FComponentCreator: TComponentCreator;
    FControlCreator: TControlCreator;
    FMenuCreator: TMenuCreator;
  public
    constructor Create(const ARegistryContextKey: string='');
    destructor Destroy; override;
    function AsComponentCreator: TComponentCreator;
    function AsControlCreator: TControlCreator;
    function AsMenuCreator: TMenuCreator;
  end;

implementation

uses
  {$IFDEF FPC}Graphics, ComCtrls,
  {$ELSE}
    {$IFDEF FRAMEWORK_FMX} Fmx.Graphics,
    {$ELSE}
    Vcl.ComCtrls,
    {$ENDIF}
  {$ENDIF}

  Math;

{ TControlBuilder }

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithAlign(
  AAlign: {$IFDEF FRAMEWORK_FMX}TAlignLayout{$ELSE}TAlign{$ENDIF}): TSelf;
begin
  Result := TSelf(Self);
  FAlign := AAlign;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithCaption(
  ACaption: string): TSelf;
begin
  Result := TSelf(Self);
  FCaption := ACaption;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithHeight(
  AHeight: Single): TSelf;
begin
  Result := TSelf(Self);
  FHeight := AHeight;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithLeft(
  ALeft: Single): TSelf;
begin
  Result := TSelf(Self);
  FLeft := ALeft;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithName(
  AName: string): TSelf;
begin
  Result := TSelf(Self);
  FName := AName;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithOnClick(
  AOnClick: TNotifyEvent): TSelf;
begin
  Result := TSelf(Self);
  FOnClick := AOnClick;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithOwnerAndParent(
  AOwner: TComponent; AParent: TWinControl): TSelf;
begin
  Result := TSelf(Self);
  WithOwner(AOwner);
  WithParent(AParent);
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetOwnerAndParent(
  AOwner: TComponent; AParent: TWinControl): TSelf;
begin
  Result := WithOwnerAndParent(AOwner, AParent);
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithParent(
  AParent: TWinControl): TSelf;
begin
  Result := TSelf(Self);
  FParent := AParent;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.IsPropSet(
  const APropName: string): Boolean;
begin
  if SameText(APropName, 'Caption') then
    Result := Caption.HasValue
  else if SameText(APropName, 'Text') then
    Result := Text.HasValue
  else if SameText(APropName, 'Align') then
    Result := Align.HasValue
  else if SameText(APropName, 'Width') then
    Result := Width.HasValue
  else if SameText(APropName, 'Height') then
    Result := Height.HasValue
  else if SameText(APropName, 'Top') then
    Result := Top.HasValue
  else if SameText(APropName, 'Left') then
    Result := Left.HasValue
  else if SameText(APropName, 'OnClick') then
    Result := Assigned(OnClick)
  else if SameText(APropName, 'Parent') then
    Result := Assigned(Parent)
  else
    Result := False;

  // Mesmo pra um dos nomes dedicados acima, o usuário pode ter setado via
  // WithProp em vez do With* tipado (ex.: .WithProp('Height', 50)) - isso
  // não passa pelo campo dedicado (FHeight/Height.HasValue continua
  // False), só fica registrado em FProperties. Sem este OR, um default
  // para 'Height' sobrescreveria silenciosamente esse WithProp explícito.
  if not Result then
    Result := HasPendingProp(APropName);
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithTag(
  ATag: NativeInt): TSelf;
begin
  Result := TSelf(Self);
  FTag := ATag;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithText(
  AText: string): TSelf;
begin
  Result := TSelf(Self);
  FText := AText;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithTop(
  ATop: Single): TSelf;
begin
  Result := TSelf(Self);
  FTop := ATop;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithWidth(
  AWidth: Single): TSelf;
begin
  Result := TSelf(Self);
  FWidth := AWidth;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild; TSelf>{$ENDIF}.WithWidthAndHeight(
  AWidth: Single; AHeight: Single): TSelf;
begin
  Result := TSelf(Self);
  FWidth := AWidth;
  FHeight := AHeight;
end;

{ TControlCreator }

function TControlCreatorHelper.BreakLine: TControlCreator;
begin
  Result := Self;
  if CurrentLevel.GridMode.Active then
  begin
    // Se não há próxima linha (já está na última, sem autoexpand de
    // linhas), não é um erro do usuário - BreakLine fora do modo grid
    // também nunca lança nesse caso (é sempre um no-op seguro). Sem essa
    // checagem, GridGotoCell lançava uma exceção citando a si mesmo, um
    // método que quem chamou BreakLine nunca invocou diretamente.
    if CurrentLevel.GridMode.CurrentRow + 1 < CurrentLevel.GridMode.Rows then
      Self.GridGotoCell(CurrentLevel.GridMode.CurrentRow + 1, 0);
  end
  else
  begin
    CurrentLevel.CurrentTop :=
      CurrentLevel.CurrentTop + CurrentLevel.MaxControlHeight;
    CurrentLevel.CurrentLeft := CurrentLevel.InitialLeft;
    CurrentLevel.MaxControlHeight := 0;
  end;
end;

function TControlCreatorHelper.BreakByDirection: TControlCreator;
begin
  Result := Self;
  if CurrentLevel.Direction = cpdHorizontal then
    BreakLine;
  if CurrentLevel.Direction = cpdVertical then
    BreakColumn;
end;

function TControlCreatorHelper.Break: TControlCreator;
begin
  Result := BreakByDirection;
end;

function TControlCreatorHelper.Break(AIncTopOrLeft: Single): TControlCreator;
begin
  Result := Self;
  BreakByDirection;
  if CurrentLevel.Direction = cpdHorizontal then
    IncTop(AIncTopOrLeft);
  if CurrentLevel.Direction = cpdVertical then
    IncLeft(AIncTopOrLeft);
end;

function TControlCreatorHelper.BreakColumn(AIncLeft: Single): TControlCreator;
begin
  Result := Self;
  Self.BreakColumn;
  IncLeft(AIncLeft);
end;

function TControlCreatorHelper.BreakColumn: TControlCreator;
begin
  Result := Self;
  if CurrentLevel.GridMode.Active then
  begin
    // Ver comentário equivalente em BreakLine: sem próxima coluna vira
    // no-op em vez de propagar o erro genérico de GridGotoCell.
    if CurrentLevel.GridMode.CurrentCol + 1 < CurrentLevel.GridMode.Cols then
      Self.GridGotoCell(0, CurrentLevel.GridMode.CurrentCol + 1);
  end
  else
  begin
    CurrentLevel.CurrentLeft :=
      CurrentLevel.CurrentLeft + CurrentLevel.MaxControlWidth;
    CurrentLevel.CurrentTop := CurrentLevel.InitialTop;
    CurrentLevel.MaxControlWidth := 0;
  end;
end;

function TControlCreatorHelper.CenterControlsVertically(const AControlNames,
  AReferenceGroup: array of string): TControlCreator;
var
  RefBounds: TControlGroupBounds;
  TargetBounds: TControlGroupBounds;
  RefCenterY, TargetCenterY, DeltaY: Single;
begin
  Result := Self;

  RefBounds := GetControlsBounds(AReferenceGroup);
  TargetBounds := GetControlsBounds(AControlNames);

  RefCenterY := RefBounds.Top + (RefBounds.Height / 2);
  TargetCenterY := TargetBounds.Top + (TargetBounds.Height / 2);

  DeltaY := RefCenterY - TargetCenterY;
  MoveControls(AControlNames, 0, DeltaY);
end;

function TControlCreatorHelper.CenterControlsInParentVertically(
  const AControlNames: array of string): TControlCreator;
var
  TargetBounds: TControlGroupBounds;
  ParentCtrl: TControl;
  ParentHeight: Single;
  TargetCenterY, ParentCenterY, DeltaY: Single;

  {$IFDEF FRAMEWORK_FMX}
  function GetParentClientHeight(AControl: TControl): Single;
  begin
    if AControl.Parent is TForm then
      Result := TForm(AControl.Parent).ClientHeight
    else if AControl.Parent is TControl then
      Result :=
        TControl(AControl.Parent).Height
        - TControl(AControl.Parent).Padding.Top
        - TControl(AControl.Parent).Padding.Bottom
    else
      Result := 0; // não tem dimensão
  end;
  {$ENDIF}

begin
  Result := Self;

  if Length(AControlNames) = 0 then
    Exit;

  // pega o parent do primeiro controle da lista
  ParentCtrl := NamedControls[AControlNames[0]];
  if not Assigned(ParentCtrl) or not Assigned(ParentCtrl.Parent) then
    Exit;

  TargetBounds := GetControlsBounds(AControlNames);
  {$IFDEF FRAMEWORK_FMX}
  ParentHeight := GetParentClientHeight(ParentCtrl);
  {$ELSE}
  ParentHeight := ParentCtrl.Parent.ClientHeight;
  {$ENDIF}

  TargetCenterY := TargetBounds.Top + (TargetBounds.Height / 2);
  ParentCenterY := ParentHeight / 2;

  DeltaY := ParentCenterY - TargetCenterY;

  MoveControls(AControlNames, 0, DeltaY);
end;

function TControlCreatorHelper.CenterControlsInParentHorizontally(
  const AControlNames: array of string): TControlCreator;
var
  TargetBounds: TControlGroupBounds;
  ParentCtrl: TControl;
  ParentWidth: Single;
  TargetCenterX, ParentCenterX, DeltaX: Single;

  {$IFDEF FRAMEWORK_FMX}
  function GetParentClientWidth(AControl: TControl): Single;
  begin
    if AControl.Parent is TForm then
      Result := TForm(AControl.Parent).ClientWidth
    else if AControl.Parent is TControl then
      Result :=
        TControl(AControl.Parent).Width
        - TControl(AControl.Parent).Padding.Left
        - TControl(AControl.Parent).Padding.Right
    else
      Result := 0; // não tem dimensão
  end;
  {$ENDIF}

begin
  Result := Self;

  if Length(AControlNames) = 0 then
    Exit;

  ParentCtrl := NamedControls[AControlNames[0]];
  if not Assigned(ParentCtrl) or not Assigned(ParentCtrl.Parent) then
    Exit;

  TargetBounds := GetControlsBounds(AControlNames);
  {$IFDEF FRAMEWORK_FMX}
  ParentWidth := GetParentClientWidth(ParentCtrl);
  {$ELSE}
  ParentWidth := ParentCtrl.Parent.ClientWidth;
  {$ENDIF}

  TargetCenterX := TargetBounds.Left + (TargetBounds.Width / 2);
  ParentCenterX := ParentWidth / 2;

  DeltaX := ParentCenterX - TargetCenterX;

  MoveControls(AControlNames, DeltaX, 0);
end;

function TControlCreatorHelper.CenterControlInParentHorizontally: TControlCreator;
var
  ParentCtrl: TControl;
  ParentWidth: Single;
  TargetCenterX, ParentCenterX, DeltaX: Single;

  {$IFDEF FRAMEWORK_FMX}
  function GetParentClientWidth(AControl: TControl): Single;
  begin
    if AControl.Parent is TForm then
      Result := TForm(AControl.Parent).ClientWidth
    else if AControl.Parent is TControl then
      Result :=
        TControl(AControl.Parent).Width
        - TControl(AControl.Parent).Padding.Left
        - TControl(AControl.Parent).Padding.Right
    else
      Result := 0; // não tem dimensão
  end;
  {$ENDIF}

begin
  Result := Self;

  ParentCtrl := Self.GetControls.Last;
  if not Assigned(ParentCtrl) or not Assigned(ParentCtrl.Parent) then
    Exit;

  {$IFDEF FRAMEWORK_FMX}
  ParentWidth := GetParentClientWidth(ParentCtrl);
  {$ELSE}
  ParentWidth := ParentCtrl.Parent.ClientWidth;
  {$ENDIF}

  TargetCenterX := ParentCtrl.BoundsRect.Left + (ParentCtrl.BoundsRect.Width / 2);
  ParentCenterX := ParentWidth / 2;

  DeltaX := ParentCenterX - TargetCenterX;

  MoveControls(ParentCtrl, DeltaX, 0);
end;

constructor TControlCreator.Create(ARegistryContextKey: string);
begin
  Create(TRegistryContextHandle.Create(ARegistryContextKey));
end;

constructor TControlCreator.Create(ARegistryContextHandle: IRegistryContextHandle);
begin
  FRegistryContextHandle := ARegistryContextHandle;
  FGroups := TControlGroupMap.Create;
  FLevelStack := TControlCreatorLevelStack.Create(True);
  FLevelStack.Add(TControlCreatorLevel.Create);
  FOwnControls := TControlList.Create;
end;

{$IFDEF FPC}generic{$ENDIF}
procedure TControlCreatorHelper.SetupControlBuilderForGridMode<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  out ACell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  out AHasCell: Boolean);
var
  Row, Col: Integer;
  RowSpan, ColSpan: Integer;
  RCell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  RControl: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  W, H: Single;
  HasW, HasH: Boolean;
begin
  AHasCell := False;
  {$IFDEF FRAMEWORK_FMX}
  ACell := TRectF.Create(0, 0, 0, 0);
  {$ELSE}
  ACell := Rect(0, 0, 0, 0);
  {$ENDIF}

  if not CurrentLevel.GridMode.Active then
    Exit;

  if CurrentLevel.Direction = cpdHorizontal then
    CurrentLevel.GridMode.Direction := gfdRowFirst
  else
    CurrentLevel.GridMode.Direction := gfdColFirst;

  if not CurrentLevel.GridMode.Step(RowSpan, ColSpan, Row, Col) then
    Exit; // fim do grid

  if CurrentLevel.GridMode.CalcCellRectAbsolute(
     Row, Col, RowSpan, ColSpan,
     CurrentLevel.HorizontalSpace, CurrentLevel.VerticalSpace, RCell) then
  begin
    AHasCell := True;
    ACell := RCell;

    // The size a control is placed with, per dimension: the cell's when the
    // grid stretches that dimension; else the builder's; else the level's
    // default (SetControlWidth/SetControlHeight, deprecated); else the
    // SetDefaultProp default for Width/Height of the control's class (what
    // SetDefaultWidth/SetDefaultHeight register). With none of them the
    // builder is left without that size, so the control keeps its own (its
    // class default, or what AutoSize gives it), and PlaceControlInGridCell
    // positions it once it's built. Placing it as if it were 0 wide/high
    // put its top/left at the middle of the cell.
    HasW := True;
    W := 0;
    if csHorizontal in CurrentLevel.GridMode.CellStrech then
      W := 0 // AdjustRectForCellLayout uses the cell's width
    else if AControlBuilder.Width.HasValue then
      W := AControlBuilder.Width.Value
    else if CurrentLevel.ControlWidth.HasValue then
      W := CurrentLevel.ControlWidth.Value
    else if not FindDefaultSize(AControlBuilder.ObjectClass, 'Width', W) then
      HasW := False;

    HasH := True;
    H := 0;
    if csVertical in CurrentLevel.GridMode.CellStrech then
      H := 0 // AdjustRectForCellLayout uses the cell's height
    else if AControlBuilder.Height.HasValue then
      H := AControlBuilder.Height.Value
    else if CurrentLevel.ControlHeight.HasValue then
      H := CurrentLevel.ControlHeight.Value
    else if not FindDefaultSize(AControlBuilder.ObjectClass, 'Height', H) then
      HasH := False;

    RControl := CurrentLevel.GridMode.AdjustRectForCellLayout(RCell, W, H);

    // Align/Left/Top/Height/Width: esta é a lista de propriedades que o
    // grid calcula pra célula - o mesmo conjunto de nomes vive em
    // TControlCreatorHelper.IsGridComputedPropName. Se um sexto campo
    // calculado pelo grid for adicionado aqui algum dia, atualize aquele
    // método também - SetDefaultProp não pode competir com o que o grid
    // calcula pra célula.
    AControlBuilder.Align := {$IFDEF FRAMEWORK_FMX}TAlignLayout.None{$ELSE}alNone{$ENDIF};
    AControlBuilder.Left := RControl.Left;
    AControlBuilder.Top  := RControl.Top;
    if HasH then
      AControlBuilder.Height := RControl.Bottom - RControl.Top;
    if HasW then
      AControlBuilder.Width := RControl.Right - RControl.Left;
  end;

  CurrentLevel.GridMode.ResetSpans;
end;

{$IFDEF FPC}generic{$ENDIF}
procedure TControlCreatorHelper.SetupControlBuilderForGridModeOrFreeBuilder<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  out ACell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  out AHasCell: Boolean);
begin
  try
    {$IFDEF FPC}specialize{$ENDIF} SetupControlBuilderForGridMode<TBuild>(AControlBuilder, ACell, AHasCell);
  except
    (AControlBuilder as TObject).Free;
    raise;
  end;
end;

function TControlCreatorHelper.IsGridComputedPropName(const APropName: string): Boolean;
begin
  // No modo grid, estas 5 são calculadas por SetupControlBuilderForGridMode
  // pra caber na célula - se uma 6ª propriedade computada pelo grid for
  // adicionada lá algum dia, replique-a aqui também.
  Result :=
    SameText(APropName, 'Width') or
    SameText(APropName, 'Height') or
    SameText(APropName, 'Align') or
    SameText(APropName, 'Top') or
    SameText(APropName, 'Left');
end;

function TControlCreatorHelper.IsUnsupportedDefaultPropName(const APropName: string): Boolean;
begin
  // Name/Tag/Owner/Parent (campos dedicados tratados em IsPropSet, e não
  // via WithProp/RTTI) não têm TOptional* - não existe como distinguir
  // "setada explicitamente" de "no valor zero padrão". São também
  // estruturais/de identidade (Name precisa ser único por controle,
  // Parent/Owner definem o ciclo de vida), não propriedades de estilo -
  // não fazem sentido como "tema" compartilhado. Além disso, Parent nem
  // é uma propriedade published em todo TControl - tentar aplicá-la via
  // WithProp/RTTI (ApplyPropPath) explode em tempo de execução. Nenhuma
  // delas é suportada por SetDefaultProp. OnClick entra pelo mesmo motivo
  // estrutural (é aplicada por atribuição direta ao FOnClick tipado, não
  // pela RTTI que WithProp/ApplyPendingProps usa) e por um motivo prático
  // adicional: no FPC 3.2.2, `TValue.From<TNotifyEvent>(...)` - o único
  // jeito de o chamador construir o TValue exigido por este método pra um
  // método de evento - dá "Fatal: Internal error 2015071704" em tempo de
  // compilação. Ou seja, mesmo sem esta exclusão, ninguém consegue de
  // fato chamar SetDefaultProp(AClass, 'OnClick', ...) no Lazarus/FPC.
  Result :=
    SameText(APropName, 'Name') or
    SameText(APropName, 'Tag') or
    SameText(APropName, 'Owner') or
    SameText(APropName, 'Parent') or
    SameText(APropName, 'OnClick');
end;

function TControlCreatorHelper.ClassDistance(AClass, ATargetClass: TClass): Integer;
var
  C: TClass;
begin
  Result := 0;
  C := AClass;
  while (C <> nil) and (C <> ATargetClass) do
  begin
    C := C.ClassParent;
    Inc(Result);
  end;
end;

{$IFDEF FPC}generic{$ENDIF}
procedure TControlCreatorHelper.ApplyDefaultProps<TBuild>(
  const ABuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>);
var
  K, Pos, Distance, ExistingDistance: Integer;
  Winners: TStringList;
  DefaultProp: TControlCreatorDefaultProp;
begin
  // Evita alocar a TStringList (e percorrer a lista) em todo Add/SubLevel
  // quando ninguém usou SetDefaultProp - é o caso comum para qualquer
  // código que não usa esta feature nova.
  if CurrentLevel.DefaultProps.Count = 0 then
    Exit;

  // Resolve, num único passe por CurrentLevel.DefaultProps, qual entrada
  // vence pra cada PropName distinto que casa com a classe de ABuilder -
  // em vez do J-loop aninhado anterior (O(n²) por controle: pra cada
  // entrada relevante, reescanear a lista inteira de novo pra achar a
  // mais específica). Winners mapeia PropName -> índice (em
  // CurrentLevel.DefaultProps) da entrada vencedora até agora. Ao achar
  // uma colisão (mesmo PropName já visto), refaz a distância de herança
  // do vencedor atual pra comparar - isso ainda é O(entradas por
  // PropName), mas nunca O(total de entradas) por colisão, então o custo
  // total do método fica O(n) em vez de O(n²).
  Winners := TStringList.Create;
  try
    Winners.CaseSensitive := False;
    Winners.Sorted := True;

    for K := 0 to CurrentLevel.DefaultProps.Count - 1 do
    begin
      DefaultProp := CurrentLevel.DefaultProps[K];
      if not ABuilder.ObjectClass.InheritsFrom(DefaultProp.TargetClass) then
        Continue;

      Distance := ClassDistance(ABuilder.ObjectClass, DefaultProp.TargetClass);

      if Winners.Find(DefaultProp.Prop.PropName, Pos) then
      begin
        // Entre TODAS as entradas registradas para este PropName que casam
        // com a classe de ABuilder, vence a de classe mais específica
        // (menor distância de herança) - tipo CSS: um default para
        // TButton deve vencer um default mais genérico para TControl, não
        // importa em que ordem foram registrados. Empate é resolvido pela
        // entrada mais recente - como K cresce em ordem de registro e
        // <= (não <) troca o vencedor mesmo em empate, a última entrada
        // com a mesma distância sempre acaba vencendo.
        ExistingDistance := ClassDistance(ABuilder.ObjectClass,
          CurrentLevel.DefaultProps[NativeInt(Winners.Objects[Pos])].TargetClass);
        if Distance <= ExistingDistance then
          Winners.Objects[Pos] := TObject(NativeInt(K));
      end
      else
        Winners.AddObject(DefaultProp.Prop.PropName, TObject(NativeInt(K)));
    end;

    for Pos := 0 to Winners.Count - 1 do
    begin
      DefaultProp := CurrentLevel.DefaultProps[NativeInt(Winners.Objects[Pos])];

      // Name/Tag/Owner/Parent/OnClick não são suportados por
      // SetDefaultProp - ver comentário na declaração de
      // IsUnsupportedDefaultPropName.
      if IsUnsupportedDefaultPropName(DefaultProp.Prop.PropName) then
        Continue;

      // No modo grid, Width/Height/Align/Top/Left são calculados pelo grid
      // pra caber na célula (SetupControlBuilderForGridMode, chamado logo
      // depois deste método). IsPropSet não pega esse caso porque o
      // cálculo do grid ainda não rodou neste ponto, então um default para
      // uma dessas 5 propriedades entraria em FProperties e, pela ordem de
      // aplicação em Build (campos dedicados primeiro, FProperties
      // depois), acabaria vencendo por cima do valor calculado pelo grid,
      // quebrando o layout. Nesse modo essas 5 ficam de fora dos defaults;
      // qualquer outra propriedade continua valendo normalmente.
      if CurrentLevel.GridMode.Active and IsGridComputedPropName(DefaultProp.Prop.PropName) then
        Continue;

      // IsPropSet (TControlBuilderBase) é quem decide se a propriedade já
      // foi setada, por qualquer via (campo dedicado tipo WithHeight, ou
      // WithProp genérico) - de propósito não duplicado aqui, ver
      // comentário na declaração de IsPropSet.
      if not ABuilder.IsPropSet(DefaultProp.Prop.PropName) then
        ABuilder.AddPendingProp(DefaultProp.Prop);
    end;
  finally
    Winners.Free;
  end;
end;

{$IFDEF FPC}generic{$ENDIF}
function TControlCreatorHelper.CreateControl<TBuild>(
  const ABuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  AOwner: TComponent = nil): TBuild;
var
  ControlName: string;
begin
  ControlName := '';
  if not ABuilder.Name.IsEmpty then
    ControlName := Registry.UniqueName(ABuilder.Name);

  if not ABuilder.Top.HasValue then
    ABuilder.Top := CurrentLevel.CurrentTop;

  if not ABuilder.Left.HasValue then
    ABuilder.Left := CurrentLevel.CurrentLeft;

  if not Assigned(AOwner) then
    AOwner := FOwner;

  ABuilder.Owner := AOwner;
  ABuilder.Parent := CurrentLevel.Parent;
  ABuilder.Name := ControlName;

  // ApplyDefaultProps NÃO roda aqui de propósito - a essa altura Top/Left
  // (linhas acima) e, no modo grid, Align/Width/Height/Top/Left (já feitos
  // pelo chamador via SetupControlBuilderForGridMode) já teriam HasValue=
  // True, mascarando os defaults dessas propriedades como "já setados".
  // Roda no início de Add<TBuild>/SubLevel<TBuild> em vez disso - ver
  // comentário lá.

  // O Creator assume a posse do builder a partir daqui - ver comentário de
  // posse de memória em TObjectBuilderBase. Libera sempre, mesmo se Build
  // lançar exceção (prop/evento inválido), pois ninguém mais tem referência
  // a ele.
  try
    Result := ABuilder.Build;
  finally
    (ABuilder as TObject).Free;
  end;
end;

{$IFDEF FPC}generic{$ENDIF}
function TControlCreatorHelper.Add<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  const AGroups: array of string): TControlCreator;
var
  Control: TBuild;
  Level: TControlCreatorLevel;
  Cell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  HasCell: Boolean;
begin
  Result := Self;
  HasCell := False;

  // Precisa rodar ANTES de qualquer coisa que preencha Top/Left/Align/
  // Width/Height no builder (tanto o passo de grid quanto o preenchimento
  // de Top/Left dentro de CreateControl) - senão os campos já chegam com
  // HasValue=True por causa desses preenchimentos automáticos, e um
  // default para uma dessas propriedades nunca teria como ser aplicado
  // (pareceria "já setado" mesmo sem o usuário ter setado nada). Por isso
  // fica aqui, no topo de Add<TBuild>/SubLevel<TBuild> - os dois únicos
  // pontos de entrada reais - em vez de dentro de CreateControl.
  {$IFDEF FPC}specialize{$ENDIF} ApplyDefaultProps<TBuild>(AControlBuilder);

  if CurrentLevel.GridMode.Active then
  begin
    if not CanAddToGrid then
    begin
      // Build nunca chega a ser chamado, entao ConfigureObject nao roda -
      // sem isso, a variavel do "out Reference" do builder ficaria com
      // lixo/valor anterior em vez de nil. O Creator ja assumiu a posse do
      // builder ao entrar em Add, entao libera aqui mesmo sem ter
      // construido nada.
      AControlBuilder.DiscardReferences;
      (AControlBuilder as TObject).Free;
      Exit;
    end;

    {$IFDEF FPC}specialize{$ENDIF} SetupControlBuilderForGridModeOrFreeBuilder<TBuild>(AControlBuilder, Cell, HasCell);
    Control := {$IFDEF FPC}specialize{$ENDIF} CreateControl<TBuild>(AControlBuilder);
  end
  else
  begin
    Control := {$IFDEF FPC}specialize{$ENDIF} CreateControl<TBuild>(AControlBuilder);
  end;

  // In a grid cell the default size was already taken into account when the
  // cell rect was computed (and must not undo a stretched dimension);
  // applying it again here would resize the control after it was placed.
  if HasCell then
    PlaceControlInGridCell(Control as TControl, Cell)
  else
    ApplyDefaultControlSize(Control as TControl);

  Registry.AddComponent(Control as TControl, (Control as TControl).Name);
  FOwnControls.Add(Control as TControl);

  // caso especial: TTabSheet / TPageControl
  {$IFDEF FRAMEWORK_FMX}
  if (Control is TTabItem) and (CurrentLevel.Parent is TTabControl) then
  begin
    TTabItem(Control).Parent := TTabControl(CurrentLevel.Parent);
  end;
  {$ELSE}
  if (TControl(Control) is TTabSheet) and (CurrentLevel.Parent is TPageControl) then
  begin
    {$IFNDEF FPC}TTabSheet(Control).Parent := nil;{$ENDIF}
    TTabSheet(Control).PageControl := TPageControl(CurrentLevel.Parent);
  end;
  {$ENDIF}

  for Level in FLevelStack do
    if not Level.GroupName.IsEmpty then
      AddToGroups(Control as TControl, [Level.GroupName]);

  AddToGroups(Control as TControl, AGroups);

  MoveTopLeftAfterControl(Control as TControl);
end;

procedure TControlCreator.ApplyDefaultControlSize(AControl: TControl);
begin
  // ATENÇÃO: isto roda incondicionalmente, depois de Build, e sobrescreve
  // até um Height/Width explícito no builder da instância (ver
  // TestSetControlHeight - esse comportamento já é assim de propósito, não
  // é bug). Por consequência, também vence um SetDefaultProp(..., 'Height'
  // ou 'Width', ...) para a mesma propriedade - SetControlHeight/
  // SetControlWidth "força" o valor pra tudo sem exceção, enquanto
  // SetDefaultProp só preenche o que ainda não foi setado; combinar os
  // dois pra a mesma propriedade não faz muito sentido, mas se acontecer,
  // SetControlHeight/SetControlWidth ganham.
  {$IFDEF FRAMEWORK_FMX}
  if CurrentLevel.ControlHeight.HasValue then
    AControl.Height := CurrentLevel.ControlHeight.Value;
  if CurrentLevel.ControlWidth.HasValue then
    AControl.Width := CurrentLevel.ControlWidth.Value;
  {$ELSE}
  if CurrentLevel.ControlHeight.HasValue then
    AControl.Height := Trunc(CurrentLevel.ControlHeight.Value);
  if CurrentLevel.ControlWidth.HasValue then
    AControl.Width := Trunc(CurrentLevel.ControlWidth.Value);
  {$ENDIF}
end;

procedure TControlCreator.PlaceControlInGridCell(AControl: TControl;
  const ACell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF});
var
  R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  Strech: TCellStrech;
begin
  // Positions the built control in its cell from the size it actually has.
  // That matters when the builder had no size for a dimension (the control
  // kept its own, unknown until it was built), and when the control didn't
  // take the size it was given. A stretched dimension is left as it is.
  Strech := CurrentLevel.GridMode.CellStrech;
  R := CurrentLevel.GridMode.AdjustRectForCellLayout(ACell, AControl.Width, AControl.Height);
  {$IFDEF FRAMEWORK_FMX}
  if not (csHorizontal in Strech) then
    AControl.Position.X := R.Left;
  if not (csVertical in Strech) then
    AControl.Position.Y := R.Top;
  {$ELSE}
  if not (csHorizontal in Strech) then
    AControl.Left := R.Left;
  if not (csVertical in Strech) then
    AControl.Top := R.Top;
  {$ENDIF}
end;

procedure TControlCreator.MoveFlowPastRect(
  const ARect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF});
begin
  // Makes sure what comes next on the current level starts past ARect: to
  // its right on this line (horizontal), below it in this column (vertical),
  // and past it after a Break. Used for the area of a finished grid.
  if CurrentLevel.Direction = cpdHorizontal then
  begin
    CurrentLevel.CurrentLeft :=
      Max(CurrentLevel.CurrentLeft, ARect.Right + CurrentLevel.HorizontalSpace);
    CurrentLevel.MaxControlHeight := Max(CurrentLevel.MaxControlHeight,
      ARect.Bottom - CurrentLevel.CurrentTop + CurrentLevel.VerticalSpace);
  end;

  if CurrentLevel.Direction = cpdVertical then
  begin
    CurrentLevel.CurrentTop :=
      Max(CurrentLevel.CurrentTop, ARect.Bottom + CurrentLevel.VerticalSpace);
    CurrentLevel.MaxControlWidth := Max(CurrentLevel.MaxControlWidth,
      ARect.Right - CurrentLevel.CurrentLeft + CurrentLevel.HorizontalSpace);
  end;
end;

function TControlCreator.CanAddToGrid: Boolean;
var
  R, C: Integer;
begin
  if CurrentLevel.GridMode.IsCellFree(
    CurrentLevel.GridMode.CurrentRow,
    CurrentLevel.GridMode.CurrentCol
  ) then
  begin
    Result := True;
    Exit;
  end;

  if ((CurrentLevel.GridMode.Direction = gfdRowFirst) and (gaeRows in CurrentLevel.GridMode.AutoExpand))
     or
     ((CurrentLevel.GridMode.Direction = gfdColFirst) and (gaeCols in CurrentLevel.GridMode.AutoExpand)) then
  begin
    Result := True;
    Exit;
  end;

  Result := CurrentLevel.GridMode.PeekNext(R, C);
end;

function TControlCreatorHelper.Add(AControlBuilder: TControlBuilder): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(AControlBuilder);
end;

function TControlCreatorHelper.Add(AClass: TControlClass;
  const AName: string=''): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(TControlBuilder.Create(AClass, AName));
end;

function TControlCreatorHelper.Add(AClass: TControlClass; const AName: string;
  out Reference): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(TControlBuilder.Create(AClass, AName, Reference));
end;

function TControlCreatorHelper.Add(AClass: TControlClass;
  out Reference): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(TControlBuilder.Create(AClass, Reference));
end;

function TControlCreatorHelper.Add(AClass: TControlClass; const AName: string;
  AProc: TControlSetupProcObj): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(TControlBuilder.Create(AClass, AName).Setup(AProc));
end;

function TControlCreatorHelper.Add(AClass: TControlClass; const AName: string;
  out Reference; AProc: TControlSetupProcObj): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(TControlBuilder.Create(AClass, AName, Reference).Setup(AProc));
end;

function TControlCreatorHelper.Add(AClass: TControlClass; out Reference;
  AProc: TControlSetupProcObj): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TControl>(TControlBuilder.Create(AClass, Reference).Setup(AProc));
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.Add<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} Add<TBuild>(AControlBuilder, []);
end;

procedure TControlCreator.AddToGroups(AControl: TControl;
  const AGroups: array of string);
var
  Group: string;
  List: TControlList;
begin
  for Group in AGroups do
  begin
    if not FGroups.TryGetValue(Group, List) then
    begin
      List := TControlList.Create;
      FGroups.Add(Group, List);
    end;
    List.Add(AControl);
  end;
end;

function TControlCreatorHelper.CenterControlsHorizontally(const AControlNames,
  AReferenceGroup: array of string): TControlCreator;
var
  RefBounds: TControlGroupBounds;
  TargetBounds: TControlGroupBounds;
  RefCenterX, TargetCenterX, DeltaX: Single;
begin
  Result := Self;

  RefBounds := GetControlsBounds(AReferenceGroup);
  TargetBounds := GetControlsBounds(AControlNames);

  RefCenterX := RefBounds.Left + (RefBounds.Width / 2);
  TargetCenterX := TargetBounds.Left + (TargetBounds.Width / 2);

  DeltaX := RefCenterX - TargetCenterX;
  MoveControls(AControlNames, DeltaX, 0);
end;

function TControlCreatorHelper.AlignControlsRight(const AControlNames,
  AReferenceGroup: array of string; const ARightPadding: Single = 0): TControlCreator;
var
  RefBounds: TControlGroupBounds;
  GroupBounds: TControlGroupBounds;
  DeltaX: Single;
begin
  Result := Self;

  RefBounds := GetControlsBounds(AReferenceGroup);
  GroupBounds := GetControlsBounds(AControlNames);

  DeltaX := (RefBounds.Left + RefBounds.Width)
    - GroupBounds.Width
    - GroupBounds.Left
    - ARightPadding;

  MoveControls(AControlNames, DeltaX, 0);
end;

{ TControlCreatorSiblingSubLevelOptions }

class function TControlCreatorSiblingSubLevelOptions.Create: TControlCreatorSiblingSubLevelOptions;
begin
  Result.Direction := cpdHorizontal;
  Result.HasDirection := False;
  Result.GroupName := '';
  Result.Break := False;
end;

function TControlCreatorSiblingSubLevelOptions.WithDirection(
  ADirection: TControlCreatorDirection): TControlCreatorSiblingSubLevelOptions;
begin
  Result := Self;
  Result.Direction := ADirection;
  Result.HasDirection := True;
end;

function TControlCreatorSiblingSubLevelOptions.WithGroup(
  const AGroupName: string): TControlCreatorSiblingSubLevelOptions;
begin
  Result := Self;
  Result.GroupName := AGroupName;
end;

function TControlCreatorSiblingSubLevelOptions.WithBreak(
  ABreak: Boolean): TControlCreatorSiblingSubLevelOptions;
begin
  Result := Self;
  Result.Break := ABreak;
end;

function TControlCreatorHelper.SubLevel(AGroupName: string): TControlCreator;
var
  R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
begin
  Result := Self;

  if CurrentLevel.GridMode.Active then
  begin
    CurrentLevel.GridMode.CalcCellRectAbsolute(
      CurrentLevel.GridMode.NextRow, CurrentLevel.GridMode.NextCol,
      1, 1,
      Self.CurrentLevel.HorizontalSpace, Self.CurrentLevel.VerticalSpace,
      R
    );

    FLevelStack.Add(CurrentLevel.Clone);
    CurrentLevel.InitialTop := R.top;
    CurrentLevel.InitialLeft := R.Left;
    CurrentLevel.CurrentTop := R.top;
    CurrentLevel.CurrentLeft := R.Left;
    CurrentLevel.MaxControlHeight := 0;
    CurrentLevel.MaxControlWidth := 0;
  end
  else
  begin
    FLevelStack.Add(CurrentLevel.Clone);
    CurrentLevel.InitialTop := CurrentLevel.CurrentTop;
    CurrentLevel.InitialLeft := CurrentLevel.CurrentLeft;
    CurrentLevel.MaxControlHeight := 0;
    CurrentLevel.MaxControlWidth := 0;
  end;

  if not AGroupName.IsEmpty then
    CurrentLevel.GroupName := AGroupName;
end;

function TControlCreatorHelper.SubLevel(
  ADirection: TControlCreatorDirection; AGroupName: string): TControlCreator;
begin
  Result := SubLevel(AGroupName);
  SetDirection(ADirection);
end;

function TControlCreatorHelper.SiblingSubLevel(ADirection: TControlCreatorDirection;
  ABreak: Boolean): TControlCreator;
begin
  Result := SiblingSubLevel(ADirection, '', ABreak);
end;

function TControlCreatorHelper.SiblingSubLevelWithBreak(
  ADirection: TControlCreatorDirection;
  AGroupName: string): TControlCreator;
begin
  Result := SiblingSubLevel(ADirection, AGroupName, True);
end;

function TControlCreatorHelper.SiblingSubLevelWithBreak(
  AGroupName: string): TControlCreator;
begin
  Result := SiblingSubLevel(AGroupName, True);
end;

function TControlCreatorHelper.SiblingSubLevel(ABreak: Boolean): TControlCreator;
begin
  Result := SiblingSubLevel('', ABreak);
end;

function TControlCreatorHelper.BreakLine(AIncTop: Single): TControlCreator;
begin
  Result := Self;
  Self.BreakLine;
  IncTop(AIncTop);
end;

destructor TControlCreator.Destroy;
var
  GroupList: TControlList;
begin
  for GroupList in FGroups.Values do
    GroupList.Free;
  FGroups.Free;
  FLevelStack.Free;
  FOwnControls.Free;
  inherited;
end;

function TControlCreatorHelper.SuperLevel: TControlCreator;
var
  SubL, SuperL: TControlCreatorLevel;
  Bounds: TControlGroupBounds;
  R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  Row, Col, RowSpan, ColSpan: Integer;

  function GetSubLevelBounds: TControlGroupBounds;
  begin
    if (SubL.Parent = SuperL.Parent) then
      Result := GetGroupBounds(SubL.GroupName)
    else
    begin
      {$IFNDEF FRAMEWORK_FMX}
      if (SubL.Parent is TPanel) and TPanel(SubL.Parent).AutoSize then
      begin
        SubL.Parent.HandleNeeded;
        SubL.Parent.Invalidate;
        SubL.Parent.Update;
      end;
      {$ENDIF}

      Result.Reset;
      Result.Include(SubL.Parent);
    end;
  end;

begin
  if FLevelStack.Count <= 1 then
    raise Exception.Create('SuperLevel chamado no nível raiz');

  SubL := FLevelStack.Last;
  SuperL := FLevelStack[FLevelStack.Count - 2];

  if SuperL.GridMode.Active then
  begin
    if (SubL.Parent = SuperL.Parent) then  // sublevel sem container
    begin
      if CurrentLevel.Direction = cpdHorizontal then
        SuperL.GridMode.Direction := gfdRowFirst
      else
        SuperL.GridMode.Direction := gfdColFirst;

      RowSpan := SuperL.GridMode.GetRowSpanForFill;
      ColSpan := SuperL.GridMode.GetColSpanForFill;

      if SuperL.GridMode.Step(RowSpan, ColSpan, Row, Col) then
      begin
        if SuperL.GridMode.CalcCellRectAbsolute(
          SuperL.GridMode.CurrentRow,
          SuperL.GridMode.CurrentCol,
          RowSpan,
          ColSpan,
          SuperL.HorizontalSpace,
          SuperL.VerticalSpace,
          R
        ) then
        begin
          // move o cursor para depois da célula
          MoveTopLeftAfterRect(R,
            {$IFDEF FRAMEWORK_FMX} TAlignLayout.None {$ELSE} alNone {$ENDIF});
        end;
      end;
    end
    else   // sublevel com container
    begin
      RowSpan := SuperL.GridMode.GetRowSpanForFill;
      ColSpan := SuperL.GridMode.GetColSpanForFill;

      if SuperL.GridMode.CalcCellRectAbsolute(
          SuperL.GridMode.CurrentRow,
          SuperL.GridMode.CurrentCol,
          RowSpan,
          ColSpan,
          SuperL.HorizontalSpace,
          SuperL.VerticalSpace,
          R
        ) then
        begin
          // move o cursor para depois da célula
          MoveTopLeftAfterRect(R,
            {$IFDEF FRAMEWORK_FMX} TAlignLayout.None {$ELSE} alNone {$ENDIF});
        end;
    end;
  end
  else
  begin
    // Comportamento antigo (não-grid): usa bounds reais dos controles
    if FGroups.ContainsKey(SubL.GroupName) then
    begin
      Bounds := GetSubLevelBounds;

      case SuperL.Direction of
        cpdHorizontal:
          begin
            SuperL.CurrentLeft := Bounds.Right + SuperL.HorizontalSpace;
            SuperL.MaxControlHeight :=
              Max(SuperL.MaxControlHeight, Bounds.Height + SuperL.VerticalSpace);
          end;
        cpdVertical:
          begin
            SuperL.CurrentTop := Bounds.Bottom + SuperL.VerticalSpace;
            SuperL.MaxControlWidth :=
              Max(SuperL.MaxControlWidth, Bounds.Width + SuperL.HorizontalSpace);
          end;
      end;
    end;

    // só move o top/left se existir o GroupName do level,
    // ou seja foi inserido pelo menos 1 controle

    if FGroups.ContainsKey(SuperL.GroupName) then
      MoveTopLeftAfterBound(GetGroupBounds(SuperL.GroupName));
  end;

  FLevelStack.Delete(FLevelStack.Count - 1); // remove nível atual
  Result := Self;
end;

function TControlCreatorHelper.RecalcParentHeight(AExtraHeight: Single): TControlCreator;
begin
  Result := Self;
  {$IFDEF FRAMEWORK_FMX}
  CurrentLevel.Parent.Height :=
    GetControlsBounds([CurrentLevel.GroupName]).Bottom
    + AExtraHeight;
  {$ELSE}
  // The controls' coordinates are relative to the parent's client area, so
  // that is what has to fit them. Height includes a form's caption and
  // borders on the VCL (on the LCL a form's Height is already its client
  // height), and a panel's window border (BorderStyle = bsSingle) on both.
  CurrentLevel.Parent.ClientHeight := Trunc(
    GetControlsBounds([CurrentLevel.GroupName]).Bottom
    + AExtraHeight
  );
  {$ENDIF}
end;

function TControlCreatorHelper.RecalcParentSize(AExtraHeight,
  AExtraWidth: Single): TControlCreator;
begin
  Result := Self;
  RecalcParentHeight(AExtraHeight);
  RecalcParentWidth(AExtraWidth);
end;

function TControlCreatorHelper.RecalcParentWidth(
  AExtraWidth: Single): TControlCreator;
begin
  Result := Self;
  {$IFDEF FRAMEWORK_FMX}
  CurrentLevel.Parent.Width :=
    GetControlsBounds([CurrentLevel.GroupName]).Right
    + AExtraWidth;
  {$ELSE}
  // Client size, see RecalcParentHeight.
  CurrentLevel.Parent.ClientWidth := Trunc(
    GetControlsBounds([CurrentLevel.GroupName]).Right
    + AExtraWidth
  );
  {$ENDIF}
end;

function TControlCreatorHelper.CopyHeight(const AControlNames,
  AReferenceGroup: array of string): TControlCreator;
var
  RefBounds: TControlGroupBounds;
  Name: string;
  Ctrl: TControl;
begin
  Result := Self;

  if (Length(AControlNames) = 0) or (Length(AReferenceGroup) = 0) then
    Exit;

  // calcula o bounds dos controles de referência
  RefBounds := GetControlsBounds(AReferenceGroup);

  for Name in AControlNames do
  begin
    if not Registry.NamedComponents.TryGetValue(Name, TComponent(Ctrl)) then
      raise Exception.CreateFmt('Controle "%s" não encontrado.', [Name]);

    {$IFDEF FRAMEWORK_FMX}
    Ctrl.Height := RefBounds.Height;
    {$ELSE}
    Ctrl.Height := Round(RefBounds.Height);
    {$ENDIF}
  end;
end;

function TControlCreatorHelper.CopyWidth(const AControlNames,
  AReferenceGroup: array of string): TControlCreator;
var
  RefBounds: TControlGroupBounds;
  Name: string;
  Ctrl: TControl;
begin
  Result := Self;

  if (Length(AControlNames) = 0) or (Length(AReferenceGroup) = 0) then
    Exit;

  // calcula o bounds dos controles de referência
  RefBounds := GetControlsBounds(AReferenceGroup);

  for Name in AControlNames do
  begin
    if not Registry.NamedComponents.TryGetValue(Name, TComponent(Ctrl)) then
      raise Exception.CreateFmt('Controle "%s" não encontrado.', [Name]);

    {$IFDEF FRAMEWORK_FMX}
    Ctrl.Width := RefBounds.Width;
    {$ELSE}
    Ctrl.Width := Round(RefBounds.Width);
    {$ENDIF}
  end;
end;

function TControlCreatorHelper.CopySize(const AControlNames,
  AReferenceGroup: array of string): TControlCreator;
var
  RefBounds: TControlGroupBounds;
  Name: string;
  Ctrl: TControl;
begin
  Result := Self;

  if (Length(AControlNames) = 0) or (Length(AReferenceGroup) = 0) then
    Exit;

  // calcula o bounds dos controles de referência
  RefBounds := GetControlsBounds(AReferenceGroup);

  for Name in AControlNames do
  begin
    if not Registry.NamedComponents.TryGetValue(Name, TComponent(Ctrl)) then
      raise Exception.CreateFmt('Controle "%s" não encontrado.', [Name]);

    {$IFDEF FRAMEWORK_FMX}
    Ctrl.Width  := RefBounds.Width;
    Ctrl.Height := RefBounds.Height;
    {$ELSE}
    Ctrl.Width  := Round(RefBounds.Width);
    Ctrl.Height := Round(RefBounds.Height);
    {$ENDIF}
  end;
end;

function TControlCreatorHelper.ReturnCurrentLevel(var ACurrentLevel:
  TControlCreatorLevel): TControlCreator;
begin
  Result := Self;
  ACurrentLevel := Self.CurrentLevel;
end;

function TControlCreatorHelper.ReturnLastControl(out AControl: TControl): TControlCreator;
begin
  Result := Self;
  AControl := nil;
  if Self.Controls.Count > 0 then
    AControl := Self.Controls.Last;
end;

function TControlCreator.GetNamedControl(const AName: string): TControl;
begin
  if not Registry.NamedComponents.TryGetValue(AName, TComponent(Result)) then
    Result := nil;
end;

function TControlCreatorHelper.IncLeft(AIncLeft: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.CurrentLeft := CurrentLevel.CurrentLeft + AIncLeft;
end;

function TControlCreatorHelper.IncTop(AIncTop: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.CurrentTop := CurrentLevel.CurrentTop + AIncTop;
end;

function TControlCreatorHelper.IncTopLeft(AIncTop,
  AIncLeft: Single): TControlCreator;
begin
  Result := Self;
  IncTop(AIncTop);
  IncLeft(AIncLeft);
end;

function TControlCreator.GetComponentRegistry: TComponentRegistry;
begin
  Result := FRegistryContextHandle.GetRegistry;
end;

function TControlCreator.GetContentWidth: Single;
begin
  Result := GetGroupBounds(FLevelStack.First.GroupName).Width;
end;

function TControlCreator.GetControl(const AName: string): TControl;
begin
  Result := Registry.GetControl(AName);
end;

{$IFDEF FPC}generic{$ENDIF}
function TControlCreator.GetControl<T>(const AName: string): T;
begin
  Result := Registry.{$IFDEF FPC}specialize{$ENDIF}GetControl<T>(AName);
end;

function TControlCreator.GetControls: TControlList;
var
  I: Integer;
begin
  // Remove referências a controles já destruídos (removidos do Registry
  // por notificação de free), evitando devolver ponteiros obsoletos, e
  // restringe o resultado aos controles criados por ESTE creator (e não
  // por outros creators que compartilhem o mesmo contexto de registry).
  for I := FOwnControls.Count - 1 downto 0 do
    if Registry.Controls.IndexOf(FOwnControls[I]) < 0 then
      FOwnControls.Delete(I);

  Result := FOwnControls;
end;

function TControlCreator.GetControlsBounds(
  AControlsNames: array of string): TControlGroupBounds;
var
  I: Integer;
  Name: string;
  Control: TControl;
  Group: TControlList;
  NamesStr: string;
begin
  Result.Reset;

  for I := Low(AControlsNames) to High(AControlsNames) do
  begin
    Name := AControlsNames[I];

    if Registry.NamedComponents.TryGetValue(Name, TComponent(Control)) then
      Result.Include(Control)
    else
      if FGroups.TryGetValue(Name, Group) then
        for Control in Group do
          Result.Include(Control);
  end;

  if Result.Left > Result.Right then
  begin
    NamesStr := '';
    for I := Low(AControlsNames) to High(AControlsNames) do
    begin
      if I > Low(AControlsNames) then
        NamesStr := NamesStr + ', ';
      NamesStr := NamesStr + AControlsNames[I];
    end;

    raise Exception.CreateFmt(
      'Nenhum controle encontrado para calcular os limites (bounds) do(s) nome(s)/grupo(s) "%s".',
      [NamesStr]);
  end;
end;

function TControlCreator.GetCurrentLevel: TControlCreatorLevel;
begin
  Result := FLevelStack.Last;
end;

function TControlCreator.GetFContentHeight: Single;
begin
  Result := GetGroupBounds(FLevelStack.First.GroupName).Height;
end;

function TControlCreator.GetGroupBounds(
  const AGroupName: string): TControlGroupBounds;
var
  Control: TControl;
begin
  if not FGroups.ContainsKey(AGroupName) then
    raise Exception.CreateFmt('Grupo "%s" não encontrado.', [AGroupName]);

  Result.Reset;

  for Control in FGroups[AGroupName] do
    Result.Include(Control);
end;

function TControlCreator.GetItem(const AName: string): TControl;
begin
  Result := Self.GetControl(AName);
end;

function TControlCreatorHelper.MoveControls(const AControl: TControl;
  const ADX, ADY: Single): TControlCreator;
var
    L, T: Single;
begin
  Result := Self;

  {$IFDEF FRAMEWORK_FMX}
  L := AControl.Position.X;
  T := AControl.Position.Y;
  {$ELSE}
  L := AControl.Left;
  T := AControl.Top;
  {$ENDIF}

  L := L + ADX;
  T := T + ADY;

  {$IFDEF FRAMEWORK_FMX}
  AControl.Position.X := L;
  AControl.Position.Y := T;
  {$ELSE}
  AControl.Left := Round(L);
  AControl.Top := Round(T);
  {$ENDIF}
end;

function TControlCreatorHelper.MoveControls(const AControlNames: array of string;
  const ADX, ADY: Single): TControlCreator;
var
  Name: string;
  Ctrl: TControl;
begin
  Result := Self;

  for Name in AControlNames do
  begin
    if not Registry.NamedComponents.TryGetValue(Name, TComponent(Ctrl)) then
      raise Exception.CreateFmt('Controle "%s" não encontrado.', [Name]);

    MoveControls(Ctrl, ADX, ADY);
  end;
end;

procedure TControlCreator.MoveTopLeftAfterBound(ABounds: TControlGroupBounds);
begin
  if CurrentLevel.Direction = cpdHorizontal then
  begin
    CurrentLevel.CurrentLeft := CurrentLevel.CurrentLeft
      + ABounds.Width
      + CurrentLevel.HorizontalSpace;
    CurrentLevel.MaxControlHeight :=
      Max(CurrentLevel.MaxControlHeight, ABounds.Height + CurrentLevel.VerticalSpace);
  end;

  if CurrentLevel.Direction = cpdVertical then
  begin
    CurrentLevel.CurrentTop := CurrentLevel.CurrentTop
      + ABounds.Height
      + CurrentLevel.VerticalSpace;
    CurrentLevel.MaxControlWidth :=
      Max(CurrentLevel.MaxControlWidth, ABounds.Width + CurrentLevel.HorizontalSpace);
  end;
end;

procedure TControlCreator.MoveTopLeftAfterRect(
  const ARect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  AAlign: {$IFDEF FRAMEWORK_FMX}TAlignLayout{$ELSE}TAlign{$ENDIF}
);
var
  W, H: Single;
  {$IFDEF FRAMEWORK_FMX}
  AlignNone, AlignTop, AlignLeft: TAlignLayout;
  {$ELSE}
  AlignNone, AlignTop, AlignLeft: TAlign;
  {$ENDIF}
begin
  {$IFDEF FRAMEWORK_FMX}
  AlignNone := TAlignLayout.None;
  AlignTop  := TAlignLayout.Top;
  AlignLeft := TAlignLayout.Left;
  {$ELSE}
  AlignNone := alNone;
  AlignTop  := alTop;
  AlignLeft := alLeft;
  {$ENDIF}

  W := ARect.Width;
  H := ARect.Height;

  if AAlign = AlignNone then
  begin
    if CurrentLevel.Direction = cpdHorizontal then
    begin
      CurrentLevel.CurrentLeft := CurrentLevel.CurrentLeft
        + W
        + CurrentLevel.HorizontalSpace;
      CurrentLevel.MaxControlHeight :=
        Max(CurrentLevel.MaxControlHeight, H + CurrentLevel.VerticalSpace);
    end;

    if CurrentLevel.Direction = cpdVertical then
    begin
      CurrentLevel.CurrentTop := CurrentLevel.CurrentTop
        + H
        + CurrentLevel.VerticalSpace;
      CurrentLevel.MaxControlWidth :=
        Max(CurrentLevel.MaxControlWidth, W + CurrentLevel.HorizontalSpace);
    end;
  end;

  if AAlign = AlignTop then
    CurrentLevel.CurrentTop := CurrentLevel.CurrentTop
      + H
      + CurrentLevel.VerticalSpace;

  if AAlign = AlignLeft then
    SetTopLeft(
      CurrentLevel.CurrentTop,
      CurrentLevel.CurrentLeft + W + CurrentLevel.HorizontalSpace
    );
end;

procedure TControlCreator.MoveTopLeftAfterControl(AControl: TControl);
var
  R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
begin
  {$IFDEF FRAMEWORK_FMX}
  R := RectF(0, 0, AControl.Width, AControl.Height);
  {$ELSE}
  R := Rect(0, 0, AControl.Width, AControl.Height);
  {$ENDIF}

  MoveTopLeftAfterRect(R, AControl.Align);
end;

function TControlCreatorHelper.SiblingSubLevel(ADirection: TControlCreatorDirection;
  AGroupName: string; ABreak: Boolean): TControlCreator;
begin
  Result := SuperLevel;
  if ABreak then
    BreakByDirection;
  SubLevel(ADirection, AGroupName);
end;

function TControlCreatorHelper.SiblingSubLevel(AGroupName: string;
  ABreak: Boolean): TControlCreator;
begin
  Result := SuperLevel;
  if ABreak then
    BreakByDirection;
  SubLevel(AGroupName);
end;

function TControlCreatorHelper.SiblingSubLevel(
  const AOptions: TControlCreatorSiblingSubLevelOptions): TControlCreator;
begin
  if AOptions.HasDirection then
    Result := SiblingSubLevel(AOptions.Direction, AOptions.GroupName, AOptions.Break)
  else
    Result := SiblingSubLevel(AOptions.GroupName, AOptions.Break);
end;

function TControlCreatorHelper.SetControlHeight(AHeight: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.ControlHeight := AHeight;
end;

function TControlCreatorHelper.SetControlWidth(AWidth: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.ControlWidth := AWidth;
end;

function TControlCreatorHelper.SetControlWidthAndHeight(AWidth,
  AHeight: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.ControlHeight := AHeight;
  CurrentLevel.ControlWidth := AWidth;
end;

function TControlCreatorHelper.UnsetControlHeight: TControlCreator;
begin
  Result := Self;
  CurrentLevel.ControlHeight := TOptionalSingle.None;
end;

function TControlCreatorHelper.UnsetControlWidth: TControlCreator;
begin
  Result := Self;
  CurrentLevel.ControlWidth := TOptionalSingle.None;
end;

function TControlCreatorHelper.UnsetControlWidthAndHeight: TControlCreator;
begin
  Result := Self;
  CurrentLevel.ControlHeight := TOptionalSingle.None;
  CurrentLevel.ControlWidth := TOptionalSingle.None;
end;

function TControlCreatorHelper.SetDefaultProp(AClass: TClass;
  const APropName: string; const AValue: TValue): TControlCreator;
var
  DefaultProp: TControlCreatorDefaultProp;
begin
  Result := Self;
  DefaultProp.TargetClass := AClass;
  // Não usa TPropertyValue.Create<TValue>(...) aqui: o genérico faz
  // TValue.From<E>(AValue), e com E=TValue isso embrulharia o TValue já
  // pronto dentro de outro TValue (tipo "TValue de TValue"), quebrando o
  // SetPropValue em ApplyPropPath. AValue já é o TValue final, então é
  // atribuição direta.
  DefaultProp.Prop.PropName := APropName;
  DefaultProp.Prop.Value := AValue;
  CurrentLevel.DefaultProps.Add(DefaultProp);
end;

function TControlCreatorHelper.UnsetDefaultProps(AClass: TClass): TControlCreator;
var
  I: Integer;
begin
  Result := Self;
  for I := CurrentLevel.DefaultProps.Count - 1 downto 0 do
    if CurrentLevel.DefaultProps[I].TargetClass = AClass then
      CurrentLevel.DefaultProps.Delete(I);
end;

function TControlCreatorHelper.UnsetDefaultProp(AClass: TClass;
  const APropName: string): TControlCreator;
var
  I: Integer;
begin
  Result := Self;
  for I := CurrentLevel.DefaultProps.Count - 1 downto 0 do
    if (CurrentLevel.DefaultProps[I].TargetClass = AClass)
      and SameText(CurrentLevel.DefaultProps[I].Prop.PropName, APropName) then
      CurrentLevel.DefaultProps.Delete(I);
end;

function TControlCreatorHelper.SetDefaultHeight(AHeight: Single): TControlCreator;
begin
  // Replaces an earlier one, so UnsetDefaultHeight removes it in one go.
  UnsetDefaultProp(TControl, 'Height');
  {$IFDEF FRAMEWORK_FMX}
  Result := SetDefaultProp(TControl, 'Height', TValue.From<Single>(AHeight));
  {$ELSE}
  Result := SetDefaultProp(TControl, 'Height', Trunc(AHeight));
  {$ENDIF}
end;

function TControlCreatorHelper.SetDefaultWidth(AWidth: Single): TControlCreator;
begin
  UnsetDefaultProp(TControl, 'Width');
  {$IFDEF FRAMEWORK_FMX}
  Result := SetDefaultProp(TControl, 'Width', TValue.From<Single>(AWidth));
  {$ELSE}
  Result := SetDefaultProp(TControl, 'Width', Trunc(AWidth));
  {$ENDIF}
end;

function TControlCreatorHelper.SetDefaultWidthAndHeight(AWidth,
  AHeight: Single): TControlCreator;
begin
  SetDefaultWidth(AWidth);
  Result := SetDefaultHeight(AHeight);
end;

function TControlCreatorHelper.UnsetDefaultHeight: TControlCreator;
begin
  Result := UnsetDefaultProp(TControl, 'Height');
end;

function TControlCreatorHelper.UnsetDefaultWidth: TControlCreator;
begin
  Result := UnsetDefaultProp(TControl, 'Width');
end;

function TControlCreatorHelper.UnsetDefaultWidthAndHeight: TControlCreator;
begin
  UnsetDefaultWidth;
  Result := UnsetDefaultHeight;
end;

function TControlCreatorHelper.FindDefaultSize(AClass: TClass;
  const APropName: string; out ASize: Single): Boolean;
var
  K, Best, Distance, BestDistance: Integer;
  Value: TValue;
begin
  ASize := 0;
  Best := -1;
  BestDistance := MaxInt;
  // Same rule as ApplyDefaultProps: the closest class wins, and on a tie
  // the last one registered (<=, in registration order).
  for K := 0 to CurrentLevel.DefaultProps.Count - 1 do
  begin
    if not SameText(CurrentLevel.DefaultProps[K].Prop.PropName, APropName) then
      Continue;
    if not AClass.InheritsFrom(CurrentLevel.DefaultProps[K].TargetClass) then
      Continue;
    Distance := ClassDistance(AClass, CurrentLevel.DefaultProps[K].TargetClass);
    if Distance <= BestDistance then
    begin
      Best := K;
      BestDistance := Distance;
    end;
  end;
  Result := Best >= 0;
  if not Result then
    Exit;

  Value := CurrentLevel.DefaultProps[Best].Prop.Value;
  if Value.Kind = tkFloat then
    ASize := Value.AsExtended
  else if Value.Kind in [tkInteger, tkInt64] then
    ASize := Value.AsInt64
  else
    Result := False; // not a number: left to SetPropValue, which reports it
end;

function TControlCreatorHelper.GridInit(ARows, ACols: Integer): TControlCreator;
var
  OuterControlWidth, OuterControlHeight: TOptionalSingle;
begin
  Result := Self;
  // The grid lives in a level of its own, an implementation detail: the
  // default control size set on the level the grid is opened from still
  // applies to the grid's controls (a plain SubLevel starts without one).
  OuterControlWidth := CurrentLevel.ControlWidth;
  OuterControlHeight := CurrentLevel.ControlHeight;
  SubLevel;
  CurrentLevel.ControlWidth := OuterControlWidth;
  CurrentLevel.ControlHeight := OuterControlHeight;
  CurrentLevel.GridMode.Activate(
    ARows,
    ACols,
    CurrentLevel.CurrentLeft,
    CurrentLevel.CurrentTop
  );
end;

function TControlCreatorHelper.GridCellSpan(ACellSpan: Integer): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.ResetSpans;

  if CurrentLevel.Direction = cpdHorizontal then
    CurrentLevel.GridMode.ColSpan := ACellSpan
  else
    CurrentLevel.GridMode.RowSpan := ACellSpan;
end;

function TControlCreatorHelper.GridRowSpan(ARowSpan: Integer): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.RowSpan := ARowSpan;
end;

function TControlCreatorHelper.GridColSpan(AColSpan: Integer): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.ColSpan := AColSpan;
end;

function TControlCreatorHelper.GridSetCellWidthAndHeight(AWidth,
  AHeight: Integer): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.CellWidth := AWidth;
  CurrentLevel.GridMode.CellHeight := AHeight;
end;

function TControlCreatorHelper.GridSetColWidth(ACol: Integer;
  AWidth: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.SetColWidth(ACol, AWidth);
end;

function TControlCreatorHelper.GridSetRowHeight(ARow: Integer;
  AHeight: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.SetRowHeight(ARow, AHeight);
end;

function TControlCreatorHelper.GridSetColOffset(ACol: Integer; AOffset: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.SetColOffset(ACol, AOffset);
end;

function TControlCreatorHelper.GridSetRowOffset(ARow: Integer; AOffset: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.SetRowOffset(ARow, AOffset);
end;

function TControlCreatorHelper.GridAutoExpand: TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.AutoExpand := [gaeRows, gaeCols];
end;

function TControlCreatorHelper.GridAutoExpandRows: TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.AutoExpand := [gaeRows];
end;

function TControlCreatorHelper.GridAutoExpandCols: TControlCreator;
begin
  Result := Self;
  CurrentLevel.GridMode.AutoExpand := [gaeCols];
end;

function TControlCreatorHelper.GridCellPosition(ACellPosition: TCellPosition): TControlCreator;
begin
  Result := Self;
  Self.CurrentLevel.GridMode.CellPosition := ACellPosition;
end;

function TControlCreatorHelper.GridCellNoStrech: TControlCreator;
begin
  Result := Self;
  Self.CurrentLevel.GridMode.CellStrech := [];
end;

function TControlCreatorHelper.GridCellStrechAll: TControlCreator;
begin
  Result := Self;
  Self.CurrentLevel.GridMode.CellStrech := [csVertical, csHorizontal];
end;

function TControlCreatorHelper.GridCellStrechHorizontal: TControlCreator;
begin
  Result := Self;
  Self.CurrentLevel.GridMode.CellStrech := [csHorizontal];
end;

function TControlCreatorHelper.GridCellStrechVertical: TControlCreator;
begin
  Result := Self;
  Self.CurrentLevel.GridMode.CellStrech := [csVertical];
end;

function TControlCreatorHelper.GridReturnNumberOfRows(out ARows: Integer): TControlCreator;
begin
  Result := Self;
  ARows := Self.CurrentLevel.GridMode.Rows;
end;

function TControlCreatorHelper.GridReturnNumberOfCols(out ACols: Integer): TControlCreator;
begin
  Result := Self;
  ACols := Self.CurrentLevel.GridMode.Cols;
end;

function TControlCreatorHelper.GridSkipCell: TControlCreator;
var
  Row, Col, RowSpan, ColSpan: Integer;
  R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
begin
  Result := Self;
  CurrentLevel.GridMode.ResetSpans;  // skip ira resetar qualquer configuração de span

  if CurrentLevel.Direction = cpdHorizontal then
    CurrentLevel.GridMode.Direction := gfdRowFirst
  else
    CurrentLevel.GridMode.Direction := gfdColFirst;

  if CurrentLevel.GridMode.Step(RowSpan, ColSpan, Row, Col, False) then
  begin
    if CurrentLevel.GridMode.CalcCellRectAbsolute(
      Row, Col, 1, 1,
      CurrentLevel.HorizontalSpace,
      CurrentLevel.VerticalSpace,
      R) then
    begin
      // atualiza a posição corrente do builder
      CurrentLevel.CurrentLeft := R.Left;
      CurrentLevel.CurrentTop  := R.Top;
    end;
  end;
end;

function TControlCreatorHelper.GridSkipCells(ANumCells: Integer): TControlCreator;
var
  I: Integer;
begin
  Result := Self;

  if not CurrentLevel.GridMode.Active then
    Exit;

  if ANumCells <= 0 then
    Exit;

  for I:=1 to ANumCells do
    GridSkipCell;
end;

function TControlCreatorHelper.GridGotoCell(ARow, ACol: Integer): TControlCreator;
var
  R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
begin
  Result := Self;

  if (ARow < 0) or (ARow >= CurrentLevel.GridMode.Rows) then
    raise Exception.CreateFmt('GridGotoCell: linha %d fora dos limites', [ARow]);

  if (ACol < 0) or (ACol >= CurrentLevel.GridMode.Cols) then
    raise Exception.CreateFmt('GridGotoCell: coluna %d fora dos limites', [ACol]);

  CurrentLevel.GridMode.FCurrentRow := ARow;
  CurrentLevel.GridMode.FCurrentCol := ACol;

  if CurrentLevel.GridMode.CalcCellRectAbsolute(
    ARow, ACol, 1, 1,
    CurrentLevel.HorizontalSpace,
    CurrentLevel.VerticalSpace,
    R) then
  begin
    CurrentLevel.CurrentLeft := R.Left;
    CurrentLevel.CurrentTop  := R.Top;
  end;
end;

function TControlCreatorHelper.GridFinish: TControlCreator;
var
  GridRect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  HasGridRect: Boolean;
begin
  Result := Self;
  if CurrentLevel.GridMode.Active then
  begin
    HasGridRect := CurrentLevel.GridMode.CalcOccupiedRect(
      CurrentLevel.HorizontalSpace, CurrentLevel.VerticalSpace, GridRect);
    CurrentLevel.GridMode.Inactivate;
    SuperLevel;
    // SuperLevel moves on from the bounds of the grid's controls, measured
    // from the top/left of the first one. A control that doesn't fill its
    // cell (centered, or at the bottom/right of it) made the next line start
    // over the grid's last row. What follows starts past the grid's cells.
    if HasGridRect and not CurrentLevel.GridMode.Active then
      MoveFlowPastRect(GridRect);
  end;
end;

function TControlCreatorHelper.SetDirection(
  ADirection: TControlCreatorDirection): TControlCreator;
begin
  Result := Self;
  CurrentLevel.Direction := ADirection;
end;

function TControlCreatorHelper.SetHorizontalSpace(
  AHorizontalSpace: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.HorizontalSpace := AHorizontalSpace;
end;

function TControlCreatorHelper.SetLeft(AControlName: string): TControlCreator;
var
  L: Single;
begin
  {$IFDEF FRAMEWORK_FMX}
  L := NamedControls[AControlName].Position.X;
  {$ELSE}
  L := NamedControls[AControlName].Left;
  {$ENDIF}

  Result := SetLeft(L);
end;

function TControlCreatorHelper.SetLeft(ALeft: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.CurrentLeft := ALeft;
  CurrentLevel.InitialLeft := ALeft;
  CurrentLevel.MaxControlHeight := 0;
  CurrentLevel.MaxControlWidth := 0;
end;

function TControlCreatorHelper.External(const AProc: TControlCreatorObjProc): TControlCreator;
begin
  Result := Self;
  if Assigned(AProc) then
    AProc(Self);
end;

function TControlCreatorHelper.External(const AProc: TControlCreatorProc): TControlCreator;
begin
  Result := Self;
  if Assigned(AProc) then
    AProc(Self);
end;

function TControlCreatorHelper.SetSpace(AVerticalSpace,
  AHorizontalSpace: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.VerticalSpace := AVerticalSpace;
  CurrentLevel.HorizontalSpace := AHorizontalSpace;
end;

function TControlCreatorHelper.SetTop(ATop: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.CurrentTop := ATop;
  CurrentLevel.InitialTop := ATop;
  CurrentLevel.MaxControlHeight := 0;
  CurrentLevel.MaxControlWidth := 0;
end;

function TControlCreatorHelper.SetTop(AControlName: string): TControlCreator;
var
  T: Single;
begin
  {$IFDEF FRAMEWORK_FMX}
  T := NamedControls[AControlName].Position.Y;
  {$ELSE}
  T := NamedControls[AControlName].Top;
  {$ENDIF}

  Result := SetTop(T);
end;

function TControlCreatorHelper.SetTopLeft(ATop, ALeft: Single): TControlCreator;
begin
  Result := Self;
  SetTop(ATop);
  SetLeft(ALeft);
end;

function TControlCreatorHelper.SetTopLeftNearControl(AControlName: string;
  APosition: TRelativePosition): TControlCreator;
var
  Control: TControl;
  L, T, W, H: Single;
begin
  Result := Self;

  Control := NamedControls[AControlName];

  {$IFDEF FRAMEWORK_FMX}
  L := Control.Position.X;
  T := Control.Position.Y;
  W := Control.Width;
  H := Control.Height;
  {$ELSE}
  L := Control.Left;
  T := Control.Top;
  W := Control.Width;
  H := Control.Height;
  {$ENDIF}

  SetTop(T);
  SetLeft(L);

  if APosition = rpBelow then
    SetTop(CurrentLevel.CurrentTop + H + CurrentLevel.VerticalSpace);

  if APosition = rpRight then
    SetLeft(CurrentLevel.CurrentLeft + W + CurrentLevel.HorizontalSpace);
end;

function TControlCreatorHelper.SetTopLeftNearControls(
  AControlsNames: array of string;
  APosition: TRelativePosition): TControlCreator;
var
  I: Integer;
  Ctrl: TControl;
  Bounds: TControlGroupBounds;
begin
  Result := Self;

  Bounds.Reset;

  for I := Low(AControlsNames) to High(AControlsNames) do
  begin
    Ctrl := GetNamedControl(AControlsNames[I]);
    Bounds.Include(Ctrl);
  end;

  case APosition of
    rpBelow:
      begin
        SetLeft(Bounds.Left);
        SetTop(Bounds.Bottom + CurrentLevel.VerticalSpace);
      end;
    rpRight:
      begin
        SetLeft(Bounds.Right + CurrentLevel.HorizontalSpace);
        SetTop(Bounds.Top);
      end;
  end;
end;

function TControlCreatorHelper.SetTopLeftNearGroup(const AGroupName: string;
  APosition: TRelativePosition): TControlCreator;
var
  Bounds: TControlGroupBounds;
begin
  Result := Self;

  Bounds := GetGroupBounds(AGroupName);
  SetTop(Bounds.Top);
  SetLeft(Bounds.Left);

  if APosition = rpBelow then
    SetTop(CurrentLevel.CurrentTop + Bounds.Height + CurrentLevel.VerticalSpace);

  if APosition = rpRight then
    SetLeft(CurrentLevel.CurrentLeft + Bounds.Width + CurrentLevel.HorizontalSpace);
end;

function TControlCreatorHelper.SetVerticalSpace(
  AVerticalSpace: Single): TControlCreator;
begin
  Result := Self;
  CurrentLevel.VerticalSpace := AVerticalSpace
end;

{$IFNDEF FRAMEWORK_FMX}
function TControlCreatorHelper.WithOwnerAndParent(AOwner: TComponent;
  AParent: TWinControl): TControlCreator;
begin
  Result := SetOwnerAndParent(AOwner, AParent);
end;

function TControlCreatorHelper.SetOwnerAndParent(AOwner: TComponent;
  AParent: TWinControl): TControlCreator;
begin
  Result := Self;
  FOwner := AOwner;
  CurrentLevel.Parent := AParent;
end;

{$ENDIF}

{$IFDEF FRAMEWORK_FMX}
function TControlCreatorHelper.WithOwnerAndParent(AOwner: TComponent;
  AParent: TFmxObject): TControlCreator;
begin
  Result := SetOwnerAndParent(AOwner, AParent);
end;

function TControlCreatorHelper.SetOwnerAndParent(AOwner: TComponent;
  AParent: TFmxObject): TControlCreator;
begin
  Result := Self;
  FOwner := AOwner;
  CurrentLevel.Parent := TControl(AParent);
end;
{$ENDIF}

function TControlCreatorHelper.WithParent(AParent: TWinControl): TControlCreator;
begin
  Result := SetParent(AParent);
end;

function TControlCreatorHelper.SetParent(AParent: TWinControl): TControlCreator;
begin
  Result := Self;
  CurrentLevel.Parent := AParent;
end;

{$IFDEF FPC}generic{$ENDIF}
function TControlCreatorHelper.SubLevel<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  AGroupName: string
): TControlCreator;
var
  Control: TBuild;
  OwnerToUse: TComponent;
  IsTabChild: Boolean;
  Cell: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  HasCell: Boolean;
begin
  Result := Self;

  IsTabChild := False;

  // todo: precisa rever essa checagem
  if AControlBuilder is TControlBuilder then
    IsTabChild :=
      (AControlBuilder as TControlBuilder).ObjectClass.InheritsFrom(
        {$IFDEF FRAMEWORK_FMX}TTabItem{$ELSE}TTabSheet{$ENDIF}
      ) and
      (CurrentLevel.Parent is
        {$IFDEF FRAMEWORK_FMX}TTabControl{$ELSE}TPageControl{$ENDIF}
      );

  if IsTabChild then
    OwnerToUse := CurrentLevel.Parent
  else
    OwnerToUse := FOwner;

  HasCell := False;
  if CurrentLevel.GridMode.Active then
  begin
    // Só roda aqui no caminho de grid: precisa acontecer antes do setup de
    // grid tocar Width/Height/Align/Top/Left (ver comentário em
    // Add<TBuild>). No caminho sem grid não roda aqui - Add<TBuild>,
    // chamado logo abaixo, já aplica os defaults sozinho; chamar aqui de
    // novo seria trabalho redundante (idempotente por causa do IsPropSet,
    // mas duplicado sem necessidade, percorrendo DefaultProps duas vezes
    // à toa em todo SubLevel(builder) fora do modo grid).
    {$IFDEF FPC}specialize{$ENDIF} ApplyDefaultProps<TBuild>(AControlBuilder);
    {$IFDEF FPC}specialize{$ENDIF} SetupControlBuilderForGridModeOrFreeBuilder<TBuild>(AControlBuilder, Cell, HasCell);
  end;

  // Control := specialize CreateControl<TBuild>(AControlBuilder, OwnerToUse);

  if not CurrentLevel.GridMode.Active then
  begin
    AControlBuilder.AssignReference(Control);
    {$IFDEF FPC}specialize{$ENDIF} Add<TBuild>(AControlBuilder);
  end
  else
  begin
    Control := {$IFDEF FPC}specialize{$ENDIF} CreateControl<TBuild>(AControlBuilder, OwnerToUse);
    if HasCell then
      PlaceControlInGridCell(Control as TControl, Cell);
    MoveTopLeftAfterControl(Control as TControl);
  end;

  // Checa ANTES de empilhar um novo nível (SubLevel(AGroupName) abaixo) -
  // se a checagem rodasse depois, uma falha aqui deixaria FLevelStack com
  // um nível extra e órfão (nunca teve Parent ajustado por SetParent),
  // corrompendo o estado do creator para qualquer uso subsequente.
  if not (TControl(Control) is TWinControl) then
    raise Exception.CreateFmt(
      'SubLevel espera um controle capaz de conter outros controles (%s), mas "%s" é %s.',
      ['TWinControl', TControl(Control).Name, TControl(Control).ClassName]);

  SubLevel(AGroupName);

  SetParent(
    {$IFDEF FRAMEWORK_FMX}TWinControl(Control)
    {$ELSE}TWinControl(Control)
    {$ENDIF}
  );

  SetTopLeft(0, 0);
end;

function TControlCreatorHelper.SubLevel(AControlBuilder: TControlBuilder; AGroupName: string=''): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SubLevel<TControl>(AControlBuilder, AGroupName);
end;

function TControlCreatorHelper.SubLevel(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; AGroupName: string=''): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SubLevel<TControl>(AControlBuilder, ADirection, AGroupName);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SubLevel<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  ADirection: TControlCreatorDirection; AGroupName: string): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SubLevel<TBuild>(AControlBuilder, AGroupName);
  SetDirection(ADirection);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SiblingSubLevel<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; AGroupName: string; ABreak: Boolean): TControlCreator;
begin
  Result := SuperLevel;
  if ABreak then
    BreakByDirection;

  {$IFDEF FPC}specialize{$ENDIF}
  SubLevel<TBuild>(AControlBuilder, AGroupName);
end;

function TControlCreatorHelper.SiblingSubLevel(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; ABreak: Boolean): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, ADirection, ABreak);
end;

function TControlCreatorHelper.SiblingSubLevel(AControlBuilder: TControlBuilder; ABreak: Boolean=False): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, ABreak);
end;

function TControlCreatorHelper.SiblingSubLevel(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; AGroupName: string=''; ABreak: Boolean=False): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, ADirection, AGroupName, ABreak);
end;

function TControlCreatorHelper.SiblingSubLevel(AControlBuilder: TControlBuilder; AGroupName: string=''; ABreak: Boolean=False): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, AGroupName, ABreak);
end;

{$IFDEF FPC}generic{$ENDIF}
function TControlCreatorHelper.SiblingSubLevel<TBuild>(const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>; ADirection: TControlCreatorDirection; AGroupName: string; ABreak: Boolean): TControlCreator;
begin
  Result := SuperLevel;
  if ABreak then
    BreakByDirection;
  {$IFDEF FPC}specialize{$ENDIF} SubLevel<TBuild>(AControlBuilder, ADirection, AGroupName);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SiblingSubLevel<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  ABreak: Boolean): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TBuild>(AControlBuilder, '', ABreak);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SiblingSubLevel<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  ADirection: TControlCreatorDirection; ABreak: Boolean): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TBuild>(AControlBuilder, ADirection, '', ABreak);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SiblingSubLevel<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  const AOptions: TControlCreatorSiblingSubLevelOptions): TControlCreator;
begin
  if AOptions.HasDirection then
    Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TBuild>(AControlBuilder, AOptions.Direction, AOptions.GroupName, AOptions.Break)
  else
    Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TBuild>(AControlBuilder, AOptions.GroupName, AOptions.Break);
end;

function TControlCreatorHelper.SiblingSubLevel(AControlBuilder: TControlBuilder;
  const AOptions: TControlCreatorSiblingSubLevelOptions): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, AOptions);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SiblingSubLevelWithBreak<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  ADirection: TControlCreatorDirection; AGroupName: string): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TBuild>(AControlBuilder, ADirection, AGroupName, True);
end;

function TControlCreatorHelper.SiblingSubLevelWithBreak(AControlBuilder: TControlBuilder; ADirection: TControlCreatorDirection; AGroupName: string=''): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, ADirection, AGroupName, True);
end;

function TControlCreatorHelper.SiblingSubLevelWithBreak(AControlBuilder: TControlBuilder; AGroupName: string=''): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TControl>(AControlBuilder, AGroupName, True);
end;

{$IFDEF FPC}generic{$ENDIF} function TControlCreatorHelper.SiblingSubLevelWithBreak<TBuild>(
  const AControlBuilder: {$IFDEF FPC}specialize{$ENDIF} IControlBuilder<TBuild>;
  AGroupName: string): TControlCreator;
begin
  Result := {$IFDEF FPC}specialize{$ENDIF} SiblingSubLevel<TBuild>(AControlBuilder, AGroupName, True);
end;

{ TControlGroupBounds }

function TControlGroupBounds.Height: Single;
begin
  Result := Bottom - Top;
end;

procedure TControlGroupBounds.Include(Control: TControl);
var
  L, T, W, H: Single;
begin
  if Control = nil then
    Exit;

  W := Control.Width;
  H := Control.Height;

  {$IFDEF FRAMEWORK_FMX}
  L := Control.Position.X;
  T := Control.Position.Y;
  {$ELSE}
  L := Control.Left;
  T := Control.Top;
  {$ENDIF}

  if Left > L then
    Left := L;
  if Top > T then
    Top := T;
  if Right < L + W then
    Right := L + W;
  if Bottom < T + H then
    Bottom := T + H;
end;

procedure TControlGroupBounds.Reset;
begin
  Left := MaxSingle;
  Top := MaxSingle;
  Right := -MaxSingle;
  Bottom := -MaxSingle;
end;

function TControlGroupBounds.Width: Single;
begin
  Result := Right - Left;
end;

{ TGridCellCoord }

class function TGridCellCoord.Create(ARow, ACol: Integer): TGridCellCoord;
begin
  Result.Row := ARow;
  Result.Col := ACol;
end;

{ TGridMode }

procedure TGridMode.SetCellHeight(AValue: Single);
begin
  if FCellHeight = AValue then Exit;
  FCellHeight := AValue;
end;

procedure TGridMode.SetCellPosition(AValue: TCellPosition);
begin
  if FCellPosition = AValue then Exit;
  FCellPosition := AValue;
end;

procedure TGridMode.SetCellStrech(AValue: TCellStrech);
begin
  if FCellStrech = AValue then Exit;
  FCellStrech := AValue;
end;

function TGridMode.GetNextCol: Integer;
var
  Row: Integer;
begin
  PeekNext(Row, Result);
end;

function TGridMode.GetNextRow: Integer;
var
  Col: Integer;
begin
  PeekNext(Result, Col);
end;

procedure TGridMode.SetCellWidth(AValue: Single);
begin
  if FCellWidth = AValue then Exit;
  FCellWidth := AValue;
end;

function TGridMode.PeekNext(out NextRow, NextCol: Integer): Boolean;
begin
  Result := True;

  NextRow := FCurrentRow;
  NextCol := FCurrentCol;

  case FDirection of
    gfdRowFirst:
      begin
        Inc(NextCol);
        if NextCol >= Cols then
        begin
          NextCol := 0;
          Inc(NextRow);
        end;
      end;

    gfdColFirst:
      begin
        Inc(NextRow);
        if NextRow >= Rows then
        begin
          NextRow := 0;
          Inc(NextCol);
        end;
      end;
  end;

  // fora dos limites
  if (NextRow >= Rows) or (NextCol >= Cols) then
    Result := False;
end;

procedure TGridMode.ExpandIfNeeded(ARow, ACol: Integer);
begin
  if AutoExpand = [] then
    Exit;

  case Direction of
    gfdRowFirst:
      if (gaeRows in AutoExpand) and (ARow >= (FRows - 1)) then
        Inc(FRows);
    gfdColFirst:
      if (gaeCols in AutoExpand) and (ACol >= (FCols - 1)) then
        Inc(FCols);
  end;
end;

procedure TGridMode.ExpandForSpan(ARow, ACol, ARowSpan, AColSpan: Integer);
var
  RequiredRows, RequiredCols: Integer;
begin
  if AutoExpand = [] then
    Exit;

  RequiredRows := ARow + ARowSpan;
  RequiredCols := ACol + AColSpan;

  if (gaeRows in AutoExpand) and (RequiredRows > FRows) then
    FRows := RequiredRows;

  if (gaeCols in AutoExpand) and (RequiredCols > FCols) then
    FCols := RequiredCols;
end;

function TGridMode.Next: Boolean;
var
  Row, Col: Integer;
begin
  Result := PeekNext(Row, Col);

  if not Result then
  begin
    ExpandIfNeeded(CurrentRow, CurrentCol);
    Result := PeekNext(Row, Col);
  end;

  if not Result then
    Exit;

  FCurrentRow := Row;
  FCurrentCol := Col;

  Result := True;
end;

procedure TGridMode.SetColOffset(ACol: Integer; AOffset: Single);
begin
  if not Active then
    Exit;
  FColOffsets.AddOrSetValue(ACol, AOffset);
end;

procedure TGridMode.SetColSpan(AValue: Integer);
begin
  if FColSpan = AValue then Exit;
  FColSpan := AValue;
end;

procedure TGridMode.SetDirection(AValue: TGridFillDirection);
begin
  if FDirection = AValue then Exit;
  FDirection := AValue;
end;

function TGridMode.GetRowSpanForFill: Integer;
var
  MaxSpan: Integer;
begin
  if (gaeRows in AutoExpand) then
  begin
    // com autoexpand em linhas não limita pelo tamanho atual
    if FRowSpan < 1 then
      Result := 1
    else
      Result := FRowSpan;
  end
  else
  begin
    MaxSpan := (FRows - CurrentRow);

    if FRowSpan > MaxSpan then
      Result := MaxSpan
    else if FRowSpan < 1 then
      Result := 1
    else
      Result := FRowSpan;
  end;
end;

function TGridMode.GetColOffset(ACol: Integer): Single;
begin
  Result := 0;
  if not Active then
    Exit;
  if not FColOffsets.TryGetValue(ACol, Result) then
    Result := 0;
end;

function TGridMode.GetColSpanForFill: Integer;
var
  MaxSpan: Integer;
begin
  if (gaeCols in AutoExpand) then
  begin
    if FColSpan < 1 then
      Result := 1
    else
      Result := FColSpan;
  end
  else
  begin
    MaxSpan := (FCols - CurrentCol);

    if FColSpan > MaxSpan then
      Result := MaxSpan
    else if FColSpan < 1 then
      Result := 1
    else
      Result := FColSpan;
  end;
end;

procedure TGridMode.SetRowSpan(AValue: Integer);
begin
  if FRowSpan = AValue then Exit;
  FRowSpan := AValue;
end;

constructor TGridMode.Create;
begin
  FActive := False;
  FOccupation := TCellCordStatusDictionary.Create;
  FAutoExpand := [];
  FCellStrech := [csVertical, csHorizontal];
  FCellPosition := cpCenter;
end;

function TGridMode.Step(out ARowSpan, AColSpan: Integer; out ARow, ACol: Integer; AMark: Boolean): Boolean;
var
  I: Integer;
  AdvanceSpan: Integer;
begin
  Result := False;

  while not IsCellFree(CurrentRow, CurrentCol) do
    if not Next then
      Exit;

  ARowSpan := GetRowSpanForFill;
  AColSpan := GetColSpanForFill;

  ExpandForSpan(CurrentRow, CurrentCol, ARowSpan, AColSpan);

  if FDirection = gfdRowFirst then
    AdvanceSpan := AColSpan
  else
    AdvanceSpan := ARowSpan;

  if AMark then
  begin
    // A célula inicial já foi conferida no "while" acima, mas o span pode
    // cobrir outras células além dela - confere sobreposição antes de
    // marcar. MarkOccupied só é chamado no final, depois que o avanço do
    // cursor pelo span (o "for" abaixo) já teve sucesso - assim, se Next
    // falhar no meio do caminho e Step tiver que retornar False, nenhuma
    // célula fica marcada como ocupada por um Step que na verdade falhou.
    if not IsSpanFree(CurrentRow, CurrentCol, ARowSpan, AColSpan) then
      raise Exception.CreateFmt(
        'Não foi possível posicionar o controle na célula (%d,%d): o intervalo de %d linha(s) x %d coluna(s) sobrepõe célula(s) já ocupada(s) do grid.',
        [CurrentRow, CurrentCol, ARowSpan, AColSpan]);

    ARow := CurrentRow;
    ACol := CurrentCol;

    for I := 1 to AdvanceSpan - 1 do
      if not Next then
        Exit;

    MarkOccupied(ARow, ACol, ARowSpan, AColSpan);
  end
  else
  begin
    if not Next then
      Exit;

    ARow := CurrentRow;
    ACol := CurrentCol;
  end;

  Result := True;
end;

procedure TGridMode.ResetOccupation;
begin
  FOccupation.Clear;
end;

procedure TGridMode.MarkOccupied(ARow, ACol, ARowSpan, AColSpan: Integer);
var
  R, C: Integer;
begin
  for R := ARow to ARow + ARowSpan - 1 do
    for C := ACol to ACol + AColSpan - 1 do
      FOccupation.AddOrSetValue(TGridCellCoord.Create(R, C), csOccupied);
end;

function TGridMode.IsCellFree(ARow, ACol: Integer): Boolean;
var
  Status: TGridCellStatus;
begin
  Result := True;
  if not FOccupation.TryGetValue(TGridCellCoord.Create(ARow, ACol), Status) then
    Exit;

  Result := Status = csEmpty;
end;

function TGridMode.IsSpanFree(ARow, ACol, ARowSpan, AColSpan: Integer): Boolean;
var
  R, C: Integer;
begin
  Result := True;
  for R := ARow to ARow + ARowSpan - 1 do
    for C := ACol to ACol + AColSpan - 1 do
      if not IsCellFree(R, C) then
      begin
        Result := False;
        Exit;
      end;
end;

procedure TGridMode.ResetSpans;
begin
  RowSpan := 1;
  ColSpan := 1;
end;

function TGridMode.CalcOccupiedRect(AHorizontalSpace, AVerticalSpace: Single;
  out R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF}): Boolean;
var
  Coord: TGridCellCoord;
  Status: TGridCellStatus;
  CellR: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
begin
  // Union of the occupied cells' rects, one by one, so row/col offsets and
  // per-row/col sizes are taken into account.
  Result := False;
  {$IFDEF FRAMEWORK_FMX}
  R := TRectF.Create(0, 0, 0, 0);
  {$ELSE}
  R := Rect(0, 0, 0, 0);
  {$ENDIF}
  for Coord in FOccupation.Keys do
  begin
    if not FOccupation.TryGetValue(Coord, Status) or (Status <> csOccupied) then
      Continue;
    if not CalcCellRectAbsolute(Coord.Row, Coord.Col, 1, 1,
      AHorizontalSpace, AVerticalSpace, CellR) then
      Continue;
    if not Result then
      R := CellR
    else
    begin
      R.Left := Min(R.Left, CellR.Left);
      R.Top := Min(R.Top, CellR.Top);
      R.Right := Max(R.Right, CellR.Right);
      R.Bottom := Max(R.Bottom, CellR.Bottom);
    end;
    Result := True;
  end;
end;

function TGridMode.AdjustRectForCellLayout(
  const CellRect: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
  AControlWidth, AControlHeight: Single
): {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF};
var
  FinalW, FinalH: Single;
  X, Y: Single;
begin
  // --- largura ---
  if csHorizontal in FCellStrech then
    FinalW := CellRect.Width
  else
    FinalW := AControlWidth;

  // --- altura ---
  if csVertical in FCellStrech then
    FinalH := CellRect.Height
  else
    FinalH := AControlHeight;

  // --- posição horizontal ---
  case FCellPosition of
    cpLeft, cpTopLeft, cpBottomLeft:
      X := CellRect.Left;
    cpRight, cpTopRight, cpBottomRight:
      X := CellRect.Right - FinalW;
  else
    // centraliza (default)
    X := CellRect.Left + (CellRect.Width - FinalW) / 2;
  end;

  // --- posição vertical ---
  case FCellPosition of
    cpTop, cpTopLeft, cpTopRight:
      Y := CellRect.Top;
    cpBottom, cpBottomLeft, cpBottomRight:
      Y := CellRect.Bottom - FinalH;
  else
    // centraliza (default)
    Y := CellRect.Top + (CellRect.Height - FinalH) / 2;
  end;

  {$IFDEF FRAMEWORK_FMX}
    Result := TRectF.Create(X, Y, X + FinalW, Y + FinalH);
  {$ELSE}
    Result := TRect.Create(Trunc(X), Trunc(Y), Trunc(X + FinalW), Trunc(Y + FinalH));
  {$ENDIF}
end;

function TGridMode.CalcCellRectAbsolute(
  ARow, ACol, ARowSpan, AColSpan: Integer;
  AHorizontalSpace, AVerticalSpace: Single;
  out R: {$IFDEF FRAMEWORK_FMX}TRectF{$ELSE}TRect{$ENDIF}
): Boolean;
var
  Col, Row: Integer;
  LeftPos, TopPos, W, H: Single;
begin
  Result := False;

  if (ARow < 0) or (ACol < 0) then
    Exit;
  if (ARow >= Rows) or (ACol >= Cols) then
    Exit;
  if ARowSpan < 1 then
    ARowSpan := 1;
  if AColSpan < 1 then
    AColSpan := 1;

  if AutoExpand = [] then
    if (ARow + ARowSpan - 1 >= Rows) or (ACol + AColSpan - 1 >= Cols) then
      Exit;

  // calcula Left: soma larguras+espacos das colunas anteriores
  leftPos := FOriginLeft + GetRowOffset(ARow);
  for Col := 0 to ACol - 1 do
    LeftPos := LeftPos + GetColWidth(col) + AHorizontalSpace;

  // calcula Top: soma alturas+espacos das linhas anteriores
  TopPos := FOriginTop + GetColOffset(ACol);
  for Row := 0 to ARow - 1 do
    TopPos := TopPos + GetRowHeight(row) + AVerticalSpace;

  // calcula Width (colspan)
  W := 0.0;
  for col := ACol to ACol + AColSpan - 1 do
    W := W + GetColWidth(col);
  W := W + AHorizontalSpace * (AColSpan - 1);

  // calcula Height (rowspan)
  H := 0.0;
  for row := ARow to ARow + ARowSpan - 1 do
    H := H + GetRowHeight(row);
  H := H + AVerticalSpace * (ARowSpan - 1);

  {$IFDEF FRAMEWORK_FMX}
  R := RectF(LeftPos, TopPos, LeftPos + W, TopPos + H);
  {$ELSE}
  R := Rect(Trunc(LeftPos), Trunc(TopPos), Trunc(LeftPos + W), Trunc(TopPos + H));
  {$ENDIF}

  Result := True;
end;

destructor TGridMode.Destroy;
begin
  FOccupation.Free;
  if Assigned(FColWidths) then
    FColWidths.Free;
  if Assigned(FRowHeights) then
    FRowHeights.Free;
  if Assigned(FColOffsets) then
    FColOffsets.Free;
  if Assigned(FRowOffsets) then
    FRowOffsets.Free;
  inherited;
end;

procedure TGridMode.SetColWidth(ACol: Integer; AWidth: Single);
begin
  if not Active then
    Exit;
  FColWidths.AddOrSetValue(ACol, AWidth);
end;

procedure TGridMode.SetRowHeight(ARow: Integer; AHeight: Single);
begin
  if not Active then
    Exit;
  FRowHeights.AddOrSetValue(ARow, AHeight);
end;

procedure TGridMode.SetRowOffset(ARow: Integer; AOffset: Single);
begin
  if not Active then
    Exit;
  FRowOffsets.AddOrSetValue(ARow, AOffset);
end;

function TGridMode.GetColWidth(ACol: Integer): Single;
begin
  Result := 0;
  if not Active then
    Exit;
  if not FColWidths.TryGetValue(ACol, Result) then
    Result := CellWidth;
end;

function TGridMode.GetRowHeight(ARow: Integer): Single;
begin
  Result := 0;
  if not Active then
    Exit;
  if not FRowHeights.TryGetValue(ARow, Result) then
    Result := CellHeight;
end;

function TGridMode.GetRowOffset(ARow: Integer): Single;
begin
  Result := 0;
  if not Active then
    Exit;
  if not FRowOffsets.TryGetValue(ARow, Result) then
    Result := 0;
end;

procedure TGridMode.Activate(ARows, ACols: Integer; AOriginLeft, AOriginTop: Single);
begin
  if Active then
    Exit;
  FActive := True;
  FRows := ARows;
  FCols := ACols;
  FOriginLeft := AOriginLeft;
  FOriginTop := AOriginTop;
  CellWidth := 0;
  CellHeight := 0;
  RowSpan := 1;
  ColSpan := 1;
  FCurrentRow := 0;
  FCurrentCol := 0;
  FColWidths := TIntSingleDictionary.Create;
  FRowHeights := TIntSingleDictionary.Create;
  FColOffsets := TIntSingleDictionary.Create;
  FRowOffsets := TIntSingleDictionary.Create;
  ResetOccupation;
end;

procedure TGridMode.Inactivate;
begin
  if not Active then
    Exit;
  FActive := False;
  if Assigned(FColWidths) then
    FreeAndNil(FColWidths);
  if Assigned(FRowHeights) then
    FreeAndNil(FRowHeights);
end;

{ TControlCreatorLevel }

function TControlCreatorLevel.Clone: TControlCreatorLevel;
var
  DefaultProp: TControlCreatorDefaultProp;
begin
  Result := TControlCreatorLevel.Create;
  Result.Parent := Parent;
  Result.Direction := Direction;
  Result.InitialTop := InitialTop;
  Result.InitialLeft := InitialLeft;
  Result.CurrentTop := CurrentTop;
  Result.CurrentLeft := CurrentLeft;
  Result.VerticalSpace := VerticalSpace;
  Result.HorizontalSpace := HorizontalSpace;
  Result.MaxControlHeight := MaxControlHeight;
  Result.MaxControlWidth := MaxControlWidth;
  Result.ControlWidth := TOptionalSingle.None;
  Result.ControlHeight := TOptionalSingle.None;
  // Cópia própria da lista (não a mesma instância) - o level filho pode
  // registrar novos defaults sem que eles vazem de volta pro pai quando
  // o SuperLevel voltar.
  for DefaultProp in DefaultProps do
    Result.DefaultProps.Add(DefaultProp);
end;

constructor TControlCreatorLevel.Create;
begin
  Direction := cpdHorizontal;
  InitialTop := 0;
  InitialLeft := 0;
  CurrentTop := 0;
  CurrentLeft := 0;
  MaxControlHeight := 0;
  MaxControlWidth := 0;
  VerticalSpace := 0;
  HorizontalSpace := 0;
  ControlWidth := TOptionalSingle.None;
  ControlHeight := TOptionalSingle.None;
  GridMode := TGridMode.Create;
  GridMode.Inactivate;
  DefaultProps := TControlCreatorDefaultPropList.Create;
  Inc(FGroupCounter);
  GroupName := '__LEVEL_GROUP_' + IntToStr(FGroupCounter - 1) + '__';
end;

destructor TControlCreatorLevel.Destroy;
begin
  GridMode.Free;
  DefaultProps.Free;
  inherited Destroy;
end;

{ TComponentRegistry }

procedure TComponentRegistry.AddComponent(AComponent: TComponent; const AName: string);
begin
  if AComponent = nil then
    Exit;

  RegisterComponentForNotification(AComponent);
  FComponents.Add(AComponent);

  if AComponent is TControl then
    FControls.Add(TControl(AComponent));

  if AName <> '' then
  begin
    if FNamedComponents.ContainsKey(AName) then
      raise Exception.CreateFmt('Já existe um componente registrado com o nome "%s".', [AName]);

    FNamedComponents.Add(AName, AComponent);
    FRegisteredNames.AddOrSetValue(AComponent, AName);

    if AComponent is TControl then
      FNamedControls.Add(AName, TControl(AComponent))
  end;
end;

procedure TComponentRegistry.Add(AControl: TControl;
  const AName: string);
begin
  AddComponent(AControl, AName);
end;

procedure TComponentRegistry.CheckRelease;
var
  Entry: TComponentRegistryEntry;
  Key: string;
begin
  for Key in FInstances.Keys do
    if FInstances[Key].Registry = Self then
    begin
      Entry := FInstances[Key];

      if (Entry.RefCount <= 0)
        and (Entry.Registry.RegistryLifetime = rlTransient) then
      begin
        Free; // vai destruir a si mesmo
        FInstances.Remove(Key);
      end;

      Break;
    end;

  if FInstances.Count = 0 then
  begin
    FInstances.Free;
    FInstances := nil;
  end;
end;

class procedure TComponentRegistry.ClearAll;
var
  Entry: TComponentRegistryEntry;
begin
  if not Assigned(FInstances) then
    Exit;

  for Entry in FInstances.Values do
    Entry.Registry.Free;

  FInstances.Free;
  FInstances := nil;
end;

constructor TComponentRegistry.Create;
begin
  raise Exception.Create('Use TComponentRegistry.ForContext');
end;

constructor TComponentRegistry.CreatePrivate;
begin
  inherited Create;
  FRegistryLifetime := rlTransient;
  FNotifier := TRegistryNotifier.Create(Self);
  FComponents := TComponentList.Create;
  FControls := TControlList.Create;
  FNamedComponents := TStrComponentDictionary.Create;
  FNamedControls := TStrControlDictionary.Create;
  FRegisteredNames := TComponentStrDictionary.Create;
end;

destructor TComponentRegistry.Destroy;
begin
  FComponents.Free;
  FControls.Free;
  FNamedComponents.Free;
  FNamedControls.Free;
  FRegisteredNames.Free;
  FNotifier.Free;
  inherited;
end;

class procedure TComponentRegistry.Finalize;
var
  Entry: TComponentRegistryEntry;
begin
  if Assigned(TComponentRegistry.FInstances) then
  begin
    for Entry in TComponentRegistry.FInstances.Values do
      Entry.Registry.Free;
    TComponentRegistry.FInstances.Free;
  end;
end;

function TComponentRegistry.UniqueName(const ABaseName: string): string;
var
  Index: Integer;
  Candidate: string;
begin
  if ABaseName.IsEmpty then
  begin
    Result := '';
    Exit;
  end;

  Candidate := ABaseName;
  Index := 1;

  while FNamedComponents.ContainsKey(Candidate) do
  begin
    Candidate := ABaseName + IntToStr(Index);
    Inc(Index);
  end;

  Result := Candidate;
end;

// ATENÇÃO: Ao chamar ForContext, é obrigatório chamar TComponentRegistry.ReleaseContext
// ao final do uso do objeto, para garantir a liberação da memória se não
// houver mais referencias ao objeto na lista
class function TComponentRegistry.ForContext(const AKey: string): TComponentRegistry;
var
  Entry: TComponentRegistryEntry;
begin
  if FInstances = nil then
    FInstances := TStrComponentRegistryEntryDictionary.Create;

  if FInstances.TryGetValue(AKey, Entry) then
  begin
    Inc(Entry.RefCount);
    FInstances[AKey] := Entry;
    Result := Entry.Registry;
    Exit;
  end;

  Entry.Registry := TComponentRegistry.CreatePrivate;
  Entry.RefCount := 1;
  FInstances.Add(AKey, Entry);
  Result := Entry.Registry;
end;

function TComponentRegistry.GetComponent(const AName: string): TComponent;
begin
  if not FNamedComponents.TryGetValue(AName, Result) then
    raise Exception.CreateFmt('Componente com o nome "%s" não encontrado.', [AName]);
end;

{$IFDEF FPC}generic{$ENDIF}
function TComponentRegistry.GetComponent<T>(const AName: string): T;
begin
  Result := T(GetComponent(AName));
end;

class function TComponentRegistry.GetComponentFromContext(const AContextKey,
  AComponentlName: string): TComponent;
var
  Registry: TComponentRegistry;
begin
  Registry := TComponentRegistry.ForContext(AContextKey);
  try
    Result := Registry.GetComponent(AComponentlName);
  finally
    Registry.ReleaseContext(AContextKey);
  end;
end;

{$IFDEF FPC}generic{$ENDIF}
class function TComponentRegistry.GetComponentFromContext<T>(const AContextKey,
  AComponentlName: string): T;
begin
  Result := T(GetComponentFromContext(AContextKey, AComponentlName));
end;

class function TComponentRegistry.GetControlFromContext(const AContextKey,
  AControlName: string): TControl;
var
  Registry: TComponentRegistry;
begin
  Registry := TComponentRegistry.ForContext(AContextKey);
  try
    Result := Registry.GetControl(AControlName);
  finally
    Registry.ReleaseContext(AContextKey);
  end;
end;

{$IFDEF FPC}generic{$ENDIF}
class function TComponentRegistry.GetControlFromContext<T>(const AContextKey,
  AControlName: string): T;
begin
  Result := T(TComponentRegistry.GetControlFromContext(AContextKey, AControlName));
end;

function TComponentRegistry.GetItem(ACompName: string): TComponent;
begin
  // FNamedComponents é o dicionário completo (todo componente registrado,
  // visual ou não); FNamedControls é só o subconjunto de controles. Usar
  // GetControl aqui deixava de fora componentes não-visuais (ex: TTimer
  // registrado via AddComponent), que nunca eram achados por este indexer
  // default mesmo existindo no registry.
  Result := GetComponent(ACompName);
end;

class function TComponentRegistry.GetContextComponents(const AContext,
  AName: string): TComponent;
begin
  Result := TComponentRegistry.GetComponentFromContext(AContext, AName);
end;

function TComponentRegistry.GetControl(const AName: string): TControl;
begin
  if not FNamedControls.TryGetValue(AName, Result) then
    raise Exception.CreateFmt('Controle com o nome "%s" não encontrado.', [AName]);
end;

{$IFDEF FPC}generic{$ENDIF}
function TComponentRegistry.GetControl<T>(const AName: string): T;
begin
  Result := T(GetControl(AName));
end;

procedure TComponentRegistry.RegisterComponentForNotification(AComp: TComponent);
begin
  AComp.FreeNotification(FNotifier);
end;

class procedure TComponentRegistry.ReleaseContext(const AKey: string);
var
  Entry: TComponentRegistryEntry;
begin
  if not Assigned(FInstances) then
    Exit;

  if FInstances.TryGetValue(AKey, Entry) then
  begin
    Dec(Entry.RefCount);
    FInstances[AKey] := Entry;  // reinsere Entry com o novo RefCont

    if Entry.RefCount <= 0 then
      Entry.Registry.CheckRelease;
  end;
end;

procedure TComponentRegistry.SetRegistryLifetime(
  const Value: TRegistryLifetime);
begin
  if FRegistryLifetime <> Value then
  begin
    FRegistryLifetime := Value;
    CheckRelease; // garante destruição se precisar
  end;
end;

function TComponentRegistry.TryGetComponent(const AName: string;
  out AComponent: TComponent): Boolean;
begin
  Result := FNamedComponents.TryGetValue(AName, AComponent);
end;

{$IFDEF FPC}generic{$ENDIF}
function TComponentRegistry.TryGetComponent<T>(const AName: string;
  out AComponent: T): Boolean;
begin
  Result := TryGetComponent(AName, AComponent);
end;

function TComponentRegistry.TryGetControl(const AName: string;
  out AControl: TControl): Boolean;
begin
  Result := FNamedControls.TryGetValue(AName, AControl);
end;

{$IFDEF FPC}generic{$ENDIF}
function TComponentRegistry.TryGetControl<T>(const AName: string;
  out AControl: T): Boolean;
begin
  Result := TryGetControl(AName, AControl);
end;

procedure TComponentRegistry.UnregisterComponentForNotification(AComp: TComponent);
var
  RegisteredName: string;
begin
  FComponents.Remove(AComp);

  if AComp is TControl then
    FControls.Remove(TControl(AComp));

  // Remove pela chave sob a qual o componente foi de fato registrado (o
  // nome único calculado em AddComponent, guardado em FRegisteredNames),
  // não pelo AComp.Name atual: se o componente foi renomeado depois do
  // registro (ex: Edit.Name := 'outro'), AComp.Name já não é mais a
  // chave original, e um Remove(AComp.Name) direto não achava nada -
  // deixava uma entrada fantasma no registry, apontando para memória já
  // liberada. FRegisteredNames é o índice reverso que permite achar essa
  // chave em O(1) em vez de varrer FNamedComponents/FNamedControls.
  if FRegisteredNames.TryGetValue(AComp, RegisteredName) then
  begin
    FNamedComponents.Remove(RegisteredName);
    FNamedControls.Remove(RegisteredName);
    FRegisteredNames.Remove(AComp);
  end;

  AComp.RemoveFreeNotification(FNotifier);
end;

class function TComponentRegistry.GetContextHandle(
  AKey: string): IRegistryContextHandle;
begin
  Result := TRegistryContextHandle.Create(AKey);
end;

function TComponentRegistry.GetContextKey: string;
var
  Pair: {$IFDEF FPC}specialize{$ENDIF} TPair<string, TComponentRegistryEntry>;
begin
  Result := '';
  for Pair in FInstances do
    if Pair.Value.Registry = Self then
    begin
      Result := Pair.Key;
      Exit;
    end;
end;

{ TComponentsBuilder }

function TComponentCreator.Add(const AComponentBuilder: {$IFDEF FPC}specialize{$ENDIF}IComponentBuilder<TComponent>): TComponentCreator;
var
  Component: TComponent;
  ComponentName: string;
begin
  Result := Self;
  ComponentName := AComponentBuilder.Name;
  if not ComponentName.IsEmpty then
    ComponentName := Registry.UniqueName(AComponentBuilder.Name);

  AComponentBuilder.Owner := FOwner;
  AComponentBuilder.Name := ComponentName;
  try
    Component := AComponentBuilder.Build;
  finally
    (AComponentBuilder as TObject).Free;
  end;
  Registry.AddComponent(Component, Component.Name);
end;

constructor TComponentCreator.Create(ARegistryContextKey: string);
begin
  Create(TRegistryContextHandle.Create(ARegistryContextKey))
end;

constructor TComponentCreator.Create(ARegistryContextHandle: IRegistryContextHandle);
begin
  FRegistryContextHandle := ARegistryContextHandle;
end;

destructor TComponentCreator.Destroy;
begin
  inherited;
end;

function TComponentCreator.GetComponent(const AName: string): TComponent;
begin
  Result := Registry.GetComponent(AName);
end;

function TComponentCreator.External(const AProc: TComponentCreatorObjProc): TComponentCreator;
begin
  Result := Self;
  if Assigned(AProc) then
    AProc(Self);
end;

function TComponentCreator.External(const AProc: TComponentCreatorProc): TComponentCreator;
begin
  Result := Self;
  if Assigned(AProc) then
    AProc(Self);
end;

{$IFDEF FPC}generic{$ENDIF}
function TComponentCreator.GetComponent<T>(const AName: string): T;
begin
  Result := Registry.{$IFDEF FPC}specialize{$ENDIF} GetComponent<T>(AName);
end;

function TComponentCreator.GetComponentRegistry: TComponentRegistry;
begin
  Result := FRegistryContextHandle.GetRegistry;
end;

function TComponentCreator.GetComponents: TComponentList;
begin
  Result := Registry.FComponents;
end;

function TComponentCreator.GetItem(const AName: string): TComponent;
begin
  Result := Self.GetComponent(AName);
end;

function TComponentCreator.SetOwner(AOwner: TComponent): TComponentCreator;
begin
  Result := Self;
  FOwner := AOwner;
end;

function TComponentCreator.WithOwner(AOwner: TComponent): TComponentCreator;
begin
  Result := SetOwner(AOwner);
end;

{ TRegistryNotifier }

constructor TRegistryNotifier.Create(AOwner: TComponentRegistry);
begin
  inherited Create(nil);
  FOwnerRegistry := AOwner;
end;

procedure TRegistryNotifier.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then
    FOwnerRegistry.UnregisterComponentForNotification(AComponent);
end;

{ TContextHandle }

class function TRegistryContextHandle.GenerateAutoKey: string;
begin
  Inc(FAutoCounter);
  Result := 'Auto_' + IntToStr(FAutoCounter);
end;

constructor TRegistryContextHandle.Create(const AContextKey: string);
begin
  inherited Create;
  FIsReleased := False;
  if AContextKey.Trim.IsEmpty then
    FContextKey := GenerateAutoKey
  else
    FContextKey := AContextKey;
  FRegistry := TComponentRegistry.ForContext(FContextKey);
end;

constructor TRegistryContextHandle.Create;
begin
  Create(GenerateAutoKey);
end;

destructor TRegistryContextHandle.Destroy;
begin
  if not FIsReleased then
    TComponentRegistry.ReleaseContext(FContextKey);
  inherited;
end;

function TRegistryContextHandle.GetRegistry: TComponentRegistry;
begin
  Result := nil;
  if not FIsReleased then
    Result := FRegistry;
end;

procedure TRegistryContextHandle.ReleaseContext;
begin
  if not FIsReleased then
    FRegistry.ReleaseContext(FContextKey)
end;

{ TOPCBCreators }

function TOPCBCreators.AsComponentCreator: TComponentCreator;
begin
  if not Assigned(FComponentCreator) then
    FComponentCreator := TComponentCreator.Create(FRegistryContextHandle);

  Result := FComponentCreator;
end;

function TOPCBCreators.AsControlCreator: TControlCreator;
begin
  if not Assigned(FControlCreator) then
    FControlCreator := TControlCreator.Create(FRegistryContextHandle);

  Result := FControlCreator;
end;

function TOPCBCreators.AsMenuCreator: TMenuCreator;
begin
  if not Assigned(FMenuCreator) then
    FMenuCreator := TMenuCreator.Create(FRegistryContextHandle);
  Result := FMenuCreator;
end;

constructor TOPCBCreators.Create(const ARegistryContextKey: string);
begin
  FRegistryContextHandle := TRegistryContextHandle.Create(ARegistryContextKey);
  FComponentCreator := nil;
  FControlCreator := nil;
  FMenuCreator := nil;
end;

destructor TOPCBCreators.Destroy;
begin
  if Assigned(FComponentCreator) then
    FComponentCreator.Free;

  if Assigned(FControlCreator) then
    FControlCreator.Free;

  if Assigned(FMenuCreator) then
    FMenuCreator.Free;

  inherited;
end;

{ TMenuCreator }

function TMenuCreator.AddMenu(AMenuBuilder: TMenuBuilder): TMenuCreator;
var
  Menu: TMenu;
  MenuName: string;
begin
  Result := Self;
  MenuName := AMenuBuilder.Name;
  if not MenuName.IsEmpty then
    MenuName := Registry.UniqueName(AMenuBuilder.Name);

  AMenuBuilder.Owner := FOwner;
  AMenuBuilder.Name := MenuName;

  try
    Menu := AMenuBuilder.Build;
  finally
    AMenuBuilder.Free;
  end;
  Registry.AddComponent(Menu, Menu.Name);

  {$IFDEF FRAMEWORK_FMX}
  CurrentLevel.Parent := Menu;
  if FOwner is TFmxObject then
    (FOwner as TFmxObject).AddObject(Menu);
  {$ELSE}
  CurrentLevel.Parent := Menu.Items;
  {$ENDIF}
end;

function TMenuCreator.AddMenuItem(AMenuItemBuilder: TMenuItemBuilder): TMenuCreator;
var
  MenuItem: TMenuItem;
  MenuItemName: string;
begin
  Result := Self;

  if not Assigned(CurrentLevel.Parent) then
  begin
    AMenuItemBuilder.Free; // Creator já assumiu a posse do builder
    raise Exception.Create(
      'AddMenuItem precisa de um AddMenu (ou SubLevel) anterior definindo o menu pai neste nível; nenhum foi encontrado.');
  end;

  MenuItemName := AMenuItemBuilder.Name;
  if not MenuItemName.IsEmpty then
    MenuItemName := Registry.UniqueName(AMenuItemBuilder.Name);

  AMenuItemBuilder.Owner := FOwner;
  AMenuItemBuilder.Name := MenuItemName;

  try
    MenuItem := AMenuItemBuilder.Build;
  finally
    AMenuItemBuilder.Free;
  end;
  Registry.AddComponent(MenuItem, MenuItem.Name);

  {$IFDEF FRAMEWORK_FMX}
  CurrentLevel.Parent.AddObject(MenuItem);
  {$ELSE}
  CurrentLevel.Parent.Add(MenuItem);
  {$ENDIF}
end;

constructor TMenuCreator.Create(ARegistryContextKey: string);
begin
  Create(TRegistryContextHandle.Create(ARegistryContextKey));
end;

constructor TMenuCreator.Create(ARegistryContextHandle: IRegistryContextHandle);
begin
  FRegistryContextHandle := ARegistryContextHandle;
  FLevelStack := TMenuCreatorLevelStack.Create(True);
  FLevelStack.Add(TMenuCreatorLevel.Create);
end;

destructor TMenuCreator.Destroy;
begin
  FLevelStack.Free;
  inherited;
end;

function TMenuCreator.GetComponentRegistry: TComponentRegistry;
begin
  Result := FRegistryContextHandle.GetRegistry;
end;

function TMenuCreator.GetCurrentLevel: TMenuCreatorLevel;
begin
  Result := FLevelStack.Last;
end;

function TMenuCreator.GetMenu(const AName: string): TMenu;
begin
  Result := Registry.GetComponent(AName) as TMenu;
end;

{$IFDEF FPC}generic{$ENDIF}
function TMenuCreator.GetMenu<T>(const AName: string): T;
begin
  Result := Registry.{$IFDEF FPC}specialize{$ENDIF} GetComponent<T>(AName);
end;

function TMenuCreator.GetMenuItem(const AName: string): TMenuItem;
begin
  Result := Registry.GetComponent(AName) as TMenuItem;
end;

{$IFDEF FPC}generic{$ENDIF}
function TMenuCreator.GetMenuItem<T>(const AName: string): T;
begin
  Result := Registry.{$IFDEF FPC}specialize{$ENDIF} GetComponent<T>(AName);
end;

function TMenuCreator.SetOwner(AOwner: TComponent): TMenuCreator;
begin
  Result := Self;
  FOwner := AOwner;
end;

function TMenuCreator.SubLevel(AMenuItemBuilder: TMenuItemBuilder): TMenuCreator;
var
  MenuItem: TMenuItem;
  MenuItemName: string;
begin
  Result := Self;

  if not Assigned(CurrentLevel.Parent) then
  begin
    AMenuItemBuilder.Free; // Creator já assumiu a posse do builder
    raise Exception.Create(
      'SubLevel precisa de um AddMenu anterior definindo o menu pai neste nível; nenhum foi encontrado.');
  end;

  MenuItemName := AMenuItemBuilder.Name;
  if not MenuItemName.IsEmpty then
    MenuItemName := Registry.UniqueName(AMenuItemBuilder.Name);

  AMenuItemBuilder.Owner := FOwner;
  AMenuItemBuilder.Name := MenuItemName;
  try
    MenuItem := AMenuItemBuilder.Build;
  finally
    AMenuItemBuilder.Free;
  end;
  Registry.AddComponent(MenuItem, MenuItem.Name);

  {$IFDEF FRAMEWORK_FMX}
  CurrentLevel.Parent.AddObject(MenuItem);
  {$ELSE}
  CurrentLevel.Parent.Add(MenuItem);
  {$ENDIF}

  FLevelStack.Add(TMenuCreatorLevel.Create);
  CurrentLevel.Parent := MenuItem;
end;

function TMenuCreator.SuperLevel: TMenuCreator;
begin
  if FLevelStack.Count <= 1 then
    raise Exception.Create('SuperLevel chamado no nível raiz');

  FLevelStack.Delete(FLevelStack.Count - 1); // remove nível atual
  Result := Self;
end;

function TMenuCreator.WithOwner(AOwner: TComponent): TMenuCreator;
begin
  Result := SetOwner(AOwner);
end;

function TMenuCreator.External(const AProc: TMenuCreatorObjProc): TMenuCreator;
begin
  Result := Self;
  if Assigned(AProc) then
    AProc(Self);
end;

function TMenuCreator.External(const AProc: TMenuCreatorProc): TMenuCreator;
begin
  Result := Self;
  if Assigned(AProc) then
    AProc(Self);
end;

{ TPropertySetup }

constructor TPropertySetup{$IFNDEF FPC}<T, TControlType>{$ENDIF}.Create(const AValue: T);
begin
  FValue := AValue;
end;

{ TPropEnum }

{$IFDEF FPC}generic{$ENDIF}
class function TPropertyValue.Create<E>(const APropName: string; const AValue: E): TPropertyValue;
begin
  Result.PropName := APropName;
  Result.Value := TValue.{$IFDEF FPC}specialize{$ENDIF}From<E>(AValue);
end;

{ TObjectBuilderBase }

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.ApplyPendingProps(Instance: TObject);
var
  Prop: TPropertyValue;
begin
  for Prop in FProperties do
    ApplyPropPath(Instance, Prop);
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.ApplyPendingEvents(
  Instance: TObject);
var
  Ctx: TRttiContext;
  RttiType: TRttiType;
  Prop: TRttiProperty;
  Ev: TEventValue;
begin
  Ctx := TRttiContext.Create;
  try
    RttiType := Ctx.GetType(Instance.ClassType);

    for Ev in FEvents do
    begin
      Prop := RttiType.GetProperty(Ev.EventName);
      if Prop = nil then
        raise EPropertyError.CreateFmt('Evento "%s" não encontrado em %s',
          [Ev.EventName, Instance.ClassName]);

      if not (Prop.PropertyType is TRttiMethodType) then
        raise EPropertyError.CreateFmt('"%s" em %s não é um evento',
          [Ev.EventName, Instance.ClassName]);

      SetMethodProp(Instance, ev.EventName, Ev.Method);
    end;
  finally
    Ctx.Free;
  end;
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.ConfigureObject(AObject: TBuild);
var
  Ref: Pointer;
begin
  for Ref in FTargetFields do
    PPointer(Ref)^ := (AObject as TObject);
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}
  .ApplyPropPath(Instance: TObject; AProp: TPropertyValue);
var
  Context: TRttiContext;
  RType: TRttiType;
  RProp: TRttiProperty;
  Parts: TStringList;
  i: Integer;
  CurrentObj: TObject;
  PropInfo: PPropInfo;
begin
  CurrentObj := Instance;
  Parts := TStringList.Create;
  try
    Parts.Delimiter := '.';
    Parts.StrictDelimiter := True;
    Parts.DelimitedText := Aprop.PropName;

    Context := TRttiContext.Create;
    try
      for i := 0 to Parts.Count - 1 do
      begin
        RType := Context.GetType(CurrentObj.ClassType);
        RProp := RType.GetProperty(Parts[i]);
        if not Assigned(RProp) then
          raise EPropertyError.CreateFmt('Propriedade "%s" não encontrada em %s',
            [Parts[i], CurrentObj.ClassName]);

        if i < Parts.Count - 1 then
        begin
          CurrentObj := RProp.GetValue(CurrentObj).AsObject;
          if not Assigned(CurrentObj) then
            Exit;
        end
        else
        begin
          if not RProp.IsWritable then
            raise EPropertyError.CreateFmt('Propriedade "%s" de %s é somente leitura',
              [Parts[i], CurrentObj.ClassName]);

          PropInfo := GetPropInfo(CurrentObj.ClassInfo, Parts[i]);
          if RProp.PropertyType.TypeKind = tkSet then
            SetOrdProp(CurrentObj, PropInfo, Integer(AProp.Value.AsOrdinal))
          else
            RProp.SetValue(CurrentObj, AProp.Value);
        end;
      end;
    finally
      Context.Free;
    end;
  finally
    Parts.Free;
  end;
end;

constructor TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create;
begin
  FSetupProcList := TSetupProcObjList.Create;
  FSetupRefProcList := TSetupRefProcList.Create;
  FProperties := TPropValueList.Create;
  FEvents := TEventValueList.Create;
  FTargetFields := TPointerList.Create;
end;

constructor TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create(AClass: TObjectClass);
begin
  Create;
  FObjectClass := AClass;
end;

constructor TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create(AClass: TObjectClass; out Reference);
begin
  Create(AClass);
  Assign(Reference);
end;

destructor TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Destroy;
begin
  FSetupProcList.Free;
  FSetupRefProcList.Free;
  FProperties.Free;
  FEvents.Free;
  FTargetFields.Free;
  inherited;
end;

{$IFDEF FPC}
function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}._AddRef: Longint;
{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
{$ELSE}
function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}._AddRef: Integer; stdcall;
{$ENDIF}
begin
  Result := -1;
end;

{$IFDEF FPC}
function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}._Release: Longint;
{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
{$ELSE}
function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}._Release: Integer; stdcall;
{$ENDIF}
begin
  Result := -1;
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.AssignReference(out Reference);
begin
  Assign(Reference);
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}
  .ResetReferences;
begin
  FTargetFields.Clear;
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}
  .DiscardReferences;
var
  Ref: Pointer;
begin
  // Zera as variaveis externas associadas via Assign/out Reference sem
  // construir o objeto - usado quando quem chamou desiste de fato criar
  // o controle (ex: grid cheio) antes de invocar Build, para que essas
  // variaveis nao fiquem com lixo de pilha/valor anterior.
  for Ref in FTargetFields do
    PPointer(Ref)^ := nil;
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Assign(out Reference): TSelf;
begin
  Result := TSelf(Self);
  FTargetFields.Add(@Reference);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetObjectClass: TObjectClass;
begin
  Result := FObjectClass;
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.HasPendingProp(
  const APropName: string): Boolean;
var
  P: TPropertyValue;
begin
  // Usado por TControlCreator.SetDefaultProp para não sobrescrever uma
  // propriedade que o próprio builder já recebeu via WithProp - só
  // detecta propriedades atribuídas via WithProp (FProperties), não as
  // dedicadas com campo próprio (Height/Width/Caption/etc. via With*), que
  // têm sua própria checagem (HasValue) em TControlCreator.
  Result := False;
  for P in FProperties do
    if SameText(P.PropName, APropName) then
      Exit(True);
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.AddPendingProp(
  const AProp: TPropertyValue);
begin
  FProperties.Add(AProp);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithProp(
  const APropName: string; const AValue: TValue): TSelf;
var
  P: TPropertyValue;
begin
  Result := TSelf(Self);
  P.PropName := APropName;
  P.Value := AValue;
  AddPendingProp(P);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithEvent(const AEventName: string;
  const AInstance: TObject; const AMethod: Pointer): TSelf;
var
  E: TEventValue;
begin
  Result := TSelf(Self);
  E.EventName := AEventName;
  E.Method.Code := AMethod;
  E.Method.Data := AInstance;
  FEvents.Add(E);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithProp(const APropValue: TPropertyValue): TSelf;
begin
  Result := Self.WithProp(APropValue.PropName, APropValue.Value);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithPropObj(
  const APropName: string; AObj: TObject): TSelf;
begin
  Result := WithProp(
    TPropertyValue.{$IFDEF FPC}specialize{$ENDIF}Create<TObject>(APropName, AObj)
  );
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithPropSet(const APropName: string; const AValue: Integer): TSelf;
begin
  Result := WithProp(APropName, TValue.{$IFDEF FPC}specialize{$ENDIF}From<NativeInt>(AValue));
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithEvent(
  const AEventName: string; const AMethod: TMethod): TSelf;
var
  E: TEventValue;
begin
  Result := TSelf(Self);
  E.EventName := AEventName;
  E.Method := AMethod;
  FEvents.Add(E);
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild,  TSelf>{$ENDIF}.SetupProc(
  AProcObj: {$IFDEF FPC}specialize{$ENDIF} TSetupProcObj<TBuild>);
begin
  FSetupProcList.Add(AProcObj);
end;

procedure TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetupProc(
  ARefProc: {$IFDEF FPC}specialize{$ENDIF} TSetupRefProc<TBuild>);
begin
  FSetupRefProcList.Add(ARefProc);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Build: TBuild;
var
  Proc: TSetupProcObjBuild;
  RefProc: TSetupRefProcBuild;
begin
  Result := CreateObject;
  try
    ConfigureObject(Result);
    ApplyPendingProps(Result);
    ApplyPendingEvents(Result);

    for Proc in FSetupProcList do
      Proc(Result);

    for RefProc in FSetupRefProcList do
      RefProc(Result);
  except
    // Se algo falhar apos a criacao (prop/evento invalido, setup do
    // usuario), o objeto ja foi criado por CreateObject e precisa ser
    // destruido aqui - do contrario ele vaza, pois a excecao impede o
    // Result de chegar ate quem chamou Build e nenhum outro codigo tem
    // referencia a ele. As variaveis externas associadas via Assign/out
    // Reference tambem ja podem apontar para ele (ConfigureObject roda
    // antes de ApplyPendingProps/ApplyPendingEvents/Setup), entao sao
    // zeradas primeiro para nao ficarem com ponteiro pendente.
    DiscardReferences;
    (Result as TObject).Free;
    raise;
  end;
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Setup(
  AProc: TSetupRefProcBuild): TSelf;
begin
  Result := TSelf(Self);
  Self.SetupProc(AProc);
end;

function TObjectBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Setup(
  AProc: TSetupProcObjBuild): TSelf;
begin
  Result := TSelf(Self);
  Self.SetupProc(AProc);
end;

function TObjectBuilder.CreateObject: TObject;
begin
  Result := TObjectClass(FObjectClass).Create;
end;

constructor TObjectBuilder.Create;
begin
  inherited Create(TObject);
end;

constructor TObjectBuilder.Create(out Reference);
begin
  inherited Create(TObject, Reference);
end;

constructor TObjectBuilder.Create(AClass: TObjectClass);
begin
  inherited Create(AClass);
end;

constructor TObjectBuilder.Create(AClass: TObjectClass; out Reference);
begin
  inherited Create(AClass, Reference);
end;

{ TComponentBuilderBase<TSelf> }

constructor TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create(AClass: TComponentClass; out Reference);
begin
  Create(AClass);
  Assign(Reference);
end;

function TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetName: string;
begin
  Result := FName;
end;

function TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetOwner: TComponent;
begin
  Result := FOwner;
end;

function TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetTag: NativeInt;
begin
  Result := FTag;
end;

procedure TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetName(AValue: string);
begin
  FName := AValue;
end;

procedure TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetOwner(AValue: TComponent);
begin
  FOwner := AValue;
end;

procedure TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetTag(AValue: NativeInt);
begin
  FTag := AValue;
end;

procedure TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.ConfigureObject(AObject: TBuild);
begin
  inherited ConfigureObject(AObject);
  if not Self.Name.IsEmpty then
    AObject.Name := Self.Name;
  AObject.Tag := FTag;
end;

constructor TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create(AClass: TComponentClass;
  const AName: string; out Reference);
begin
  Create(AClass, AName);
  Assign(Reference);
end;

constructor TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create(AClass: TComponentClass;
  const AName: string);
begin
  inherited Create;
  FObjectClass := AClass;
  FName := AName;
  FTag := 0;
end;

function TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithName(AName: string): TSelf;
begin
  Result := TSelf(Self);
  FName := AName;
end;

function TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithOwner(
  AOwner: TComponent): TSelf;
begin
  Result := TSelf(Self);
  FOwner := AOwner;
end;

function TComponentBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithTag(ATag: NativeInt): TSelf;
begin
  Result := TSelf(Self);
  FTag := ATag;
end;

{ TMenuBuilderBase<TSelf> }

constructor TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create;
begin
  Create(TControl);
end;

{ TMenuItemBuilderBase<TSelf> }

function TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetCaption: TOptionalString;
begin
  Result := FCaption;
end;

function TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetImageIndex: TOptionalInteger;
begin
  Result := FImageIndex;
end;

function TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetOnClick: TNotifyEvent;
begin
  Result := FOnClick;
end;

procedure TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetCaption(AValue: TOptionalString);
begin
  FCaption := AValue;
end;

procedure TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetImageIndex(AValue: TOptionalInteger);
begin
  FImageIndex := AValue;
end;

procedure TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetOnClick(AValue: TNotifyEvent);
begin
  FOnClick := AValue;
end;

constructor TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.Create;
begin
  Create(TMenuItem);
end;

procedure TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.ConfigureObject(AObject: TBuild);
begin
  inherited ConfigureObject(AObject);

  if Caption.HasValue then
    {$IFDEF FRAMEWORK_FMX}
    AObject.Text := Caption.Value;
    {$ELSE}
    AObject.Caption := Caption.Value;
    {$ENDIF}

  if ImageIndex.HasValue then
    AObject.ImageIndex := ImageIndex.Value;

  AObject.OnClick := OnClick;
end;

function TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithCaption(ACaption: string): TSelf;
begin
  Result := TSelf(Self);
  FCaption := ACaption;
end;

function TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithImageIndex(
  AImageIndex: Integer): TSelf;
begin
  Result := TSelf(Self);
  FImageIndex := AImageIndex;
end;

function TMenuItemBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.WithOnClick(AOnClick: TNotifyEvent): TSelf;
begin
  Result := TSelf(Self);
  FOnClick := AOnClick;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.ConfigureObject(AObject: TBuild);
begin
  inherited ConfigureObject(AObject);
  AObject.Parent := Self.Parent;

  if Caption.HasValue then
  begin
    {$IFDEF FRAMEWORK_FMX}
    if AObject is TPresentedTextControl then
      TPresentedTextControl(AObject).Text := Caption.Value;
    if AObject is TTextControl then
      TTextControl(AObject).Text := Caption.Value;
    {$ELSE}
      {$IFDEF FPC}
      AObject.Caption := Caption.Value;
      {$ELSE}
      TProtectedControl(AObject).Caption := Caption.Value;
      {$ENDIF}
    {$ENDIF}
  end;

  if Text.HasValue then
  begin
    {$IFDEF FRAMEWORK_FMX}
    if AObject is TPresentedTextControl then
      TPresentedTextControl(AObject).Text := Text.Value;
    if AObject is TTextControl then
      TTextControl(AObject).Text := Text.Value;
    {$ELSE}
      {$IFDEF FPC}
        AObject.Caption := Text.Value;
      {$ELSE}
        TProtectedControl(AObject).Text := Text.Value;
      {$ENDIF}
    {$ENDIF}
  end;

  if Align.HasValue then
    AObject.Align := Align.Value;

  if Width.HasValue then
    AObject.Width := {$IFDEF FRAMEWORK_FMX}Width.Value{$ELSE}Trunc(Width.Value){$ENDIF};

  if Height.HasValue then
    AObject.Height := {$IFDEF FRAMEWORK_FMX}Height.Value{$ELSE}Trunc(Height.Value){$ENDIF};

  if Top.HasValue then
  begin
    {$IFDEF FRAMEWORK_FMX}
    AObject.Position.Y := Top.Value;
    {$ELSE}
    AObject.Top := Trunc(Top.Value);
    {$ENDIF}
  end;

  if Left.HasValue then
  begin
    {$IFDEF FRAMEWORK_FMX}
    AObject.Position.X := Left.Value;
    {$ELSE}
    AObject.Left := Trunc(Left.Value);
    {$ENDIF}
  end;

  TProtectedControl(AObject).OnClick := OnClick;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetParent: TWinControl;
begin
  Result := FParent;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetParent(AValue: TWinControl);
begin
  FParent := AValue;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetAlign: TOptionalAlign;
begin
  Result := FAlign;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetCaption: TOptionalString;
begin
  Result := FCaption;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild,  TSelf>{$ENDIF}.GetHeight: TOptionalSingle;
begin
  Result := FHeight;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetLeft: TOptionalSingle;
begin
  Result := FLeft;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetOnClick: TNotifyEvent;
begin
  Result := FOnClick;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetText: TOptionalString;
begin
  Result := FText;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetTop: TOptionalSingle;
begin
  Result := FTop;
end;

function TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.GetWidth: TOptionalSingle;
begin
  Result := FWidth;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetAlign(AValue: TOptionalAlign);
begin
  FAlign := AValue;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetCaption(AValue: TOptionalString);
begin
  FCaption := AValue;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetHeight(AValue: TOptionalSingle);
begin
  FHeight := AValue;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetLeft(AValue: TOptionalSingle);
begin
  FLeft := AValue
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetOnClick(AValue: TNotifyEvent);
begin
  FOnClick := AValue;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetText(AValue: TOptionalString);
begin
  FText := AValue;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetTop(AValue: TOptionalSingle);
begin
  FTop := AValue;
end;

procedure TControlBuilderBase{$IFNDEF FPC}<TBuild, TSelf>{$ENDIF}.SetWidth(AValue: TOptionalSingle);
begin
  FWidth := AValue;
end;

function TControlBuilder.CreateObject: TControl;
begin
  Result := TControlClass(FObjectClass).Create(Owner);
end;

constructor TControlBuilder.Create;
begin
  inherited Create(TControl);
end;

constructor TControlBuilder.Create(AClass: TControlClass; const AName: string);
begin
  inherited Create(AClass, AName);
end;

constructor TControlBuilder.Create(AClass: TControlClass; const AName: string;
  out Reference);
begin
  inherited Create(AClass, AName, Reference);
end;

{$IFDEF FPC}generic{$ENDIF} class function TControlBuilder.New<T>(out ARef: T;
  const AName: string): TControlBuilder;
begin
  Result := TControlBuilder.Create(
    TControlClass(GetTypeData(PTypeInfo(TypeInfo(T)))^.ClassType), AName, ARef);
end;

constructor TControlBuilder.Create(AClass: TControlClass; out Reference);
begin
  inherited Create(AClass, Reference);
end;

{ TComponentBuilder }

constructor TComponentBuilder.Create;
begin
  inherited Create(TComponent);
end;

constructor TComponentBuilder.Create(AClass: TComponentClass;
  const AName: string);
begin
  inherited Create(AClass, AName);
end;

constructor TComponentBuilder.Create(AClass: TComponentClass;
  const AName: string; out Reference);
begin
  inherited Create(AClass, AName, Reference);
end;

{$IFDEF FPC}generic{$ENDIF} class function TComponentBuilder.New<T>(out ARef: T;
  const AName: string): TComponentBuilder;
begin
  Result := TComponentBuilder.Create(
    TComponentClass(GetTypeData(PTypeInfo(TypeInfo(T)))^.ClassType), AName, ARef);
end;

constructor TComponentBuilder.Create(AClass: TComponentClass; out Reference);
begin
  inherited Create(AClass, Reference);
end;

function TComponentBuilder.CreateObject: TComponent;
begin
  Result := TComponentClass(FObjectClass).Create(Owner);
end;

{ TMenuBuilder }

constructor TMenuBuilder.Create;
begin
  inherited Create(TMenu);
end;

constructor TMenuBuilder.Create(AClass: TMenuClass; const AName: string);
begin
  inherited Create(AClass, AName);
end;

constructor TMenuBuilder.Create(AClass: TMenuClass; const AName: string;
  out Reference);
begin
  inherited Create(AClass, AName, Reference);
end;

{$IFDEF FPC}generic{$ENDIF} class function TMenuBuilder.New<T>(out ARef: T;
  const AName: string): TMenuBuilder;
begin
  Result := TMenuBuilder.Create(
    TMenuClass(GetTypeData(PTypeInfo(TypeInfo(T)))^.ClassType), AName, ARef);
end;

constructor TMenuBuilder.Create(AClass: TMenuClass; out Reference);
begin
  inherited Create(AClass, Reference);
end;

function TMenuBuilder.CreateObject: TMenu;
begin
  Result := TMenuClass(FObjectClass).Create(Owner);
end;

{ TMenuItemBuilder }

constructor TMenuItemBuilder.Create;
begin
  inherited Create(TMenuItem);
end;

constructor TMenuItemBuilder.Create(AClass: TMenuItemClass; const AName: string);
begin
  inherited Create(AClass, AName);
end;

constructor TMenuItemBuilder.Create(AClass: TMenuItemClass; const AName: string;
  out Reference);
begin
  inherited Create(AClass, AName, Reference);
end;

{$IFDEF FPC}generic{$ENDIF} class function TMenuItemBuilder.New<T>(out ARef: T;
  const AName: string): TMenuItemBuilder;
begin
  Result := TMenuItemBuilder.Create(
    TMenuItemClass(GetTypeData(PTypeInfo(TypeInfo(T)))^.ClassType), AName, ARef);
end;

constructor TMenuItemBuilder.Create(AClass: TMenuItemClass; out Reference);
begin
  inherited Create(AClass, Reference);
end;

function TMenuItemBuilder.CreateObject: TMenuItem;
begin
  Result := TMenuItemClass(FObjectClass).Create(Owner);
end;

initialization

finalization
  TComponentRegistry.Finalize;

end.

