# Documentação

* [Visão geral](#visão-geral)
    * [Sobre a biblioteca](#sobre-a-biblioteca)
    * [Benefícios](#benefícios)
    * [Licença - Direitos autorais](#licença---direitos-autorais)
* [Instalação e configuração](#instalação-e-configuração)
* [Classes e Interfaces](#classes-e-interfaces)
    * [Builders](#builders)
        * [IObjectBuilder](#iobjectbuilder)
            * [TObjectBuilderBase](#tobjectbuilderbase)
            * [TObjectBuilder](#tobjectbuilder)
        * [IComponentBuilder](#icomponentbuilder)
            * [TComponentBuilderBase](#tcomponentbuilderbase)
            * [TComponentBuilder](#tcomponentbuilder)
        * [IControlBuilder](#icontrolbuilder)
            * [TControlBuilderBase](#tcontrolbuilderbase)
            * [TControlBuilder](#tcontrolbuilder)
        * [IMenuBuilder](#imenubuilder)
            * [TMenuBuilderBase](#tmenubuilderbase)
            * [TMenuBuilder](#tmenubuilder)
        * [IMenuItemBuilder](#imenuitembuilder)
            * [TMenuItemBuilderBase](#tmenuitembuilderbase)
            * [TMenuItemBuilder](#tmenuitembuilder)
        * [TButtonBuilder](#tbuttonbuilder)
    * [Creators](#creators)
        * [TComponentCreator](#tcomponentcreator)
        * [TControlCreator](#tcontrolcreator)
            * [TControlCreatorSiblingSubLevelOptions](#tcontrolcreatorsiblingsubleveloptions)
        * [TMenuCreator](#tmenucreator)
        * [TOPCBCreators](#topcbcreators)
    * [Registro](#registro)
        * [TComponentRegistry](#tcomponentregistry)


## Visão geral

### Sobre a biblioteca

A OPCB (Object Pascal Component Builder) é uma biblioteca desenvolvida em Object Pascal, criada para simplificar a criação e configuração de componentes visuais e não-visuais em aplicações Delphi e Lazarus.
Seu objetivo é reduzir a complexidade do código, eliminar repetição e fornecer uma abordagem fluente para a construção de componentes, tornando os projetos mais fáceis de manter, escalar e evoluir.

### Benefícios

Uma das principais vantagens da OPCB é permitir a criação de componentes diretamente no código, dispensando o uso de arquivos .dfm (Delphi) ou .lfm (Lazarus). Dessa forma, toda a lógica e configuração dos componentes ficam centralizadas em unidades .pas, o que oferece vários benefícios práticos:

* Compatibilidade entre Delphi e Lazarus: facilita a portabilidade de projetos entre as duas IDEs.
* Substituição de componentes simplificada;
* Facilidade de criar novos componentes com base nos existentes sem precisar instalá-los na IDE.
* Redução de conflitos em sistemas de versionamento: evita problemas comuns com arquivos .dfm ou .lfm em repositórios Git.
* Código mais organizado e centralizado: todas as definições de componentes e layouts ficam em um único lugar, facilitando manutenção e revisão.

Em resumo, a OPCB torna o desenvolvimento de interfaces mais rápido, consistente e confiável, oferecendo flexibilidade e controle total sobre a criação de componentes.

---

### Licença - Direitos autorais

A OPCB (Object Pascal Component Builder) é distribuída sob a Apache License, Version 2.0 (Janeiro de 2004).

Isso significa que você pode usar, modificar e distribuir a biblioteca livremente, inclusive em projetos comerciais, desde que respeite os seguintes pontos:

1. **Notificação de copyright e licença**
    * Todos os arquivos da biblioteca devem manter a indicação de copyright e a referência à licença.
2. **Redistribuição de modificações**
    * Se você alterar a biblioteca e redistribuí-la, deve informar as mudanças realizadas.
3. **Sem garantias**
    * A biblioteca é fornecida “no estado em que se encontra”, sem qualquer garantia de funcionamento ou responsabilidade por danos.

**Recursos adicionais**

Você pode consultar o texto completo da licença no arquivo LICENSE do repositório.

A licença permite tanto uso em projetos open source quanto proprietários, oferecendo flexibilidade máxima para integração em diferentes contextos.

---

### Instalação e configuração

#### 🔹 Opção 1 – Clonar o repositório

```bash
git clone https://github.com/fabianoallex/opcb-object-pascal-component-builder.git
```

#### 🔹 Opção 2 – Download manual

Baixe o arquivo ZIP do repositório no GitHub e extraia o conteúdo em uma pasta de sua preferência.


#### 💠 Delphi

1. Abra o **Delphi**.  
2. Vá em **Tools ▸ Options ▸ Language ▸ Delphi Options ▸ Library**.  
3. No campo **Library Path**, adicione o caminho completo da pasta `src`.  
   Exemplo:  
   `C:\opcb\src`


#### 💠 Lazarus

Com o pacote (recomendado): abra uma vez o `packages/opcb_pkg.lpk` (**Package ▸ Open Package File**) e compile, depois adicione `opcb_pkg` ao seu projeto em **Project ▸ Project Inspector ▸ Add ▸ New Requirement**. Pela linha de comando: `lazbuild --add-package-link=packages/opcb_pkg.lpk`.

Ou pelo search path:

1. Abra o **Lazarus**.  
2. Vá em **Project ▸ Project Options ▸ Compiler Options ▸ Paths**.  
3. Em **Other unit files (-Fu)**, adicione o caminho da pasta `src`.  
   Exemplo:  
   `C:\opcb\src`

### 🧰 Pronto!

Após isso, as units do projeto estarão disponíveis para uso em seus projetos Delphi ou Lazarus.

---

### Classes e Interfaces

#### Builders

Builders são classes utilizadas para facilitar a instanciação de objetos.

> **Regra de nomes: builders usam `With*`, creators usam `Set*`.** Um **builder** (`TObjectBuilderBase` e descendentes) configura o objeto que vai construir com métodos `With*` (`WithOwner`, `WithName`, `WithParent`, `WithOwnerAndParent`, ...). Um **creator** (`TControlCreator`, `TComponentCreator`, `TMenuCreator`) configura o próprio estado com métodos `Set*` (`SetOwner`, `SetOwnerAndParent`, `SetSpace`, ...). As procedures não fluentes `SetName`/`SetOwner`/`SetTag`/`SetParent` de um builder são só os setters por trás das properties de `IComponentBuilder<T>`/`IControlBuilder<T>`. O que quebrava a regra está deprecated desde a 0.9 e sai na 1.0: os `WithOwner`/`WithParent`/`WithOwnerAndParent` dos creators e o `SetOwnerAndParent` do builder. Veja [MIGRATING.md](../MIGRATING.md).

![Diagrama de classes](img/builder-class-diagram.png)

##### IObjectBuilder

Interface base que define as operações de construção de objetos genéricos.

| Método | Retorno | Descrição |
|--------|----------|------------|
| `Build: TBuild` | `TBuild` | Cria e retorna uma nova instância do tipo genérico `TBuild`. |
| `AssignReference(var AReference: TBuild)` | `void` | Atribui a instância criada por `.Build` à variável informada. |
| `DiscardReferences` | `void` | Veja [`TObjectBuilderBase`](#tobjectbuilderbase) abaixo. |
| `ObjectClass` | `TObjectClass` | A classe concreta que `.Build` vai instanciar - legível via a interface (não só pela classe concreta do builder), pra código que só enxerga um `IObjectBuilder<TBuild>`/`IControlBuilder<TBuild>` conseguir decidir com base nela. Usado internamente por `TControlCreator.SetDefaultProp`. |
| `HasPendingProp(const APropName: string): Boolean` | `Boolean` | Se `APropName` já foi enfileirado via `WithProp` (não as propriedades tipadas dedicadas `With*`, que têm seu próprio `HasValue`). Usado internamente por `SetDefaultProp` pra não sobrescrever um valor explícito. |
| `AddPendingProp(const AProp: TPropertyValue)` | `void` | Equivalente não-fluente de `WithProp` (enfileira uma propriedade pra aplicar via RTTI no `.Build`), exposto na interface já que o próprio `WithProp` devolve `TSelf`, que não cabe numa interface genérica compartilhada. |

---
#### `TObjectBuilderBase`

Classe abstrata que implementa a interface `IObjectBuilder<TBuild>`
 e fornece a infraestrutura principal para construção de objetos no padrão Builder.
É responsável por criar, configurar e preparar instâncias do tipo genérico `TBuild`, permitindo o uso de métodos fluentes e operações de configuração customizadas.


| Método | Retorno | Descrição |
|--------|----------|------------|
`CreateObject: TBuild; virtual; abstract;`|TBuild|Método abstrato a ser implementado pelas classes derivadas. Deve criar uma nova instância através do construtor definido em `ObjectClass`. 
`ConfigureObject(AObject: TBuild); virtual;`||Atribui as propriedades definidas pelo builder ao objeto instanciado após o `.Build`. Deve ser sobrescrito pelas classes que estendem `TObjectBuilderBase`, mas sempre chamando `inherited ConfigureObject(AObject);`.
`ApplyPropPath(Instance: TObject; AProp: TPropertyValue);` ||	Aplica ao objeto instanciado com `.Build` um valor de propriedade via RTTI usando caminho hierárquico (`'Prop.SubProp'`). Exemplo: `'Font.Size'`.
`ApplyPendindProps(Instance: TObject);`	||Aplica ao objeto instanciado com `.Build` todas as propriedades pendentes armazenadas em FProperties via RTTI.
`SetupProc(AProcObj: TSetupProcObj<TBuild>); overload;`||Adiciona uma referencia a um procedimento de configuração de objeto definido pelo usuário. Procedimento será executado durante a execução do método `.Build`.
`SetupProc(ARefProc: TSetupRefProc<TBuild>); overload;`||Adiciona uma referencia a um procedimento de configuração de objeto definido pelo usuário. Procedimento será executado durante a execução do método `.Build`.
`Create; overload;`	||Construtor.
`Create(AClass: TObjectClass); overload;`	||Construtor que recebe como parâmetro a classe a ser instanciada.
`Create(AClass: TObjectClass; out Reference); overload;`	||Construtor que recebe como parâmetro a classe a ser instanciada. Recebe também como parâmetro uma referência de uma variável para receber a instância criada.
`Destroy; override;`	||Destrutor.
`AssignReference(out Reference);`	||Atribui o objeto criado por `.Build` ao parâmetro recebido. Mantém a referencia em uma lista.
`ResetReferences;`	||Limpa lista de referências.
`DiscardReferences;`	||Zera (define como `nil`) cada variável `out Reference` registrada via `.Assign`/os construtores `out Reference`, **sem** construir nada. Usado quando quem chamou desiste de construir de fato (ex.: `TControlCreator.Add` quando o grid já está cheio) e também internamente quando `.Build` lança exceção depois do objeto já ter sido criado - nos dois casos, evita que a variável `out Reference` fique com lixo/valor antigo ou apontando para um objeto prestes a ser liberado.
`Assign(out Reference): TSelf; overload;`	|`TSelf`|Atribui a referência e retorna a própria instância para uso fluente.
`WithProp(const APropName: string; const AValue: TValue): TSelf; overload;`	|`TSelf`|Define o valor de uma propriedade simples via RTTI.
`WithProp(const APropValue: TPropertyValue): TSelf; overload;`	|`TSelf`|Define uma propriedade do objeto via RTTI usando um registro TPropertyValue.
`WithPropObj(const APropName: string; AObj: TObject): TSelf; overload;`	|`TSelf`|Define uma propriedade do objeto via RTTI.
`WithPropSet(const APropName: string; const AValue: Integer): TSelf;`	|`TSelf`|Define uma propriedade de tipo set do objeto via RTTI.
`WithEvent(const AEventName: string; const AMethod: TMethod): TSelf; overload;`|`TSelf`|Define um evento do objeto via RTTI.
`WithEvent(const AEventName: string; const AInstance: TObject; const AMethod: Pointer): TSelf; overload;`|`TSelf`|Define um evento do objeto via RTTI.
`Setup(AProc: TSetupProcObjBuild): TSelf; overload;`	|`TSelf`|Adiciona um procedimento de configuração de objeto.
`Setup(AProc: TSetupRefProcBuild): TSelf; overload;`	|`TSelf`|Adiciona um procedimento de configuração de objecto.
`Build: TBuild;` |`TBuild`	|Cria, configura e retorna o objeto final do tipo `TBuild`.
`property ObjectClass:	TObjectClass`	||Retorna a classe associada à construção atual.

---
##### `TObjectBuilder`

Classe concreta que herda `TObjectBuilderbase`. Define tipo genérico `TBuild` como `TComponent`.

Exemplo de uso:

```pascal
uses
  OPCB;
  
type
  TMyClass = class
  private
    FBar: string;
    FFoo: Integer;
    procedure SetBar(const Value: string);
    procedure SetFoo(const Value: Integer);
  published
    property Foo: Integer read FFoo write SetFoo;
    property Bar: string read FBar write SetBar;
  end;

procedure TForm1.FormCreate(Sender: TObject);
var
  Builder: TObjectBuilder;
  MyObject: TMyClass;
begin
  Builder := TObjectBuilder.Create(TMyClass);

  try
    MyObject := Builder
      .WithProp('Foo', 10)
      .WithProp('Bar', 'bar')
      .Build as TMyClass;
  finally
    Builder.Free;
  end;

  with MyObject do
    ShowMessage(Format('%d - %s', [Foo, Bar]));
end;
```
---
#### `TObjectBuilder`

Classe concreta que herda de `TObjectBuilderBase<TObject, TObjectBuilder>`.

Fornece uma implementação genérica para construção de instâncias de `TObject`, permitindo criar objetos de qualquer classe derivada de `TObject` sem a necessidade de definir um tipo genérico específico.

É útil como builder universal para cenários onde o tipo concreto do objeto é determinado em tempo de execução.

Herança

    TObjectBuilder = class(TObjectBuilderBase<TObject, TObjectBuilder>)


| Método | Retorno | Descrição |
|--------|----------|------------|
`CreateObject: TObject; override;`|`TObject`|Cria uma nova instância do tipo `TObject` com base na classe definida em `FObjectClass`. Este método sobrescreve a implementação abstrata da classe base.
`Create; overload;`||Cria uma nova instância de TObjectBuilder associada à classe `TObject`.
`Create(out Reference); overload;`||Cria uma nova instância e atribui a referência do objeto construído à variável fornecida.
`Create(AClass: TObjectClass); overload;`	||Inicializa o builder associando-o a uma classe específica de objeto (`TObjectClass`).
`Create(AClass: TObjectClass; out Reference); overload;`	||Cria uma instância associada a uma classe e já atribui a referência de saída.

---

#### `IComponentBuilder`

A interface `IComponentBuilder<TBuild>` estende `IObjectBuilder<TBuild>`
 e define as operações específicas para construção de componentes (`TComponent` e descendentes).

Ela adiciona suporte ao gerenciamento de propriedades comuns de componentes — como `Name`, `Owner` e `Tag` —, permitindo que o processo de criação seja totalmente controlado de forma fluente e consistente.

Herança

    IComponentBuilder<TBuild> = interface(IObjectBuilder<TBuild>)

| Propriedade | Tipo | Descrição |
|--------|----------|------------|
`Name`|`string`|Define o nome do componente, equivalente à propriedade Name do TComponent.
`Tag`|	`NativeInt`|	Define o valor do identificador livre (Tag) associado ao componente.
`Owner`|`TComponent`|Define ou obtém o componente responsável por gerenciar o ciclo de vida do componente construído.

Métodos

| Propriedade | Tipo | Descrição |
|--------|----------|------------|
`GetName`|`string`|Retorna o nome a ser atribuído ao objeto a ser instanciado 
`SetName(AValue: string);`||Define o nome do componente a ser instanciado pelo `.Build`.
`GetTag`	|`NativeInt`|Retorna o valor da propriedade `Tag` a ser atribuída ao objeto instanciado.
`SetTag(AValue: NativeInt);`||Define o valor da propriedade `Tag` do objeto a ser instanciado.
`GetOwner`|`TComponent`|Retorna o `Owner` associado ao componente a ser instanciado.
`SetOwner(AValue: TComponent);`||Define o `Owner` responsável pelo ciclo de vida do componente a ser instanciado.

---

#### `TComponentBuilderBase`

Classe abstrata que estende `TObjectBuilderBase<TBuild, TSelf>`
 e implementa a interface `IComponentBuilder<TBuild>`.

Serve como base para todos os builders voltados à criação e configuração de componentes (TComponent e descendentes), adicionando suporte a propriedades típicas como `Name`, `Owner` e `Tag`.

Além disso, `TComponentBuilderBase` mantém a fluência dos métodos herdados da classe base (`TObjectBuilderBase`), preservando o retorno do tipo genérico `TSelf`.
Isso permite encadear chamadas entre os métodos herdados e os métodos específicos de componentes, garantindo uma experiência fluente, por exemplo:

```pascal
Builder
  .WithName('BtnOk')
  .WithTag(10)
  .WithProp('Caption', 'Confirmar')
  .Setup(SetupProc)
  .Build;
```

Herança

    TComponentBuilderBase<TBuild, TSelf> = class(TObjectBuilderBase<TBuild, TSelf>, IComponentBuilder<TBuild>)

Campos protegidos
| Propriedade | Tipo | Descrição |
|--------|----------|------------|
`FName`	|string|	Armazena o nome do componente.
`FTag`	|NativeInt|	Armazena o valor de identificação livre do componente.
`FOwner`	|TComponent|	Armazena o componente que será o owner da instância criada.

Métodos protegidos
| Propriedade | Descrição |
|----------|------------|
`ConfigureObject(AObject: TBuild); override;`|	Executa a configuração adicional do componente após sua criação, aplicando `Name`, `Tag` e `Owner` conforme definidos.

Métodos públicos
| Método | Tipo | Descrição |
|--------|----------|------------|
`Create(AClass: TComponentClass; const AName: string=''); overload;`	||Construtor. Cria o builder para um tipo de componente e opcionalmente define o nome inicial.
`Create(AClass: TComponentClass; const AName: string; out Reference); overload;`	||Construtor. Cria o builder para um tipo de componente, define o nome e atribui a referência do objeto criado.
`Create(AClass: TComponentClass; out Reference); overload;`	||Construtor. Cria o builder e atribui a referência sem definir o nome.
`GetName`|`string`|Retorna o nome atual configurado para o componente.
`GetOwner: TComponent;`	||Retorna o owner atualmente associado ao componente.
`GetTag`	|`NativeInt`|Retorna o valor atual configurado para a propriedade `Tag`.
`SetName(AValue: string);`	||Define o nome do componente que será atribuído durante a construção.
`SetOwner(AValue: TComponent);`	||Define o owner responsável pelo ciclo de vida do componente.
`SetTag(AValue: NativeInt);`	||Define o valor da propriedade `Tag` do componente.
`WithName(AName: string)`|`TSelf`|	Define o nome do componente e retorna a própria instância (método fluente).
`WithTag(ATag: NativeInt)`|`TSelf`|	Define o valor da propriedade `Tag` e retorna a própria instância (método fluente).

Propriedades
| Propriedade | Tipo | Descrição |
|--------|----------|------------|
`Name`	|`string`|	Nome do componente a ser criado.
`Tag`|	`NativeInt`|	Valor numérico associado ao componente.
`Owner`	|`TComponent`|	Componente owner responsável pela instância criada.

---
#### `TComponentBuilder`

A classe `TComponentBuilder` é uma especialização concreta da classe genérica `TComponentBuilderBase`, projetada para facilitar a criação de instâncias de `TComponent` (ou de qualquer descendente) de forma fluente e configurável.

Ela oferece construtores sobrecarregados que permitem:

* Criar o componente sem nome nem referência.
* Criar o componente com nome definido.
* Criar o componente atribuindo automaticamente a instância a uma variável externa.

O método protegido `CreateObject` é sobrescrito para realizar a instanciação efetiva do componente, utilizando o tipo informado no construtor.

Assim como as demais classes Builder da biblioteca, `TComponentBuilder` mantém a fluência herdada dos métodos da classe base (`TComponentBuilderBase`), permitindo encadeamento de chamadas com retorno do tipo `TSelf`.

Isso significa que métodos herdados e específicos podem ser combinados livremente, proporcionando uma construção legível e expressiva.

| Construtor | Descrição |
|--------|------------|
`Create`|	Cria o builder sem parâmetros, utilizando como classe a ser instanciada `TComponent`.
`Create(AClass: TComponentClass; const AName: string = '')`|	Cria o builder para a classe informada, opcionalmente definindo o nome do componente.
`Create(AClass: TComponentClass; const AName: string; out Reference)`|Cria o builder e atribui a instância criada à variável `Reference`.
`Create(AClass: TComponentClass; out Reference)`|Cria o builder atribuindo a instância criada à variável `Reference`, sem definir nome.
`New<T>(out ARef: T; const AName: string = '')`|Alternativa tipada a `Create(AClass, out Reference)`: a classe vem do tipo de `ARef`, então um tipo errado é erro de compilação. O Delphi infere o `T`: `TComponentBuilder.New(MinhaVar)`. FPC 3.2.2: `TComponentBuilder.specialize New<TOpenDialog>(MinhaVar)`.

Método
| Método | Tipo | Descrição |
|--------|----------|------------|
`CreateObject: TComponent`|`TComponent`|Sobrescreve o método base para instanciar o componente informado em `AClass`.

---
#### `IControlBuilder`

A interface `IControlBuilder<TBuild>` estende `IComponentBuilder<TBuild>`
, acrescentando suporte às propriedades e eventos típicos de controles visuais (`TControl` e descendentes).

Ela define os métodos de acesso (`get/set`) e propriedades opcionais que permitem configurar dinamicamente aspectos visuais, como posição, dimensões, alinhamento, texto e eventos, sem necessidade de interação direta com o formulário ou arquivos .dfm/.lfm.

O uso de tipos opcionais (`TOptionalString`, `TOptionalSingle`, `TOptionalAlign`) permite distinguir entre valores definidos explicitamente e valores padrão herdados do controle, tornando o builder mais seguro e previsível em cenários de inicialização parcial.

**Principais propriedades**
| Propriedade | Tipo | Descrição |
|--------|----------|------------|
`Caption`	|`TOptionalString`|	Define o texto de exibição do controle (quando aplicável).
`Text`	|`TOptionalString`|	Define o conteúdo textual, usado em controles de entrada como `TEdit` ou `TMemo`.
`Align`	|`TOptionalAlign`|	Define o alinhamento do controle dentro do container (`alTop`, `alLeft`, etc.).
`Width`	|`TOptionalSingle`|	Largura do controle em pixels.
`Height`	|`TOptionalSingle`|	Altura do controle em pixels.
`Top`	|`TOptionalSingle`|	Posição vertical relativa ao container.
`Left`	|`TOptionalSingle`|	Posição horizontal relativa ao container.
`Parent`	|`TWinControl`|	Container pai onde o controle será inserido.
`OnClick`	|`TNotifyEvent`|	Define o evento de clique do controle.

**Métodos definidos**
| Propriedade | Descrição |
|--------|---------------|
`Get/SetAlign`	|Obtém ou define o alinhamento do controle.
`Get/SetCaption`	|Obtém ou define o texto de exibição.
`Get/SetText`	|Obtém ou define o conteúdo textual do controle.
`Get/SetHeight`	|Obtém ou define a altura.
`Get/SetWidth`	|Obtém ou define a largura.
`Get/SetTop`	|Obtém ou define a posição vertical.
`Get/SetLeft`	|Obtém ou define a posição horizontal.
`Get/SetParent`	|Define o container pai (`TWinControl`).
`Get/SetOnClick`	|Define o manipulador do evento `OnClick`.

---

#### `TControlBuilderBase`

A classe `TControlBuilderBase<TBuild, TSelf>` é uma classe abstrata que implementa `IControlBuilder<TBuild>` e estende `TComponentBuilderBase<TBuild, TSelf>`.

Ela fornece uma implementação fluente e genérica para a construção e configuração de controles visuais (`TControl` e descendentes), tanto no Delphi quanto no Lazarus.

Por meio de métodos encadeáveis (`With`), é possível definir propriedades como posição, tamanho, alinhamento, texto, e eventos sem depender de formulários ou arquivos .dfm/.lfm.
Essa classe mantém a fluência de chamadas herdada da hierarquia base — todos os métodos retornam TSelf, permitindo composições como:
```pascal
TControlBuilder.Create(TButton)
  .WithName('BtnSave')
  .WithCaption('Salvar')
  .WithAlign(alBottom)
  .WithOnClick(@OnSaveClick)
  .Build;
```  

**Principais propriedades**
| Propriedade | Tipo |Descrição |
|--------|--------|---------------|
`Parent`	|`TWinControl`|	Define o container onde o controle será inserido.
`Caption`	|`TOptionalString`|	Texto de exibição do controle (quando aplicável).
`Text`	|`TOptionalString`|	Conteúdo textual (ex.: `TEdit.Text`).
`Align`	|`TOptionalAlign`|	Alinhamento do controle no container (`alTop`, `alClient`, etc.).
`Width`	|`TOptionalSingle`|	Largura do controle em pixels.
`Height`	|`TOptionalSingle`|	Altura do controle em pixels.
`Top`	|`TOptionalSingle`|	Posição vertical relativa ao container.
`Left`	|`TOptionalSingle`|	Posição horizontal relativa ao container.
`OnClick`	|`TNotifyEvent`|	Evento disparado quando o controle é clicado.

**Métodos de configuração (fluentes)**
| Método | Descrição |
|--------|---------------|
`WithAlign(AAlign)`	|Define o alinhamento (`TAlign` ou `TAlignLayout`, conforme o framework).
`WithName(AName)`	|Define o nome (`Name`) do controle.
`WithTag(ATag)`	|Define o identificador numérico (`Tag`).
`WithWidth(AWidth)`	|Define a largura.
`WithHeight(AHeight)`	|Define a altura.
`WithWidthAndHeight(AWidth, AHeight)`	|Define largura e altura simultaneamente.
`WithTop(ATop)`	|Define a posição vertical.
`WithLeft(ALeft)`	|Define a posição horizontal.
`WithCaption(ACaption)`	|Define o texto de exibição (`Caption`).
`WithText(AText)`	|Define o conteúdo textual (`Text`).
`WithOnClick(AOnClick)`	|Define o evento de clique (`OnClick`).
`WithOwnerAndParent(AOwner, AParent)`	|Define o owner e o parent numa chamada só. (`SetOwnerAndParent`, o espelho dele nos builders desde a 0.1, está deprecated desde a 0.9.)

**Métodos herdados e sobrescritos**
| Método | Descrição |
|--------|---------------|
`ConfigureObject(AObject: TBuild)`	|Sobrescreve o método base para aplicar as propriedades visuais configuradas.
`Create`	|Construtor padrão, inicializa a instância definindo `TControl` como Classe a ser instanciada.
`Get/Set*`	|Implementações dos acessores da interface `IControlBuilder<TBuild>`.

**Observações**

* Mantém fluência total com os métodos da classe base (TComponentBuilderBase e TObjectBuilderBase), graças ao uso do tipo genérico TSelf.
* É compatível com Delphi (VCL/FM) e Lazarus (LCL), adaptando o tipo Align conforme o framework ativo (`TAlign` ou `TAlignLayout`).
* Permite que componentes sejam criados inteiramente via código, reduzindo a dependência de formulários visuais.
* É a base para builders concretos como TControlBuilder e outros builders especializados (`TButtonBuilder`, `TPanelBuilder`, etc.).

---
#### `TControlBuilder`

A classe `TControlBuilder` é a implementação concreta de `TControlBuilderBase<TBuild, TSelf>`, especializada para o tipo TControl.

Ela serve como um builder universal de controles visuais, permitindo instanciar dinamicamente qualquer classe descendente de TControl (como `TButton`, `TPanel`, `TEdit`, etc.) com configuração fluente.

Estrutura 

```pascal
TControlBuilder = class(TControlBuilderBase<TControl, TControlBuilder>)
protected
  function CreateObject: TControl; override;
public
  constructor Create; overload;
  constructor Create(AClass: TControlClass; const AName: string=''); overload;
  constructor Create(AClass: TControlClass; const AName: string; out Reference); overload;
  constructor Create(AClass: TControlClass; out Reference); overload;
end;
```


**Descrição**

A classe implementa o método `CreateObject`, responsável por instanciar o controle informado no construtor. É ideal para cenários em que se deseja criar e configurar controles sem precisar declarar uma classe de builder específica, mantendo a flexibilidade e o estilo fluente da biblioteca OPCB.

Principais Construtores
| Método | Descrição |
|--------|---------------|
`Create`	|Cria um builder genérico, definindo a classe de instanciação como `TControl`.
`Create(AClass: TControlClass; const AName: string='')`	|Cria um builder para a classe especificada (`TButton`, `TPanel`, etc.), opcionalmente atribuindo um nome.
`Create(AClass: TControlClass; const AName: string; out Reference)`	|Igual ao anterior, mas retorna a referência do controle criado.
`Create(AClass: TControlClass; out Reference)`	|Variante sem nome inicial, mas com retorno por referência.
`New<T>(out ARef: T; const AName: string = '')`	|Alternativa tipada a `Create(AClass, out Reference)`: a classe vem do tipo de `ARef`, então um tipo errado é erro de compilação. O Delphi infere o `T`: `TControlBuilder.New(MinhaVar)`. FPC 3.2.2: `TControlBuilder.specialize New<TEdit>(MinhaVar)`.

**Exemplo de uso**
```pascal
uses
  OPCB.ControlBuilder;

var
  Btn: TButton;
begin
  TControlBuilder.Create(TButton, 'BtnOk', Btn)
    .WithCaption('OK')
    .WithAlign(alRight)
    .WithWidthAndHeight(100, 30)
    .WithOnClick(@OnOkClick)
    .Build;
end;
```

**Observações**

* Mantém fluência completa com os métodos herdados de TControlBuilderBase
 e classes anteriores na hierarquia.
* Evita a necessidade de classes específicas quando não há comportamento adicional a sobrescrever.
* Ideal para criação dinâmica de UI em frameworks compatíveis (VCL, LCL e FMX).

---
#### `TButtonBuilder`

`TButtonBuilder` é um builder especializado para `TButton` (e descendentes), declarado na unit separada `OPCB.Builders`, não na unit principal `OPCB`. Adiciona duas propriedades fluentes específicas de botão além de tudo que `TControlBuilderBase` já oferece.

Herança

    TButtonBuilder = class(TControlBuilderBase<TButton, TButtonBuilder>)

**Construtores**

| Construtor | Descrição |
|--------------|-------------|
| `Create(const AName: string = '')` | Cria o builder usando o próprio `TButton` como classe a instanciar. |
| `Create(AClass: TButtonClass; const AName: string = '')` | Cria o builder para uma classe descendente específica de `TButton`. |
| `Create(AClass: TButtonClass; const AName: string; out Reference)` | Igual ao anterior, e atribui a instância criada a `Reference`. |
| `Create(AClass: TButtonClass; out Reference)` | Igual ao anterior, sem definir um nome inicial. |

**Métodos fluentes**

| Método | Retorno | Descrição |
|--------|--------|-------------|
| `WithModalResult(AModalResult: Integer)` | `TButtonBuilder` | Define o `ModalResult` do botão (ex.: `mrOk`, `mrCancel`) - comum em botões de diálogo. |
| `WithEnabled(AEnabled: Boolean)` | `TButtonBuilder` | Define o estado `Enabled` do botão. |

**Exemplo**
```pascal
Creator.Add(TButtonBuilder.Create(TButton, 'BtnOk')
  .WithCaption('OK')
  .WithModalResult(mrOk)
);
```

---
#### `IMenuBuilder`

A interface `IMenuBuilder\<TBuild\>` estende `IComponentBuilder\<TBuild\>`
, fornecendo a estrutura necessária para builders voltados a componentes do tipo `TMenu` (como `TMainMenu`, `TPopupMenu` e derivados).

Atualmente, não adiciona novos membros além dos herdados, mas serve como ponto de extensão para futuras especializações.

**Observação**

Mesmo sem declarar métodos adicionais, o uso de uma interface separada traz benefícios de tipagem genérica e semântica, permitindo que outros builders e creators possam reconhecer menus de forma específica (por exemplo, `TMenuItemBuilder`).

---

#### `TMenuBuilderBase`

A classe abstrata `TMenuBuilderBase\<TBuild, TSelf\>` é a implementação base da interface `IMenuBuilder\<TBuild\>`.
Ela herda toda a infraestrutura de TComponentBuilderBase
, mantendo o estilo fluente e os mecanismos de configuração e construção já padronizados na hierarquia da biblioteca.

---

#### `TMenuBuilder` 

A classe TMenuBuilder é a implementação concreta de TMenuBuilderBase<TBuild, TSelf>, especializada para o tipo TMenu.


| Construtor                             | Uso                                                                |
| -------------------------------------- | ------------------------------------------------------------------ |
| `Create`                               | Cria o builder com o tipo padrão `TMenu`.                          |
| `Create(AClass: TMenuClass)`           | Cria um menu de uma classe específica (por exemplo, `TPopupMenu`). |
| `Create(AClass, AName)`                | Define o nome do componente ao criá-lo.                            |
| `Create(AClass, AName, out Reference)` | Cria e já fornece uma referência para uso externo.                 |
| `Create(AClass, out Reference)`        | Cria com referência, sem nome.                                     |
| `New<T>(out ARef: T; const AName: string = '')` | Alternativa tipada a `Create(AClass, out Reference)`: a classe vem do tipo de `ARef`, então um tipo errado é erro de compilação. O Delphi infere o `T`: `TMenuBuilder.New(MinhaVar)`. FPC 3.2.2: `TMenuBuilder.specialize New<TPopupMenu>(MinhaVar)`. |

---

#### `IMenuItemBuilder`


Essa interface define o contrato para a construção de itens de menu, como `TMenuItem`.

| Propriedade  | Tipo               | Função                                                          |
| ------------ | ------------------ | --------------------------------------------------------------- |
| `Caption`    | `TOptionalString`  | Define o texto exibido no item de menu.                         |
| `ImageIndex` | `TOptionalInteger` | Define o índice da imagem associada, se houver um `TImageList`. |
| `OnClick`    | `TNotifyEvent`     | Define o evento de clique do item.                              |

---

#### `TMenuItemBuilderBase`

`TMenuItemBuilderBase` fornece uma base genérica para construção fluente de itens de menu (`TMenuItem`), herdando toda a infraestrutura de criação e configuração de componentes oferecida por `TComponentBuilderBase`.

| Campo         | Tipo               | Descrição                                   |
| ------------- | ------------------ | ------------------------------------------- |
| `FCaption`    | `TOptionalString`  | Armazena o texto do item de menu.           |
| `FImageIndex` | `TOptionalInteger` | Define o índice da imagem associada.        |
| `FOnClick`    | `TNotifyEvent`     | Armazena o manipulador do evento de clique. |

**Métodos**

| Método                        | Descrição                                 |
| ----------------------------- | ----------------------------------------- |
| `WithCaption(ACaption)`       | Define o texto a ser exibido.             |
| `WithImageIndex(AImageIndex)` | Define o índice da imagem associada.      |
| `WithOnClick(AOnClick)`       | Define o manipulador de evento `OnClick`. |

---

#### `TMenuItemBuilder`

`TMenuItemBuilder` é a implementação concreta e pronta para uso do builder para objetos `TMenuItem` e descendentes.
Ela herda toda a lógica de configuração da classe base `TMenuItemBuilderBase`, oferecendo um ponto de entrada simples e direto para a criação fluente de itens de menu no Delphi ou Lazarus.

A classe segue a mesma hierarquia dos outros builders da biblioteca:
```
TObjectBuilderBase
  └── TComponentBuilderBase
        └── TMenuItemBuilderBase
              └── TMenuItemBuilder ← implementação concreta
```

**Construtores**

| Construtor                             | Uso típico                                                          |
| -------------------------------------- | ------------------------------------------------------------------- |
| `Create`                               | Criação padrão com `TMenuItem` como classe base.                    |
| `Create(AClass: TMenuItemClass)`       | Permite construir descendentes de `TMenuItem` (ex.: `TMenuItemEx`). |
| `Create(AClass, AName)`                | Define nome de design-time ao instanciar.                           |
| `Create(AClass, AName, out Reference)` | Cria e retorna a referência do objeto instanciado.                  |
| `Create(AClass, out Reference)`        | Cria e retorna referência sem nome pré-definido.                    |
| `New<T>(out ARef: T; const AName: string = '')` | Alternativa tipada a `Create(AClass, out Reference)`: a classe vem do tipo de `ARef`, então um tipo errado é erro de compilação. O Delphi infere o `T`: `TMenuItemBuilder.New(MinhaVar)`. FPC 3.2.2: `TMenuItemBuilder.specialize New<TMenuItem>(MinhaVar)`. |

---









#### TComponentCreator

`TComponentCreator` permite centralizar a criação de múltiplos componentes e manter um registro interno das instâncias criadas, possibilitando recuperá-las posteriormente.

---

**Campos privados**

| Campo | Tipo | Descrição |
|-------|------|------------|
| `FOwner` | `TComponent` | Define o *Owner* dos componentes adicionados por meio do método `Add`. |
| `FRegistryContextHandle` | `IRegistryContextHandle` | Indica o *ContextHandle* utilizado para registrar os componentes criados. Permite compartilhar o registro com outros *Creators*, como `TControlCreator`, `TMenuCreator`, etc. |

---

**Métodos privados**

| Método | Retorno | Descrição |
|---------|----------|-----------|
| `GetComponentRegistry` | `TComponentRegistry` | Retorna o registro de componentes associado ao `FRegistryContextHandle`. |
| `GetComponents` | `TComponentList` | Retorna a lista de componentes vinculada ao registro a partir do `FRegistryContextHandle`. |
| `GetItem(const AName: string)` | `TComponent` | Retorna um componente da lista pelo nome, desde que ele tenha sido nomeado. |

---

**Construtores**

| Construtor | Uso típico |
|-------------|-------------|
| `Create(ARegistryContextKey: string = '')` | Instancia um novo `TComponentCreator`. Se `ARegistryContextKey` for informado, utilizará o registro existente com o mesmo nome; caso contrário, criará um novo. Se a chave não for informada, uma chave exclusiva aleatória será gerada, resultando em um novo registro. |
| `Create(ARegistryContextHandle: IRegistryContextHandle)` | Instancia um `TComponentCreator` reutilizando um registro de componentes existente, obtido via `ARegistryContextHandle`. |

---

**Métodos públicos**

| Método | Retorno | Descrição |
|---------|----------|-----------|
| `External(const AProc: TComponentCreatorObjProc)` | `TComponentCreator` | Permite a injeção de código externo por meio de uma *procedure* do tipo `TComponentCreatorObjProc`. |
| `External(const AProc: TComponentCreatorProc)` | `TComponentCreator` | Permite a injeção de código externo por meio de uma *procedure* do tipo `TComponentCreatorProc`. |
| `GetComponent<T: TComponent>(const AName: string): T; overload;` | `T` | Método genérico que tenta retornar um componente pelo seu nome. |
| `GetComponent(const AName: string): TComponent;` | `TComponent` | Retorna um componente pelo nome informado. |
| `WithOwner(AOwner: TComponent)` ⚠️ *deprecated* | `TComponentCreator` | Deprecated, use `.SetOwner`. |
| `SetOwner(AOwner: TComponent)` | `TComponentCreator` | Método fluente que define o *Owner* a ser utilizado nos componentes adicionados via `.Add`. |
| `Add(AComponentBuilder: IComponentBuilder<TComponent>)` | `TComponentCreator` | Método fluente que adiciona um novo componente a partir de um `TComponentBuilder`. |

---

**Propriedades**

| Propriedade | Tipo | Função |
|--------------|------|---------|
| `Registry` | `TComponentRegistry` | Retorna o `TComponentRegistry` utilizado para armazenar os componentes criados. |
| `Items[const AName: string]` | `TComponent` | Retorna um componente do registro a partir do seu nome. |

---

**Exemplo**
```pascal
var
  Creator: TComponentCreator;
  CDS: TClientDataSet;
  DS: TDataSource;
begin
  Creator := TComponentCreator.Create;

  try
    Creator
      .SetOwner(Self)
      .Add(TComponentBuilder.Create(TClientDataSet, CDS))
      .Add(TComponentBuilder.Create(TDataSource, DS));

    DS.DataSet := CDS;
  finally
    Creator.Free;
  end;
end;
```
---

#### TControlCreator

TControlCreator permite centralizar a criação de múltiplos Controles e manter um registro interno das instâncias criadas, possibilitando recuperá-las posteriormente.

TControlCreator foi desenhada para facilitar a criação de controles visuais e posicioná-los na tela sem a necessidade de arrastar componentes na tela através da IDE em tempo de design.

**Campos privados**

| Campo | Tipo | Descrição |
|-------|------|------------|
| `FOwner` | `TComponent` | Define o *Owner* dos controles adicionados por meio do método `.Add`. |
| `FRegistryContextHandle` | `IRegistryContextHandle` | Indica o *ContextHandle* utilizado para registrar os componentes criados. Permite compartilhar o registro com outros *Creators*, como `TControlCreator`, `TMenuCreator`, etc. |
|`FGroups`|`TControlGroupMap`|`TControlGroupMap = TDictionary<string, TControlList>;`. <br> Permite adicionar os controles em grupos específicos para posterior recuperação de controle com base nos grupos pertencentes. Também são utilizados para determinar os limites (*Bounds*) ocupados por um grupo de controles. 
|`FLevelStack`|`TControlCreatorLevelStack`|`TControlCreatorLevelStack = TObjectList<TControlCreatorLevel>;` <br>Pilha que armazena informações dos níveis (*levels*). Chamadas aos métodos `.SubLevel` e `.SuperLevel` adicionam e removem, respectivamente,  *levels* na pilha. O *level* no topo é o *level* corrente. <br><br>Um level é um objeto da classe `TControlCreatorLevel` que contém as informações de `Direction`, `CurrentTop`, `CurrentLeft`, `VerticalSpace`, `HorizontalSpace`, `MaxControlHeight`, `MaxControlWidht`, entre outras propriedades utilizadas para controlar o posicionamento e tamanho dos controles conforme são adicionados através dos métodos `.Add`.|

**Métodos Privados**
| Método | Retorno | Descrição |
|---------|----------|-----------|
|`GetControls`|`TControlList`|Retorna lista de controles adicionados via `.Add`|
|`MoveTopLeftAfterControl (AControl: TControl)`||Move `CurrentTop` e `CurrentLeft` do `level` corrente após o `AControl`. Se `Direction` for `cpdVertical` `Top` e `Left` ficarão a direita do controle, se for `cpdHorizontal` ficarão abaixo do controle. <br>O cálculo do posicionamento leva em consideração também as propriedades `VerticalSpace` e `HorizontalSpace` do *level* corrente e também a propriedade `Align` de `AControl`. |
|`MoveTopLeftAfterRect(const ARect: TRect;AAlign: TAlign);`||Mesmo do anterior, mas considerando `ARect`. <br>`AAlign` = `alTop` aplica a mudança apenas para `Top`. <br> `AAlign` = `alLeft` aplica a mudança apenas para `Left`. <br> `AAlign` = `alNone` aplica a mudança apenas para `Top` e `Left`. <br> No `FMX` os tipos de `AAlign` são tratados conforme o *framework*. |
|`MoveTopLeftAfterBound(ABounds: TControlGroupBounds)`||Mesmo do Anterior, mas considerando objeto do tipo `TControlGroupBounds`.|
|`AddToGroups(AControl: TControl; const AGroups: array of string)`||Adiciona o controle a um ou mais grupos definidos em `AGroups`.|
|`GetGroupBounds(const AGroupName: string)`|`TControlGroupBounds`|Retorna um `record` do tipo `TControlGroupBounds` com informações de dimensões de um grupo de controles.|
|`GetCurrenteLevel`|`TControlCreatorLevel`|Retorna o nível (*level*) atual|
|`GetContentWidth`|`Single`|Retorna a largura ocupada por todos os controles adicionados. Utiliza tipo `Single` para melhor compatiblidade com o *framework Firemonkey*.|
|`GetFContentHeight`|`Single`|Retorna a altura ocupada por todos os controles adicionados. Utiliza tipo `Single` para melhor compatiblidade com o *framework Firemonkey*.|
|`GetComponentRegistry`|`TComponentRegistry`|Retorna o objeto de registro dos componentes adicionados. Esse objeto é definido na chamada do construtor pelo parâmetro `ARegistryContextKey` ou pelo parâmetro `ARegistryContextHandle`. Diferentes *Creators* podem compartilhar um mesmo Registro de seus componentes.|
|`GetItem(const AName: string)`|`TControl`|Retorna o Controle identificado por `AName`.|
|`ApplyDefaultControlSize(AControl: TControl)`||`TControlCreator` possui os campos opcionais `ControlHeight` e `ControlWidth` que podem ser usados para definir valores padrões para qualquer Controle adicionado via `.Add`. `ApplyDefaultControlSize` Aplica esses valores padrões aos controles ao serem adicionados. Não é usado para um controle numa célula do grid: ali o tamanho padrão entra antes do cálculo do retângulo da célula (ver [Modo grid: tamanho do controle](#modo-grid-tamanho-do-controle-e-o-que-vem-depois-do-grid)).
|`PlaceControlInGridCell(AControl: TControl; const ACell: TRect)`||Posiciona o controle, depois de construído, na sua célula do grid a partir do tamanho que ele de fato tem (uma dimensão esticada fica como está). Necessário quando o builder não tinha tamanho numa dimensão: o controle fica com o seu, conhecido só depois de construído.
|`MoveFlowPastRect(const ARect: TRect)`||Faz o que vem depois no level corrente começar depois de `ARect` (à direita, abaixo, e depois dele após um `Break`). Usado por `GridFinish` com a área das células ocupadas do grid.
|`CanAddToGrid`|`Boolean`|Valida se um novo controle a ser criado pode ser adicionado ao Grid. É preciso que `TControlCreator` esteja no modo Grid e exista célula disponível para inclusão.

**Construtores**
| Construtor | Uso típico |
|-------------|-------------|
| `Create(ARegistryContextKey: string = '')` | Instancia um novo `TControlCreator`. Se `ARegistryContextKey` for informado, utilizará o registro existente com o mesmo nome; caso contrário, criará um novo. Se a chave não for informada, uma chave exclusiva aleatória será gerada, resultando em um novo registro. |
| `Create(ARegistryContextHandle: IRegistryContextHandle)` | Instancia um `TControlCreator` reutilizando um registro de componentes existente, obtido via `ARegistryContextHandle`. |

**Métodos públicos**
| Método | Retorno | Descrição |
|---------|----------|-----------|
|`GetControl<T: TControl>(const AName: string)`|`T`|Método genérico que retorna um controle a partir do nome. É necessário identificar o tipo do controle.|
|`GetControl(const AName: string)`|`TControl`|Retorna um Controle a partir do nome.
|`GetControlsBounds(AControlsNames: array of string)`|`TControlGroupBounds`|Retorna um objeto `TControlGroupBounds` contendo os limites (bounds - Top, Left, Heigth e Width) de um grupo de controles identificados pelo nome.
|`GetNamedControl(const AName: string)`|`TControl`|Retorna um controle pelo seu nome.
|**Métodos** Definidos na classe Helper |
|`SetupControlBuilderForGridMode<TBuild>(AControlBuilder: IControlBuilder<TBuild>; out ACell: TRect; out AHasCell: Boolean)`||Quando um controle é adicionado via `.Add` no modo Grid, `AControlBuilder` é ajustado para representar os tamanhos e posições corretas para a célula onde está sendo inserido. Devolve a célula em `ACell` (`AHasCell` = `True` quando há uma), para o controle ser posicionado de novo com `PlaceControlInGridCell` depois de construído.
|`CreateControl<TBuild>(ABuilder: IControlBuilder<TBuild>; AOwner: TComponent = nil)`|`TBuild`|Instancia o controle adicionado via `.Add`. Antes de chamar o método `.build` do objeto `Builder` faz os ajustes necessários para definição de tamanho e posição conforme modo e configurações.
|`External(const AProc: TControlCreatorObjProc)`|`TControlCreator`|Permite injetar um procedure do tipo `TControlCreatorObjProc` que recebe como parâmetro o próprio objeto `TControlCreator`.<br><br>`TControlCreatorObjProc = procedure(const ABuiler: TControlCreator) of object;`
|`External(const AProc: TControlCreatorProc)`|`TControlCreator`|Permite injetar um procedure do tipo `TControlCreatorProc` que recebe como parâmetro o próprio objeto `TControlCreator`.<br><br>`TControlCreatorProc = {$IFNDEF FPC}reference to{$ENDIF} procedure(ABuiler: TControlCreator);`
|`WithOwnerAndParent(AOwner: TComponent; AParent: TWinControl)` ⚠️ *deprecated*|`TControlCreator`|Deprecated, use `.SetOwnerAndParent`. (No FMX, `AParent` é um `TFmxObject`.)
|`SetOwnerAndParent(AOwner: TComponent; AParent: TWinControl)`|`TControlCreator`|Método fluente que define o `Owner` e o `Parent` inicial usados nos controles adicionados depois - normalmente a primeira chamada da cadeia. (No FMX, `AParent` é um `TFmxObject`.)
|`WithParent(AParent: TWinControl)` ⚠️ *deprecated*|`TControlCreator`|Deprecated, use `.SetParent`.
|`SetParent(AParent: TWinControl)`|`TControlCreator`|Método fluente que define o `Parent` usado nos controles adicionados depois, sem mexer no `Owner`.
|`SetSpace(AVerticalSpace, AHorizontalSpace: Single)`|`TControlCreator`|Define os espaçamentos horizontais e verticais entre os controles adicionados no Level Corrente.
|`SubLevel(AGroupName: string='')`|`TControlCreator`|Inicia um novo nível na stack level sem vincular a um container. `FLevelStack.Add(CurrentLevel.Clone);`. Se `AGroupName` for informado, os controles adicionados serão vinculados ao Grupo passado como parâmetro. 
|`SubLevel(ADirection: TControlCreatorDirection; AGroupName: string='')`|`TControlCreator`|Mesmo que o anterior, mas definindo nova direção.
|`SubLevel(AControlBuilder: TControlBuilder; AGroupName: string='')`|`TControlCreator`|Mesmo que anterior, mas definindo um container, como TPanel por exemplo - o container é criado e vira o `Parent` do novo level. Se informado `AGroupName` vincula os controles adicionados a esse grupo. 
|`SubLevel<TBuild: class>(AControlBuilder: IControlBuilder<TBuild>; AGroupName: string='')`|`TControlCreator`|Mesmo que os métodos anteriores. É Genérico para permitir que classes diferentes de `TControlBuilder` sejam utilizadas também, desde que implementem `IControlBuilder`
|`SubLevel(...)` — combinações com direção/builder|`TControlCreator`|As quatro formas acima também combinam com um parâmetro explícito `ADirection: TControlCreatorDirection` (ex.: `SubLevel(AControlBuilder, ADirection, AGroupName)`), totalizando 6 overloads de `SubLevel`.
|`SuperLevel`|`TControlCreator`|Volta ao level anterior (ou acima). Lança exceção se chamado sem ter pra onde voltar.
|`SiblingSubLevel(...)` — ~12 overloads|`TControlCreator`|Atalho para `.SuperLevel` seguido de `.SubLevel(...)` (opcionalmente dando `.Break` antes) - fecha o level atual e abre imediatamente um level *irmão*, numa chamada só. Existe nas mesmas combinações do `SubLevel` (com/sem builder, com/sem `ADirection` explícito), mais um parâmetro extra `ABreak: Boolean` pra controlar se o level pai deve quebrar de linha antes de abrir o irmão. É essa família que causa a "explosão de overloads" mencionada abaixo - prefira o overload com `TControlCreatorSiblingSubLevelOptions` pra qualquer coisa além do caso mais simples.
|`SiblingSubLevel(const AOptions: TControlCreatorSiblingSubLevelOptions)`|`TControlCreator`|Igual ao anterior, mas recebendo um único valor de opções encadeável em vez de um overload dedicado por combinação de parâmetro - veja [`TControlCreatorSiblingSubLevelOptions`](#tcontrolcreatorsiblingsubleveloptions) abaixo. Também disponível combinado com um builder: `SiblingSubLevel<TBuild>(AControlBuilder, AOptions)` / `SiblingSubLevel(AControlBuilder: TControlBuilder, AOptions)`.
|`SiblingSubLevelWithBreak(...)` ⚠️ *deprecated* — 6 overloads|`TControlCreator`|Atalho deprecated para `SiblingSubLevel(..., ABreak: True)` - só existia pra fixar `ABreak` como `True`. Use `SiblingSubLevel(..., True)` ou `SiblingSubLevel(TControlCreatorSiblingSubLevelOptions.Create.WithBreak)`.
|`SetVerticalSpace(AVerticalSpace: Single)`|`TControlCreator`|Define o espaçamento vertical entre os controles adicionados.
|`SetHorizontalSpace(AHorizontalSpace: Single)`|`TControlCreator`|Define o espaçamento horizontal entre os controles adicionados.
|`SetTop(ATop: Single)`|`TControlCreator`|Define o Top - em CurrentLevel - do próximo controle a ser adicionado. Define também o `InicialTop` que é utilizado para definir a nova posição de Top  ao chamar o `.Break`, `.BreakLine` ou `.BreakColumn`.
|`SetLeft(ALeft: Single)`|`TControlCreator`|Define o Left - em CurrentLevel - do próximo controle a ser adicionado. Define também o `InicialLeft` que é utilizados para definir a nova posição de Left ao chamar o `.Break`, `.BreakLine` ou `.BreakColumn`. 
|`SetTopLeft(ATop, ALeft: Single)`|`TControlCreator`|Define o Top e Left - em CurrentLevel - do próximo controle a ser adicionado. Define também o `InicialTop` e `InicialLeft` que são utilizados para definir a nova posição de Top e Left ao chamar o `.Break`, `.BreakLine` ou `.BreakColumn`. 
|`SetTopLeftNearControl(AControlName: string; APosition: TRelativePosition)`|`TControlCreator`|Define Top e Left com base em um controle existente. APosition define se abaixo ou a direita do controle. Leva em consideração os espaçamentos definidos em Vertical e Horizontal Spaces.
|`SetTopLeftNearControls(AControlsNames: string; APosition: TRelativePosition)`|`TControlCreator`|Igual ao anterior, mas considerando a combinação dos controles passados como parametros em `AControlsNames`.
|`SetTopLeftNearGroup(const AGroupName: string; APosition: TRelativePosition)`|`TControlCreator`|Igual o anterior mas considerando um grupo de controles.|
|`IncTop(AIncTop: Single)`|`TControlCreator`|Incrementa Top sem mudar o `InitialTop`.
|`IncLeft(AIncLeft: Single)`|`TControlCreator`|Incrementa Left sem mudar o `InitialLeft`.
|`IncTopLeft(AIncTop, AIncLeft: Single)`|`TControlCreator`|Incrementa Top e Left sem mudar `InitialTop` e `InitialLeft`.
|`SetDirection(ADirection: TControlCreatorDirection)`|`TControlCreator`|Define a direção em que os controles serão inseridos. Na vertical ou na Horizontal. <br><br>Cada vez que um controle é adicionado, é feito cálculo da posição de Top e Left (`CurrentTop` e `CurrentLeft`) para ser usada da próxima vez que outro Controle for adicionado. Para esse cálculo, é levado em consideração a direção atual.<br><br>`TControlCreatorDirection = (cpdHorizontal, cpdVertical);`
|`SetControlHeight(AHeight: Single)` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `SetDefaultHeight`. Força uma altura em todo controle adicionado neste level, por cima até de um `WithHeight` do builder (fora de grid), e um `SubLevel` não a herda.
|`SetControlWidth(AWidth: Single)` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `SetDefaultWidth`. Igual ao `SetControlHeight`, para a largura.
|`SetControlWidthAndHeight(AWidth, AHeight: Single)` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `SetDefaultWidthAndHeight`.
|`UnsetControlHeight` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `UnsetDefaultHeight`.
|`UnsetControlWidth` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `UnsetDefaultWidth`.
|`UnsetControlWidthAndHeight` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `UnsetDefaultWidthAndHeight`.
|`SetDefaultProp(AClass: TClass; const APropName: string; const AValue: TValue)`|`TControlCreator`|Registra um valor padrão para `APropName` (aplicado pela mesma engrenagem RTTI do `WithProp`) em todo controle cuja classe `InheritsFrom(AClass)`, adicionado *depois* desta chamada no level corrente. Só é aplicado se o builder do controle ainda não tiver setado essa propriedade (explicitamente via `WithProp`, ou via um método tipado dedicado como `WithHeight`/`WithCaption` pras propriedades que têm um) - um valor explícito numa instância específica sempre vence um default de classe. Diferente de `SetControlHeight`/`SetControlWidth`, este **é** herdado por `SubLevel`s aninhados (um tema definido na raiz continua valendo dentro de um `GroupBox` aninhado, por exemplo), e defaults registrados dentro de um `SubLevel` não vazam pro level pai depois do `.SuperLevel`. Quando o controle está sendo adicionado com o modo Grid ativo, defaults pra `Width`/`Height`/`Align`/`Top`/`Left` são ignorados por completo - essas cinco são calculadas pelo grid pra caber na célula, e um default de classe as sobrescreveria silenciosamente; qualquer outra propriedade (fontes, `Enabled`, etc.) continua valendo normalmente no modo Grid. Se mais de um default registrado casar com a classe do controle pra mesma propriedade (ex.: um pra `TControl` e outro pra `TButton`, sendo o controle adicionado um `TButton`), **vence a classe mais específica**, independente da ordem de registro - igual especificidade em CSS, não "a última chamada vence". Só quando dois defaults miram exatamente a mesma classe a ordem de registro decide o empate (o mais recente vence). Também interage com o mais antigo e incondicional `SetControlHeight`/`SetControlWidth` (que forçam uma altura/largura em *todo* controle, fora do grid até sobrescrevendo um `WithHeight` explícito numa instância específica; numa célula do grid ver [Modo grid: tamanho do controle](#modo-grid-tamanho-do-controle-e-o-que-vem-depois-do-grid)) - pra `Height`/`Width` especificamente, esses dois sempre vencem um default do `SetDefaultProp` pra mesma propriedade, consistente com o contrato deles de "vence tudo" já existente. `Name`, `Tag`, `Owner`, `Parent` e `OnClick` não são suportados como propriedades de default (sempre ignorados, independente da classe alvo) - diferente dos outros campos tipados, eles não têm um wrapper `TOptional*` pra distinguir "setado explicitamente" de "deixado no zero/vazio padrão da classe", e são propriedades estruturais/de identidade/de evento (um `Name` precisa ser único, `Owner`/`Parent` são estruturais pro ciclo de vida, `OnClick` é atribuído diretamente a um campo tipado em vez de passar por RTTI) em vez de propriedades de apresentação, então defaultá-las silenciosamente teria mais chance de causar dano que conveniência - tentar isso especificamente para `Parent` levantaria um erro em tempo de execução, já que não é uma propriedade `published` via RTTI.
|`IsPropSet` *(em `TControlBuilderBase`, não no creator)*||Não é método de `TControlCreator` - é a checagem única que o `ApplyDefaultProps` por trás do `SetDefaultProp` usa pra decidir "essa propriedade já foi setada no builder deste controle, de qualquer jeito" (um método tipado dedicado tipo `WithHeight`, ou uma chamada genérica `WithProp`). Implementada de propósito na própria classe do builder (que é dona dos campos tipados), não numa lista externa hardcoded, pra que quem adicionar um novo campo tipado dedicado a `TControlBuilderBase` no futuro atualize isso no mesmo lugar.
|`UnsetDefaultProps(AClass: TClass)`|`TControlCreator`|Remove todo default registrado para `AClass` (casamento exato, não por herança) no level corrente.
|`SetDefaultHeight(AHeight: Single)`|`TControlCreator`|`SetDefaultProp(TControl, 'Height', AHeight)`: todo controle adicionado neste level e nos sub-levels recebe essa altura, a menos que o builder defina uma (`WithHeight`, `WithProp`) ou que um default para uma classe mais próxima vença. Num grid, é a altura com que o controle é posto na célula quando o grid não estica na vertical e o builder não tem altura. Uma segunda chamada substitui a primeira.
|`SetDefaultWidth(AWidth: Single)`|`TControlCreator`|Igual ao `SetDefaultHeight`, para a largura.
|`SetDefaultWidthAndHeight(AWidth, AHeight: Single)`|`TControlCreator`|`SetDefaultWidth` e `SetDefaultHeight` numa chamada só.
|`UnsetDefaultHeight` / `UnsetDefaultWidth` / `UnsetDefaultWidthAndHeight`|`TControlCreator`|Removem o que `SetDefaultHeight`/`SetDefaultWidth` registraram neste level.
|`UnsetDefaultProp(AClass: TClass; const APropName: string)`|`TControlCreator`|Remove o default de uma propriedade registrado exatamente para `AClass`, mantendo os outros defaults dela.
|`GridInit(ARows, ACols: Integer)`|`TControlCreator`|Inicia o modo Grid informando o numero de linhas e colunas. Internamente é feito uma chamada a `.SubLevel`; o tamanho padrão de controle (`SetControlHeight`/`SetControlWidth`) do level em que é chamado vale também dentro do grid.
|`GridFinish`|`TControlCreator`|Sai do modo Grid. Internamente é feito uma chamada a `.SuperLevel`. O que for adicionado em seguida no level externo (também depois de um `Break`/`BreakLine`/`BreakColumn`) começa depois das células ocupadas do grid, não só depois dos seus controles.
|`GridCellSpan(ACellSpan: Integer)`|`TControlCreator`|Expande o tamanho da célula corrente para ocupar mais de uma célula. Leva em consideração a direção atual definida em `.SetDirection`.
|`GridRowSpan(ARowSpan: Integer)`|`TControlCreator`|Expande o tamanho da célula corrente para ocupar mais de uma linha.
|`GridColSpan(AColSpan: Integer)`|`TControlCreator`|Expande o tamanho da célula corrente para ocupar mais de uma coluna.
|`GridSetCellWidthAndHeight(AWidth, AHeight: Integer)`|`TControlCreator`|Define o tamanho padrão de todas as células do grid.
|`GridSetColWidth(ACol: Integer; AWidth: Single)`|`TControlCreator`|Define uma largura customizada para uma determinada coluna do Grid. As demais colunas, continuarão com o valor padrão da largura.
|`GridSetRowHeight(ARow: Integer; AHeight: Single)`|`TControlCreator`|Define uma altura customizada para uma determinada linha do Grid. As demais linhas, continuarão com o valor padrão da altura.
|`GridSetColOffset(ACol: Integer; AOffset: Single)`|`TControlCreator`|Define um deslocamento vertical de uma determinada coluna. 
|GridSetRowOffset(ARow: Integer; AOffset: Single)|`TControlCreator`|Define um deslocamento horizontal de uma determinada linha. 
|`GridSkipCell`|`TControlCreator`|Pula a celula corrente.
|`GridSkipCells(ANumCells: Integer)|`TControlCreator`|Pula as próximas `ANumCells` células.
|`GridGotoCell(ARow, ACol: Integer)`|`TControlCreator`|Move a célula corrente para uma nova posição.
|`GridAutoExpand`|`TControlCreator`|Define que o grid pode expandir automaticamente linhas e colunas.
|`GridAutoExpandRows`|`TControlCreator`|Define que o grid pode expandir automaticamente linhas.
|`GridAutoExpandCols`|`TControlCreator`|Define que o grid pode expandir automaticamente colunas.
|`GridCellPosition`|`TControlCreator`|Define a posição onde os controles serão inseridos na célula. <br><br>`TCellPosition = (cpCenter, cpTop, cpRight, cpBottom, cpLeft,cpTopRight, cpTopLeft, cpBottomRight, cpBottomLeft);`
|`GridCellNoStrech`|`TControlCreator`|Define que a célula não irá esticar o controle para encaixar na célula.
|`GridCellStrechAll`|`TControlCreator`|Define que a célula irá esticar o controle na vertical e na horizontal para encaixar na célula.
|`GridCellStrechHorizontal`|`TControlCreator`|Define que a célula irá esticar o controle na horizontal para encaixar na célula.
|`GridCellStrechVertical`|`TControlCreator`|Define que a célula irá esticar o controle na vertical para encaixar na célula.
|`GridReturnNumberOfRows`|`TControlCreator`|Retorna através de `ARows` o número atual de linhas.
|`GridReturnNumberOfCols`|`TControlCreator`|Retorna através de `ACols` o número atual de colunas.
|`BreakLine`|`TControlCreator`|Move a posição do Top Corrente para uma linha abaixo enquanto Left Corrente volta para o Left Inicial.  
|`BreakColumn`|`TControlCreator`|Move a posição do Left Corrente para uma coluna à direita enquanto Top Corrente volta para o Top Inicial.
|`BreakLine(AIncTop: Single)`|`TControlCreator`|Mesmo que `.BreakLine` mas incrementando o Top
|`BreakColumn(AIncLeft: Single)`|`TControlCreator`|Mesmo que `.BreakColumn` mas incrementando o Left
|`Break` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `.BreakLine` ou `.BreakColumn`. Chama `.BreakLine` quando a direção do level corrente é `cpdHorizontal` (o padrão) e `.BreakColumn` quando é `cpdVertical`; depois de `SetDirection(cpdVertical)` começa uma nova coluna à direita.
|`Break(AIncTopOrLeft: Single)` ⚠️ *deprecated*|`TControlCreator`|Deprecated desde a 0.9, sai na 1.0: use `.BreakLine(AIncTop)` ou `.BreakColumn(AIncLeft)`. Igual ao `.Break`, incrementando Top ou Left.
|`Add(AControlBuilder: TControlBuilder)`|`TControlCreator`|Adiciona um novo controle através de um objeto `TControlBuilder`.
|`Add<TBuild: class>(AControlBuilder: IControlBuilder<TBuild>)`|`TControlCreator`|Overload genérico do anterior - aceita qualquer builder que implemente `IControlBuilder<TBuild>`, não só `TControlBuilder`. Também disponível com um parâmetro extra `const AGroups: array of string` pra já adicionar o controle a um ou mais grupos.
|⚠️ O tamanho vai no builder|`TControlCreator`|O `Add` posiciona o controle e move o cursor para depois dele logo após construí-lo, a partir do tamanho que ele tem nesse momento. Tudo o que muda esse tamanho (`Caption` de um label com auto-size, `Width`, `Height`, a fonte...) precisa ser definido no builder (`WithCaption`, `WithWidth`, `WithProp`...) ou no callback de setup dele, que roda durante o build. Definido pela variável do `out Reference` depois do `Add`, não move o que vem depois, que acaba sobrepondo o controle.
|`Add(AClass: TControlClass; ...)` — 6 overloads|`TControlCreator`|Atalho que monta um `TControlBuilder` internamente, pra não precisar escrever `Add(TControlBuilder.Create(...))` no caso comum. Combina um `const AName: string` opcional, um `out Reference` opcional, e um callback de setup opcional `AProc: TControlSetupProcObj`, ex.: `Add(TPanel, 'MeuPainel', MinhaVarPainel)` ou `Add(TPanel, 'MeuPainel', proc(C: TControl) begin ... end)`.
|MoveControls(const AControl: TControl; const ADX, ADY: Single)`|`TControlCreator`|Move um controle vertical e/ou horizontalmente.
|`MoveControls(const AControlNames: array of string; const ADX, ADY: Single)`|`TControlCreator`|Move os controles identificados pelos nomes em `AControlNames`.
|`AlignControlsRight(const AControlNames, AReferenceGroup: array of string; const ARightPadding: Single = 0)`|`TControlCreator`|Alinha um conjunto de Controles a direita, considerando um grupo de outros controles como referência. Se `ARightPadding` informando, decrementa o valor no posicionamento.
|`CenterControlsHorizontally(const AControlNames, AReferenceGroup: array of string)`|`TControlCreator`|Centraliza horizontalmente um conjunto de controles, considerando um grupo de outros controles como referência.
|`CenterControlsVertically(const AControlNames, AReferenceGroup: array of string)`|`TControlCreator`|Centraliza verticalmente um conjunto de controles, considerando um grupo de outros controles como referência.
|`CenterControlsInParentVertically(const AControlNames: array of string)`|`TControlCreator`|Centraliza Verticalmente um conjunto de controles, considerando as dimensões do Parent dos controles.
|`CenterControlsInParentHorizontally(const AControlNames: array of string)`|`TControlCreator`|Centraliza Horizontalmente um conjunto de controles, considerando o Parent dos controles como referência.
|`CenterControlInParentHorizontally`|`TControlCreator`|Centraliza Horizontalmente o último controle adicionado, considerando o Parent do controle como referência.
|`RecalcParentHeight(AExtraHeight: Single = 0)`|`TControlCreator`|Recalcula a altura do Parent (container) do level corrente com base na dimensão dos controles já adicionados. Se informado `AExtraHeight` incrementa a altura com o valor. Define a altura da **área cliente** do Parent (`ClientHeight`): as coordenadas dos controles são relativas à área cliente, enquanto `Height` inclui a barra de título e as bordas de um form no VCL, ou a borda de um painel (`BorderStyle = bsSingle`). No FMX define `Height` (lá o Parent de um level é um `TControl`, sem área não-cliente).
|`RecalcParentWidth(AExtraWidth: Single = 0)`|`TControlCreator`|Recalcula a largura do Parent (container) do level corrente com base na dimensão dos controles já adicionados. Se informado `AExtraWidth` incrementa a largura com o valor. Define a largura da **área cliente** do Parent (`ClientWidth`), ver `RecalcParentHeight`.
|`RecalcParentSize(AExtraHeight: Single = 0; AExtraWidth: Single = 0)`|`TControlCreator`|Recalcula a largura e altura do Parent (container) do level corrente com base na dimensão dos controles já adicionados. Se informado `AExtraWidth` e `AExtraHeight` incrementa a largura e altura com os valores. Define o tamanho da área cliente do Parent (`ClientHeight`/`ClientWidth`), ver `RecalcParentHeight`.
|`CopyHeight(const AControlNames, AReferenceGroup: array of string)`|`TControlCreator`|Copia a altura formada pelo Bounds do grupo de controles passados em `AReferenceGroup` para cada um dos controles definidos em `AControlNames`.
|`CopyWidth(const AControlNames, AReferenceGroup: array of string)`|`TControlCreator`|Copia a largura formada pelo Bounds do grupo de controles passados em `AReferenceGroup` para cada um dos controles definidos em `AControlNames`.
|`function CopySize(const AControlNames, AReferenceGroup: array of string)`|`TControlCreator`|Copia a largura e a altura formada pelo Bounds do grupo de controles passados em `AReferenceGroup` para cada um dos controles definidos em `AControlNames`.
|`ReturnCurrentLevel(var ACurrentLevel: TControlCreatorLevel)`|`TControlCreator`|Retorna o Level Corrente através do parâmetro `ACurrentLevel`
|`ReturnLastControl(out AControl: TControl)`|`TControlCreator`|Retorna o último controle adicionado através `.Add`.
|`DiscardReferences` *(no builder, não no creator)*||Não é método de `TControlCreator` - veja [`TObjectBuilderBase`](#tobjectbuilderbase). Mencionado aqui porque é o que faz variáveis `out Reference` voltarem `nil` (em vez de ficar com lixo) quando um controle nunca chega a ser construído de fato - ex.: `Add` desistindo porque o grid já está cheio.

##### Modo grid: tamanho do controle e o que vem depois do grid

Em cada dimensão (largura, altura), um controle adicionado numa célula do grid é dimensionado e posicionado com o primeiro destes que se aplicar:

1. o tamanho da célula, quando o grid estica aquela dimensão (`GridCellStrechAll`, `GridCellStrechHorizontal`, `GridCellStrechVertical`; `GridCellStrechAll` é o padrão);
2. o tamanho definido no builder (`WithHeight`, `WithWidth`, ...);
3. o tamanho padrão do level (`SetControlHeight`/`SetControlWidth`, definido dentro do grid ou no level em que `GridInit` foi chamado);
4. o tamanho do próprio controle depois de construído: o padrão da classe (um `TEdit` tem 23 de altura no VCL e no LCL para Windows) ou o que o `AutoSize` der a ele (um `TLabel`).

O controle é então posicionado na célula conforme `GridCellPosition` (centralizado por padrão) a partir desse tamanho. O tamanho padrão nunca sobrescreve uma dimensão esticada, e numa célula o tamanho do builder vence o padrão (fora do grid, o tamanho padrão é aplicado depois de o controle ser construído e substitui o do builder).

O caso 4 usa o tamanho que o controle tem logo depois de construído. Um controle cujo tamanho muda depois mantém top/left, e pode ficar um pixel ou dois fora do centro: um `TLabel` do LCL pode refazer o autosize quando o form é exibido (no Windows, medido 17 de altura logo depois de construído e 15 com o form exibido). Dê uma altura a ele (no builder ou como padrão) ou estique a célula quando isso importar.

```pascal
LCreator
  .SetTopLeft(12, 12)
  .GridInit(4, 2)
    .GridSetCellWidthAndHeight(160, 28)
    .GridSetColWidth(0, 80)
    .GridCellStrechHorizontal                          // largura da célula, altura do controle
    .Add(TControlBuilder.Create(TLabel).WithCaption('Servidor'))
    .Add(TControlBuilder.Create(TEdit, 'edtServer'))  // seus 23, centralizado nos 28 da linha
    // ...
  .GridFinish
  .SetDirection(cpdHorizontal)
  .BreakLine(8)                                       // 8 abaixo da última linha de células do grid
  .Add(TControlBuilder.Create(TButton, 'btnOk').WithCaption('Entrar').WithWidth(80));
```

Depois de `GridFinish`, o que vem a seguir no level externo começa depois das células ocupadas do grid (as que receberam um controle, spans incluídos), então um controle que não preenche a célula não puxa a linha seguinte para cima do grid.

##### `TControlCreatorSiblingSubLevelOptions`

Um pequeno record encadeável usado pelos overloads `SiblingSubLevel(const AOptions: ...)` (ver tabela acima) pra evitar precisar de um overload posicional dedicado pra cada combinação de `Direction`/`GroupName`/`Break`. Não substitui os overloads posicionais - eles continuam existindo e funcionando -, é só mais um jeito de chamar `SiblingSubLevel` que não cresce combinatorialmente se mais parâmetros opcionais forem adicionados no futuro.

| Método | Retorno | Descrição |
|--------|--------|-------------|
| `Create` *(class function)* | `TControlCreatorSiblingSubLevelOptions` | Inicia um valor de opções novo e vazio (sem direção, sem grupo, sem break). |
| `WithDirection(ADirection: TControlCreatorDirection)` | `TControlCreatorSiblingSubLevelOptions` | Define a direção pra trocar no novo level irmão. Se nunca chamado, o level irmão herda a direção que o level pai já tinha. |
| `WithGroup(const AGroupName: string)` | `TControlCreatorSiblingSubLevelOptions` | Define o nome do grupo do novo level irmão, mesmo significado do parâmetro `AGroupName` dos overloads posicionais. |
| `WithBreak(ABreak: Boolean = True)` | `TControlCreatorSiblingSubLevelOptions` | Define se o level pai deve dar `.Break` antes do level irmão abrir. |

**Exemplo**
```pascal
Creator.SiblingSubLevel(
  TControlCreatorSiblingSubLevelOptions.Create
    .WithDirection(cpdVertical)
    .WithGroup('second')
    .WithBreak
);
```

**Propriedades**
| Propriedade | Tipo | Função |
|--------------|------|---------|
|`Registry` | `TComponentRegistry` | Retorna o `TComponentRegistry` utilizado para armazenar os componentes criados. |
|`Items[const AName: string]` | `TControle` | Retorna um componente do registro a partir do seu nome. |
|`NamedControls[const AName: string]`|`TControl`|Retorna um controle pelo seu nome.
|`ContentWidth`|`Single`|Retorna a largura ocupada pelos componentes adicionados.
|`ContentHeight`|`Single`|Retorna a altura ocupada pelos componentes adicionados.
|`CurrentLevel`|`TControlCreatorLevel`|Retorna o objeto `TControlCreatorLevel` corrente.
|`Controls`|`TControlList`|Retorna lista de controles adicionados. Se o `Registry` for compartilhado, irá retornar os objetos adicionados a partir de outros Creators.

---

#### TMenuCreator

`TMenuCreator` centraliza a criação de árvores de menu (`TMainMenu`, `TPopupMenu` e seus itens) usando o mesmo estilo fluente baseado em levels do `TControlCreator`, sem precisar arrastar componentes de menu pro form em tempo de design.

Diferente do `TControlCreator`, o `TMenuCreator` não tem modo grid nem lógica de posicionamento (`SetTop`/`SetLeft`/`Break`/etc.) - menu não tem layout visual pra calcular, então sua stack de levels só controla a qual `TMenuItem` (ou `TFmxObject`, no FMX) os novos itens devem ser filhos.

**Campos privados**

| Campo | Tipo | Descrição |
|-------|------|-------------|
| `FOwner` | `TComponent` | Define o *Owner* dos menus/itens adicionados via `.AddMenu`/`.AddMenuItem`. |
| `FRegistryContextHandle` | `IRegistryContextHandle` | Indica o *ContextHandle* usado para registrar os componentes criados. Permite compartilhar o registro com outros *Creators*, como `TControlCreator`, `TComponentCreator`, etc. |
| `FLevelStack` | `TMenuCreatorLevelStack` | `TMenuCreatorLevelStack = TObjectList<TMenuCreatorLevel>;` <br> Stack de objetos `TMenuCreatorLevel` (cada um só guarda um `Parent: TMenuItem`, ou `TFmxObject` no FMX). Chamadas a `.SubLevel` e `.SuperLevel` empilham e desempilham levels - o topo da pilha é o level corrente, ou seja, de qual item os itens de menu recém-adicionados vão ser filhos. |

**Construtores**

| Construtor | Uso típico |
|-------------|-------------|
| `Create(ARegistryContextKey: string = '')` | Instancia um novo `TMenuCreator`. Se `ARegistryContextKey` for informado, reutiliza o registro existente com essa chave; caso contrário cria um novo (com chave aleatória se nenhuma for dada). |
| `Create(ARegistryContextHandle: IRegistryContextHandle)` | Instancia um `TMenuCreator` reutilizando um registro de componentes existente, obtido via `ARegistryContextHandle`. |

**Métodos públicos**

| Método | Retorno | Descrição |
|--------|--------|-------------|
| `WithOwner(AOwner: TComponent)` ⚠️ *deprecated* | `TMenuCreator` | Deprecated, use `.SetOwner`. |
| `SetOwner(AOwner: TComponent)` | `TMenuCreator` | Método fluente que define o owner usado nos menus/itens adicionados depois. |
| `External(const AProc: TMenuCreatorObjProc)` | `TMenuCreator` | Injeta um procedure do tipo `TMenuCreatorObjProc` (`procedure(const ABuilder: TMenuCreator) of object`) que recebe o próprio creator, útil pra construir itens de menu em lote/loop a partir de um método. |
| `External(const AProc: TMenuCreatorProc)` | `TMenuCreator` | Igual ao anterior, mas para um procedure simples (não `of object`) do tipo `TMenuCreatorProc`. |
| `AddMenu(AMenuBuilder: TMenuBuilder)` | `TMenuCreator` | Cria um menu de nível raiz (ex.: um `TMainMenu` ou `TPopupMenu`) a partir de `AMenuBuilder` e o torna a raiz do level corrente - chamadas seguintes de `.AddMenuItem`/`.SubLevel` anexam itens a ele. |
| `AddMenuItem(AMenuItemBuilder: TMenuItemBuilder)` | `TMenuCreator` | Adiciona um novo `TMenuItem` (construído a partir de `AMenuItemBuilder`) como filho do parent do level corrente. Exige que um `.AddMenu` (ou `.SubLevel`) já tenha rodado antes - senão lança uma exceção clara, já que o level raiz começa sem parent nenhum pra anexar. |
| `SubLevel(AMenuItemBuilder: TMenuItemBuilder)` | `TMenuCreator` | Adiciona um novo `TMenuItem` como `.AddMenuItem`, mas também empilha um novo level usando esse item como parent - então chamadas seguintes de `.AddMenuItem` adicionam *sub*-itens a ele (monta um submenu). |
| `SuperLevel` | `TMenuCreator` | Desempilha o level corrente, voltando ao level pai empilhado pelo último `.SubLevel` (ou à raiz do menu). Lança exceção se chamado no level raiz, já que não há pra onde voltar. |
| `GetMenu<T: TMenu>(const AName: string): T` | `T` | Método genérico que retorna um menu previamente adicionado pelo nome, já convertido para `T`. |
| `GetMenu(const AName: string): TMenu` | `TMenu` | Igual ao anterior, sem a conversão genérica. |
| `GetMenuItem<T: TMenuItem>(const AName: string): T` | `T` | Método genérico que retorna um item de menu previamente adicionado pelo nome, já convertido para `T`. |
| `GetMenuItem(const AName: string): TMenuItem` | `TMenuItem` | Igual ao anterior, sem a conversão genérica. |

**Propriedades**

| Propriedade | Tipo | Descrição |
|----------|------|-------------|
| `CurrentLevel` | `TMenuCreatorLevel` | Retorna o objeto do level corrente (só o `Parent` importa aqui). |
| `Registry` | `TComponentRegistry` | Retorna o `TComponentRegistry` usado para armazenar os menus/itens criados - veja [TComponentRegistry](#tcomponentregistry). |

**Exemplo**
```pascal
var
  Creator: TMenuCreator;
begin
  Creator := TMenuCreator.Create;
  try
    Creator
      .SetOwner(Self)
      .AddMenu(TMenuBuilder.Create(TMainMenu, 'MainMenu'))
        .SubLevel(TMenuItemBuilder.Create(TMenuItem, 'FileMenu').WithCaption('&File'))
          .AddMenuItem(TMenuItemBuilder.Create(TMenuItem, 'FileNew').WithCaption('&New'))
          .AddMenuItem(TMenuItemBuilder.Create(TMenuItem, 'FileOpen').WithCaption('&Open'))
        .SuperLevel
        .AddMenuItem(TMenuItemBuilder.Create(TMenuItem, 'EditMenu').WithCaption('&Edit'))
    ;

    Self.Menu := Creator.GetMenu<TMainMenu>('MainMenu');
  finally
    Creator.Free;
  end;
end;
```

---

#### TOPCBCreators

Um wrapper fino de conveniência em torno dos três creators (`TComponentCreator`, `TControlCreator`, `TMenuCreator`), útil quando uma tela precisa de mais de um deles compartilhando o **mesmo** registro de componentes - em vez de criar e conectar cada um manualmente com um `ARegistryContextKey`/`IRegistryContextHandle` combinando, `TOPCBCreators` cria os três já compartilhando um automaticamente.

Herança

    TOPCBCreators = class

**Campos privados**

| Campo | Tipo | Descrição |
|-------|------|-------------|
| `FRegistryContextHandle` | `IRegistryContextHandle` | O único contexto de registro compartilhado pelos três creators abaixo. |
| `FComponentCreator` | `TComponentCreator` | Instância interna de `TComponentCreator`, criada sob demanda. |
| `FControlCreator` | `TControlCreator` | Instância interna de `TControlCreator`, criada sob demanda. |
| `FMenuCreator` | `TMenuCreator` | Instância interna de `TMenuCreator`, criada sob demanda. |

**Construtores**

| Construtor | Descrição |
|-------------|-------------|
| `Create(const ARegistryContextKey: string = '')` | Cria o wrapper. Se `ARegistryContextKey` for informado, os três creators internos compartilham o registro dessa chave; caso contrário um registro compartilhado novo é usado. |

**Métodos públicos**

| Método | Retorno | Descrição |
|--------|--------|-------------|
| `AsComponentCreator` | `TComponentCreator` | Retorna o `TComponentCreator` interno, compartilhando o registro com os outros dois. |
| `AsControlCreator` | `TControlCreator` | Retorna o `TControlCreator` interno, compartilhando o registro com os outros dois. |
| `AsMenuCreator` | `TMenuCreator` | Retorna o `TMenuCreator` interno, compartilhando o registro com os outros dois. |

**Exemplo**
```pascal
var
  Creators: TOPCBCreators;
begin
  Creators := TOPCBCreators.Create;
  try
    Creators.AsControlCreator
      .SetOwnerAndParent(Self, Self)
      .Add(TControlBuilder.Create(TPanel, 'MainPanel'))
    ;

    Creators.AsMenuCreator
      .SetOwner(Self)
      .AddMenu(TMenuBuilder.Create(TMainMenu, 'MainMenu'))
    ;

    // Os dois creators acima compartilham o mesmo registro, então
    // qualquer um consegue buscar componentes/controles que o outro criou:
    Creators.AsComponentCreator.GetComponent('MainMenu');
  finally
    Creators.Free;
  end;
end;
```

---

### Registro

#### TComponentRegistry

`TComponentRegistry` é o registro interno, indexado por nome, que sustenta cada creator (`TComponentCreator`, `TControlCreator`, `TMenuCreator`) - é ele quem de fato guarda "o componente chamado X" e responde as buscas de `GetComponent`/`GetControl`/`Items[]`. A maior parte do código nunca mexe nele diretamente: o construtor de um creator (parâmetro `ARegistryContextKey`/`ARegistryContextHandle`) já cria ou reaproveita um internamente, e os creators expõem esse registro via a propriedade `.Registry` quando o acesso direto é útil (ex.: buscar algo que um creator *diferente* adicionou, quando os dois compartilham registro).

**Chaves de contexto e compartilhamento**

Cada instância de registro vive atrás de uma string chamada **chave de contexto**. Dois creators construídos com a mesma chave (ou o mesmo `IRegistryContextHandle`) compartilham a *mesma* instância de `TComponentRegistry` - é assim que o `TOPCBCreators` (acima) faz seus três creators se enxergarem. O registro é contado por referência internamente por chave: fica vivo enquanto existir pelo menos um creator/handle daquela chave, e é liberado automaticamente quando o último é liberado.

Normalmente você nunca chama os métodos de gerenciamento de contexto do próprio registro (`ForContext`/`ReleaseContext`) - eles são `protected`, pensados pra serem chamados internamente pelos creators (e por `TRegistryContextHandle`). Se precisar de um handle de registro diretamente (por exemplo, pra compartilhar um registro entre creators criados em pontos diferentes do código, sem precisar passar uma string `ARegistryContextKey` por tudo), use o método de classe público abaixo:

| Método de classe | Retorno | Descrição |
|--------------|--------|-------------|
| `GetContextHandle(AKey: string): IRegistryContextHandle` | `IRegistryContextHandle` | Retorna um handle contado por referência pro registro de `AKey` (criando se necessário). Passe o mesmo handle pro construtor `Create(ARegistryContextHandle)` de vários creators pra fazê-los compartilhar o registro; liberar a referência da interface (ou chamar `.ReleaseContext`) libera a posse do registro. |
| `ClearAll` | | Libera **todo** registro vivo no processo, independente da chave de contexto. Pensado pra desmontagem total (ex.: encerramento da aplicação/testes), não uso rotineiro - não checa se alguma outra parte do código ainda tem uma referência viva a algum desses registros. |
| `GetComponentFromContext<T: TComponent>(const AContextKey, AComponentlName: string): T` | `T` | Busca de conveniência num passo só: pega (ou cria) o registro de `AContextKey`, busca `AComponentlName`, e libera o contexto - sem precisar segurar um handle. Overload genérico, convertido para `T`. |
| `GetComponentFromContext(const AContextKey, AComponentlName: string): TComponent` | `TComponent` | Igual ao anterior, sem a conversão genérica. |
| `GetControlFromContext<T: TControl>(const AContextKey, AControlName: string): T` | `T` | Mesma ideia de `GetComponentFromContext`, mas para controles. Overload genérico, convertido para `T`. |
| `GetControlFromContext(const AContextKey, AControlName: string): TControl` | `TControl` | Igual ao anterior, sem a conversão genérica. |

**API de instância**

Com uma instância de `TComponentRegistry` em mãos (tipicamente via a propriedade `.Registry` de um creator), isso é o que dá pra fazer com ela:

| Método | Retorno | Descrição |
|--------|--------|-------------|
| `Add(AControl: TControl; const AName: string = '')` | | Registra um controle sob `AName` (gerando um nome único automaticamente se omitido) e passa a rastrear sua destruição (ver `RegisterComponentForNotification`). Usado internamente por `TControlCreator.Add`. |
| `AddComponent(AComponent: TComponent; const AName: string = '')` | | Igual ao `Add`, mas para qualquer `TComponent` (visual ou não) - usado internamente por `TComponentCreator.Add`. |
| `GetComponent<T: TComponent>(const AName: string): T` | `T` | Busca genérica pelo nome, convertida para `T`; lança exceção se não encontrar. |
| `GetComponent(const AName: string): TComponent` | `TComponent` | Igual ao anterior, sem a conversão genérica; lança exceção se não encontrar. |
| `TryGetComponent<T: TComponent>(const AName: string; out AComponent: T): Boolean` | `Boolean` | Busca sem exceção: devolve `False` (e deixa `AComponent` sem definir) em vez de lançar quando `AName` não existe. |
| `TryGetComponent(const AName: string; out AComponent: TComponent): Boolean` | `Boolean` | Igual ao anterior, sem a conversão genérica. |
| `GetControl<T: TControl>(const AName: string): T` | `T` | Busca genérica pelo nome, restrita a controles visuais, convertida para `T`; lança exceção se não encontrar. |
| `GetControl(const AName: string): TControl` | `TControl` | Igual ao anterior, sem a conversão genérica; lança exceção se não encontrar. |
| `TryGetControl<T: TControl>(const AName: string; out AControl: T): Boolean` | `Boolean` | Busca de controle sem exceção. |
| `TryGetControl(const AName: string; out AControl: TControl): Boolean` | `Boolean` | Igual ao anterior, sem a conversão genérica. |
| `RegisterComponentForNotification(AComp: TComponent)` | | Conecta o `FreeNotification` do componente pra que o registro remova a entrada automaticamente quando o componente for destruído - chamado internamente por `Add`/`AddComponent`, raramente precisa ser chamado direto. |
| `UnregisterComponentForNotification(AComp: TComponent)` | | Desfaz o anterior; também é tratado automaticamente no fluxo normal. |

**Propriedades**

| Propriedade | Tipo | Descrição |
|----------|------|-------------|
| `Components` | `TComponentList` | Lista de todo componente registrado (visual ou não). |
| `Controls` | `TControlList` | Lista de todo controle *visual* registrado (subconjunto de `Components`). |
| `NamedComponents` | `TStrComponentDictionary` | O dicionário nome→componente que sustenta o registro. |
| `Items[ACompName: string]` | `TComponent` | Propriedade indexada default - `Registry['Foo']` busca pelo nome em *todos* os componentes registrados (visual ou não), diferente de `TControlCreator.NamedControls` que só busca controles. |
| `RegistryLifetime` | `TRegistryLifetime` | `(rlTransient, rlPersistent)`. Controla quando o registro pode ser liberado; `rlPersistent` mantém ele vivo mesmo que a contagem de referência normalmente o liberasse. |
| `ContextKey` | `string` | A chave de contexto sob a qual essa instância de registro está registrada. |

---

Esta referência cobre todas as classes públicas que a biblioteca expõe. Para código executável, de ponta a ponta, veja a seção "Galeria de Exemplos" do [README principal](../README_PT.md), ou navegue direto em [`examples/Builders`](../examples/Builders).
