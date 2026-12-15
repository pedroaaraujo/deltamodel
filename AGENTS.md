# Orientações para agentes — DeltaModel

## Estrutura e preservação

Este diretório é um submódulo Git do Zenith. Inspecione `git status --short`
na raiz e aqui antes de editar. Preserve alterações locais e arquivos de testes
preexistentes. Não atualize o ponteiro do submódulo nem faça commits sem pedido.
Código em Free Pascal, modo ObjFPC; fontes em `src`, programas de teste em `tests`.

## DDL e auto incremento

- `DeltaModel.ORM.DDL` e `src/orm/dialects/*` (`IDeltaDDLDialect`) geram SQL puro;
  não consultam conexões nem usam estado global.
- `DeltaModel.ORM.Schema.PrepareDB` consulta a versão do servidor via
  `Dialect.Introspector.DetectServerInfo` e passa explicitamente `TDeltaServerInfo`
  ao builder (`TDDLBuilder`), inclusive para planejamento sem persistir.
- `DeltaModel.DataSetConverter` permanece opcional fora do núcleo ORM (em `src/`);
  as units de `src/orm/` não dependem de `DB` nem `SQLDB` (exceto `Driver.SQLDB`).
- Firebird 2.5 usa generator + trigger; 3+ usa identity com generator interno.
  Não confundir versão do servidor, biblioteca cliente e `DatabaseVersion`
  (que representa o histórico de migrations).
- Preserve cada trigger como uma única entrada de `Schema.SQL`; não divida por
  ponto e vírgula, não envie `SET TERM` pela API SQLDB.
- Nunca recrie ou reinicie generators de colunas já existentes em `PrepareDB`.
- Recuperação de IDs Firebird deve usar `INSERT ... RETURNING` com nomes de
  colunas explícitos. Ler `GEN_ID(..., 0)` após inserir causa corrida entre conexões.
- Compatibilidade de auto incremento não implica suporte a todos os tipos de
  Firebird 2.5: por exemplo, esse servidor não possui o tipo SQL `BOOLEAN`.

## Metadados e schema fluente

- `ConfigureSchema` pode citar propriedades `TDF*`; elas continuam sendo
  `TDeltaField` em `TModelMetadata` (o passo de primitivos ignora classes).
- Do schema fluente, um `TDF*` com opções próprias recebe só as marcas
  estruturais `DELTA_STRUCTURAL_DB_OPTIONS` (PK, AutoInc, Unique, Index);
  `dboInsert`/`dboUpdate` são decididos pelo campo.
- `TDeltaConnectionPool` faz rollback ao liberar a conexão: escritas exigem `Commit`.

## Validação e documentação

Compile com `-FE` e `-FU` apontando a `/tmp`, sem alterar binários rastreados.
Para mudanças de DDL/DML, rode os testes unitários e a matriz Podman descrita
em `tests/podman/README.md`. Use somente bases descartáveis.
Diferencie testes unitários (SQL gerado) de integração (servidores reais).
Registre versões, totais e limitações observadas em `tests/podman/RESULTS.md`;
não declare versões não executadas como verificadas. Atualize o README quando
mudar comportamento público. Evite ampliar a mudança a subsistemas sem relação.

---

## 🏛️ Arquitetura e Funcionamento do DeltaModel

O DeltaModel é um microframework moderno para Lazarus / Free Pascal projetado com alta coesão, baixo acoplamento e suporte a 6 dialetos de bancos relacionais (PostgreSQL, MySQL, SQLite, Firebird, MSSQL e Oracle).

### 1. Organização das Units

| Unit | Responsabilidade |
| :--- | :--- |
| `DeltaModel.pas` | Classe base `TDeltaModel`, `TDeltaModelList`, `TGDeltaModelList`, `TDeltaModelPaginatedList`, `TGDeltaModelPaginatedList` e hooks. |
| `DeltaModel.Fields.pas` | Tipos especializados `TDeltaField` (`TDFInt*`, `TDFString*`, `TDFCurrency*`, `TDFHasOne`, `TDFHasMany`, etc.). |
| `DeltaModel.List.pas` | Contrato abstrato `TCustomDeltaModelList` para listas interoperáveis. |
| `DeltaSerialization.pas` | Mecanismo de reflexão RTTI para serialização/desserialização JSON e CSV. |
| `DeltaModel.JsonParser.pas` | Leitor JSON de passagem única usado por `FromJson`; converte tipos divergentes via `AssignJsonValue` (`DeltaSerialization`). |
| `DeltaAPISchema.pas` | Gerador de schemas OpenAPI 3.0 / Swagger. |
| `DeltaValidator.pas` | Motor de validação fluente (`TValidator`) com suporte a documentos e regras brasileiras. |
| `src/orm/DeltaModel.ORM.Types.pas` | Tipos puros de execução SQL (`TComparisonOp`, `TJoinType`, `TDeltaServerInfo`, `TDeltaParam`, `TDeltaParams`). |
| `src/orm/DeltaModel.ORM.Interfaces.pas` | Contratos puros (`IDeltaConnection`, `IDeltaTransaction`, `IDeltaStatement`, `IDeltaResultSet`, `IDeltaDialect`, `IDeltaDriver`). |
| `src/orm/DeltaModel.ORM.Registry.pas` | Registro extensível de drivers/dialetos (`TDeltaORMRegistry`) e fachada `TDeltaORM`. |
| `src/orm/DeltaModel.ORM.Connection.pas` | Classes base de conexão, cursor e transação RAII (`TBaseDeltaConnection`, `TBaseDeltaResultSet`, `TDeltaTransactionScope`). |
| `src/orm/DeltaModel.ORM.Criteria.pas` | Helper compartilhado de filtros/predicados parametrizados (`TSQLCriteriaHelper`). |
| `src/orm/DeltaModel.ORM.Hydrator.pas` | Cache de mapeamento campo/coluna (`TResultBindingMap`) e hidratação via `IDeltaResultSet` (`TDeltaHydrator`). |
| `src/orm/DeltaModel.SQLBuilder.pas` | Construtor SQL agnóstico de DML delegado a `IDeltaSQLDialect` (`TDMSQLBuilder`). |
| `src/orm/DeltaModel.ORM.DDL.pas` | Geração de scripts DDL agnósticos delegada a `IDeltaDDLDialect` (`TDDLBuilder`). |
| `src/orm/DeltaModel.ORM.Persister.pas` | Persistência tipada (`TDeltaPersister`, `TInsert`, `TUpdate`, `TDelete`, `TSave`). |
| `src/orm/DeltaModel.ORM.DML.pas` | Query builder fluente (`TQuery`) com operadores tipados e paginação nativa. |
| `src/orm/DeltaModel.ORM.Schema.pas` | Migrador e planejador de esquema de banco de dados (`TDeltaORMSchema`). |
| `src/orm/DeltaModel.ORM.Pool.pas` | Pool de conexões multithread com empréstimo RAII via `IDeltaConnection` (`TDeltaConnectionPool`). |
| `src/orm/DeltaModel.Generics.pas` | Consultas tipadas com `TDeltaQuery<T>` e cursor reusável zero-alloc. |
| `src/orm/dialects/*.pas` | Implementações de `IDeltaDialect` por SGBD (`PostgreSQL`, `SQLite`, `MySQL`, `Firebird`, `MSSQL`, `Oracle`) + `DeltaModel.ORM.Dialects.pas`. |
| `src/orm/drivers/*.pas` | Conectores plugáveis: `DeltaModel.ORM.Driver.SQLDB` (SQLDB) e `DeltaModel.ORM.Driver.Mock` (testes sem dependências externas). |

---

### 2. Definição de Modelos e Campos

O DeltaModel suporta dois estilos arquiteturais para modelos:

#### Estilo A: Modelo Tradicional (`TDF*`)
- **Propriedades publicadas**: Todo campo persistível ou serializável é publicado (`published`) como propriedade cujo tipo herda de `TDeltaField` (`TDFInt*`, `TDFString*`, `TDFCurrency*`, etc.).
- **Nulabilidade Estrita**:
  - `TDF*Null`: Campos opcionais (ex: `TDFIntNull`, `TDFStringNull`). Aceitam e serializam `null`.
  - `TDF*Required`: Campos obrigatórios (ex: `TDFIntRequired`, `TDFStringRequired`). Validados automaticamente em `Validate`.
- **Configurações em `AfterConstruction`**:
  - Definir `TableName`, `FieldName`, `Size`, `DBOptions` (`dboPrimaryKey`, `dboAutoInc`, `dboInsert`, `dboUpdate`).

#### Estilo B: Alta Performance - Fluent Class Schema & Propriedades Primitivas (Recomendado)
- **Propriedades publicadas**: Utiliza tipos primitivos nativos do FPC (`Int64`, `Integer`, `Double`, `string`, `Boolean`).
- **Configuração Estática de Classe**:
  - Sobrescrever `class procedure ConfigureSchema(Schema: TDeltaModelSchema); override;`.
  - Executado apenas **uma única vez** por classe em `TRTTICache`, eliminando alocação de objetos wrappers por instância.
  - Métodos fluentes: `Schema.Table(...)`, `Schema.Field(...).Column(...).AsPK.AutoInc.Required.Nullable.Size(...)`.
- **Nulidade Ultraleve via Bitmask (`FNullMask: UInt64`)**:
  - Teste e atribuição em 1 ciclo de clock de CPU, sem Variant boxing:
    `Model.SetNull('Cost');`, `Model.IsNull('Cost')`, `Model.ClearNull('Cost')`.
- **Economia comprovada**: -53,5% no consumo de RAM Heap e 1.9x a 2.0x mais rápido em consultas SQL e hidratação de coleções.

---

### 2.1. Consultas Tipadas com Generics (`TDeltaQuery<T>`)

Na unit `DeltaModel.Generics`:
- Utilize `TDeltaQuery<T>` para operações CRUD e consultas tipadas:
  - `Query.Insert(Model);`
  - `Query.Update(Model);`
  - `Query.FindById(Id);`
  - `Query.BulkInsert(List, 500);`
  - `List := Query.Where('price > :p').Param('p', 50.0).OrderBy('price desc').All;`
- **Iteração Limpa**: `for Model in List do ...` percorre os registros diretamente com tipagem forte sem nenhum casting.

---

### 3. Listas e Serialização JSON

Existem duas categorias fundamentais de listas:

#### A. Listas Puras de Objetos (`TDeltaModelList` e `TGDeltaModelList<T>`)
- Ao chamar `ToJson`, produzem **exclusivamente um array JSON de objetos** (`[ {...}, {...} ]`).
- Ideais para listas planas, payloads de inserção/atualização e respostas diretas sem paginação.
- `TGDeltaModelList<T>` atribui automaticamente o tipo de modelo `T` em seu construtor e disponibiliza itens tipados via `Item[Index]`, `First` e `Last`.

#### B. Listas Paginadas (`TDeltaModelPaginatedList` e `TGDeltaModelPaginatedList<T>`)
- Ao chamar `ToJson`, produzem o envelope de paginação canônico:
  ```json
  {
    "items": [ {...}, {...} ],
    "page": 1,
    "page_size": 20,
    "total_records": 100,
    "total_pages": 5
  }
  ```
- Ideais para endpoints REST paginados com metadados de navegação.

#### C. Desserialização Resiliente (`FromJson`)
- Todas as listas aceitam `FromJson` tanto recebendo um array direto `[ {...} ]` quanto recebendo um payload paginado `{ "items": [ {...} ], ... }`.

---

### 4. Geração de Esquemas OpenAPI / Swagger

O método original `SwaggerSchema(IsArray, IsPaginated)` está **depreciado** (`deprecated`).
Agentes devem utilizar ou gerar código utilizando os novos métodos explícitos:

1. **Objeto Único**:
   `TModel.SwaggerSchemaObject(AddExamples: Boolean = False): string;`
2. **Array de Objetos**:
   `TModel.SwaggerSchemaArray(AddExamples: Boolean = False): string;`
   Nas listas: `List.SwaggerSchemaArray(AddExamples: Boolean = False): TJSONObject;`
3. **Lista Paginada**:
   `TModel.SwaggerSchemaPaginated(AddExamples: Boolean = False): string;`
   Nas listas paginadas: `PagList.SwaggerSchemaPaginated(AddExamples: Boolean = False): TJSONObject;`

---

### 5. Boas Práticas para Agentes

1. **Preservação de Binários**: Sempre compile testes apontando a `/tmp`:
   ```bash
   fpc -B -FE/tmp -FU/tmp -Fusrc -Fusrc/orm -Fusrc/orm/dialects -Fusrc/orm/drivers -Fisrc tests/test_suite.lpr
   ```
2. **Não deixar lixo no repositório**: Nunca comite nem crie arquivos `.ppu`, `.o`, `.a` ou binários executáveis na raiz ou em subpastas de código.
3. **Validação Contínua**: Ao alterar `DeltaModel.pas`, `DeltaSerialization.pas` ou ORM, execute `/tmp/test_suite` e garanta que 100% dos testes permaneçam aprovados.
4. **Respeito aos Dialetos de Banco**: Nunca assuma sintaxe específica de um único SGBD fora do respectivo driver ou builder de dialeto.
