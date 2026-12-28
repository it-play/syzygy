# Syzygy

Clojure로 만드는 개인용 에이전트 하네스입니다. 로컬에 설치된 공식 CLI의 구독 로그인으로 모델을 호출하고, 도구 실행, 승인, 세션, 기억, 스킬, 예약 작업은 Syzygy가 직접 관리합니다.

## 시작하기

```sh
curl -fsSL https://github.com/it-play/syzygy/releases/latest/download/install.sh | sh
syzygy connect
syzygy chat
```

설치에는 `curl`만 필요합니다. Java와 라이브러리는 함께 들어 있고 관리자 권한은 쓰지 않습니다. macOS와 Linux의 arm64, x64를 지원하며, 셸 샌드박스와 로그인 시 자동 시작은 macOS에서만 됩니다.

### 공급자 연결

Syzygy는 공급자의 공식 CLI를 통해 모델을 호출합니다. 설치할 때는 CLI가 없어도 되고, 쓰고 싶은 공급자만 나중에 연결하면 됩니다.

| 공급자 | 이름 | 로그인 방식 |
| --- | --- | --- |
| [Claude Code](https://code.claude.com/docs/en/authentication) | `claude` | Claude.ai 계정 |
| [Codex](https://developers.openai.com/codex/auth/) | `codex` | ChatGPT 계정 |
| [GitHub Copilot](https://docs.github.com/en/copilot/how-tos/copilot-cli/set-up-copilot-cli/authenticate-copilot-cli) | `copilot` 1.x | GitHub 계정, 텍스트 답변만 |

`syzygy connect`는 목록에서 고른 공급자를 준비합니다. CLI가 없으면 공식 설치 스크립트를 실행할지 묻고, 로그인이 필요하면 CLI의 로그인 화면을 엽니다. 처음 연결한 공급자가 기본값이 됩니다. 이미 설치하고 로그인했다면 그대로 사용합니다. `syzygy connect codex`처럼 이름을 바로 적어도 됩니다.

`syzygy doctor`는 모델 요청 없이 설치 버전과 확인 가능한 로그인 방식을 표시합니다.

- `READY`는 필요한 계정으로 로그인된 상태입니다. 잔여 사용량이나 요금제까지 확인하지는 않습니다.
- `UNCHECKED`는 Copilot CLI가 실제 요청 시 인증을 확인한다는 의미입니다.
- `ERROR`는 설치나 로그인이 필요하다는 의미입니다. 이때 `doctor`는 종료 코드 1을 반환합니다.

로그인만 다시 하려면 `syzygy login claude`를 실행합니다.

### 업데이트와 삭제

설치 명령을 다시 실행하면 최신 버전으로 바뀌고 이전 버전은 지워집니다. 특정 버전은 `SYZYGY_VERSION`으로 고릅니다.

```sh
curl -fsSL https://github.com/it-play/syzygy/releases/latest/download/install.sh | SYZYGY_VERSION=0.1.0 sh
curl -fsSL https://github.com/it-play/syzygy/releases/latest/download/install.sh | sh -s -- --uninstall
```

프로그램은 `~/.local/share/syzygy`에, 명령은 `~/.local/bin/syzygy`에 있습니다. 데몬이 실행 중일 때 업데이트하면 데몬이 쓰는 이전 버전은 남겨 두고, 다음 설치 때 지웁니다. 삭제해도 대화, 기억, 설정이 있는 `~/.syzygy`는 남습니다.

## 대화와 작업

```sh
syzygy chat claude                     # 대화 시작
syzygy chat --resume s_7f6be324586f    # 이전 대화 이어가기
syzygy run codex "todo.md를 정리해 줘"   # 작업 하나를 끝까지 실행
syzygy session list
syzygy session show s_7f6be324586f     # 메시지와 도구 실행 이력
```

모델이 도구를 요청하면 Syzygy가 인자를 검사하고, 규칙에 따라 실행하거나 승인을 받은 뒤 결과를 돌려줍니다. 최종 답변이 나올 때까지 이 과정을 반복합니다. 대화 중 `Ctrl-C`는 현재 작업만 멈추며, 대화 안의 명령은 `/help`로 볼 수 있습니다.

프로세스가 중간에 종료되면 `/continue`로 이어갈 수 있습니다. 종료 당시 실행 중이던 명령은 결과를 알 수 없으므로 `unknown`으로 남기고 다시 실행하지 않습니다.

| 공급자 | 답변 | 도구 사용 | 실시간 출력 |
| --- | --- | --- | --- |
| Claude Code | 스키마로 강제한 JSON | 가능 | 가능 |
| Codex | 스키마로 강제한 JSON | 가능 | 완성된 답변만 |
| GitHub Copilot | 텍스트 | 불가 | 가능 |

Copilot CLI에는 응답 형식을 강제하는 기능이 없습니다. 답변이 도구 요청처럼 보여도 실행하지 않고 텍스트로만 표시합니다.

### 모델의 질문

결정이 필요하면 모델이 선택지를 붙여 최대 네 가지를 묻습니다. 번호나 직접 쓴 문장으로 답하고, Enter로 건너뛸 수 있습니다. 예약 작업에서 나온 질문은 답할 때까지 기다립니다.

```sh
syzygy approvals                       # 기다리는 승인과 질문
syzygy answer c_113bd3a8d9b8
```

`run`처럼 답할 사람이 없는 실행에서는 모델이 무난한 쪽을 골라 진행하고 무엇을 가정했는지 밝힙니다.

## 도구

`syzygy tools`는 모델이 쓸 수 있는 도구와 현재 설정에서 승인이 필요한지를 표시합니다.

| 묶음 | 도구 |
| --- | --- |
| 파일 | `read_file`, `list_files`, `search_files`, `write_file`, `edit_file` |
| 명령 | `shell`, `current_time` |
| 웹 | `web_search`, `web_fetch` |
| 사용자 | `ask_user` |
| 기억과 기록 | `memory_save`, `memory_tidy`, `memory_search`, `memory_forget`, `session_search` |
| 스킬 | `skill_view`, `skill_run`, `skill_propose` |
| 하위 에이전트 | `delegate` |
| 예약 | `schedule_create`, `schedule_list`, `schedule_cancel` |

`:rules`에서 `:match` 없이 거부한 도구는 모델에게 보이지 않습니다.

- `web_search`는 대화 중인 공급자의 검색 기능을 별도 요청으로 사용하므로 구독 사용량을 소모합니다.
- `web_fetch`는 공개된 웹 페이지를 텍스트로 읽습니다. 이 컴퓨터나 사설 네트워크의 주소, PDF 같은 파일은 읽지 않습니다. 사용자가 적었거나 검색에서 나온 주소는 바로 열고, 다른 주소는 승인을 받습니다. 대화 내용이 주소에 실려 밖으로 나가는 것을 막기 위해서입니다.

## 권한과 승인

| 작업 | `:ask` (기본) | `:auto` | `:read-only` |
| --- | --- | --- | --- |
| 파일 읽기, 검색, 웹, 시각 조회 | 실행 | 실행 | 실행 |
| 기억 저장, 스킬 초안 | 실행 | 실행 | 거부 |
| 파일 쓰기와 수정 | 승인 | 실행 | 거부 |
| 셸 명령, MCP 도구, 예약 등록과 취소, 기억 삭제 | 승인 | 승인 | 거부 |

파일, 명령 출력, 웹 페이지처럼 외부 내용을 읽은 세션에서는 기억 저장과 스킬 초안도 승인을 받습니다. 외부 내용에 섞인 지시가 이후 세션까지 남는 것을 막기 위해서입니다.

다음 규칙은 모드와 관계없이 적용됩니다.

- 작업 폴더 밖의 파일, `.env`나 키 파일을 읽을 때와 `AGENTS.md`, `.agents`, `.git`, 셸 설정을 바꿀 때 승인을 받습니다.
- 사용자가 직접 적은 기억을 모델이 바꾸거나 지울 때 승인을 받습니다.
- Syzygy의 데이터 폴더는 파일 도구로 읽거나 쓸 수 없습니다.
- `rm -rf /`처럼 복구할 수 없는 명령은 허용 규칙이 있어도 거부합니다.
- 승인할 사람이 없으면 실행하지 않습니다. 예약 작업은 멈추고 기다립니다.

### 셸 명령 샌드박스

macOS에서는 승인한 셸 명령도 샌드박스 안에서 실행합니다.

- 쓰기는 작업 폴더와 임시 폴더에서만 됩니다. Git 설정과 훅, `AGENTS.md`나 `.agents` 같은 지침 파일은 작업 폴더 안에 있어도 바꿀 수 없습니다.
- 네트워크, 다른 프로그램 제어, `~/.ssh`나 키체인 같은 인증 정보 읽기를 막습니다.
- 샌드박스에서 할 수 없는 명령이면 모델이 밖에서 실행하겠다고 요청합니다. 이 요청은 허용 규칙이나 `:auto` 모드와 관계없이 매번 승인을 받습니다.

`git push`나 패키지 설치는 기본 설정에서 막힙니다. 자주 쓴다면 아래 `:sandbox` 설정으로 네트워크나 쓰기 폴더를 열 수 있습니다.

## 설정

설정과 데이터는 `~/.syzygy`에 저장하며 소유자만 접근할 수 있습니다. 위치는 `SYZYGY_HOME`으로 바꿀 수 있습니다. `config.edn`은 필요한 값만 적습니다. 잘못된 항목이 있으면 무시하지 않고 오류로 알립니다.

```clojure
{:provider "claude"
 :mode :ask
 ;; 여러 규칙이 맞으면 거부, 승인, 허용 순으로 엄격한 쪽을 따릅니다.
 :rules [{:tool "shell" :match "git status*" :action :allow}
         {:tool "shell" :match "git push*" :action :deny}]
 :providers {"claude" {:model "sonnet"}}
 :mcp {"files" {:command ["npx" "-y" "@modelcontextprotocol/server-filesystem" "/path/to/dir"]
                :env {}}}
 ;; :network는 :none(기본), :local(이 컴퓨터만), :all 중 하나입니다. :enabled false로 끌 수 있습니다.
 :sandbox {:network :none :write ["~/.m2"]}
 ;; 로그인할 때 데몬을 자동으로 시작합니다. 기본값은 false입니다.
 :daemon {:autostart true}
 ;; 스킬과 에이전트를 찾을 폴더입니다. 기본값은 [".agents"]이고 []로 끕니다.
 :discover [".agents" ".claude"]
 ;; 기억의 글자 수 한도와 정리 주기입니다. 아래는 기본값입니다.
 :memory {:preference-chars 2000 :project-chars 3000 :tidy true :tidy-days 7}
 ;; 오래된 세션과 워크트리를 삭제합니다. 아래는 기본값입니다.
 :cleanup {:enabled true :days 30}
 :limits {:max-steps 30 :max-children 3}}
```

셸 허용 규칙은 명령 하나에만 적용합니다. `git status; rm x`처럼 `;`, `|`, `&&`, 리다이렉션이 들어가면 허용 규칙과 맞지 않는 것으로 봅니다.

프로젝트 지침은 `.syzygy.md`, `AGENTS.md`, `CLAUDE.md` 순으로 처음 찾은 파일 하나를 읽습니다. `~/.syzygy/persona.md`를 만들면 기본 성격과 말투를 바꿀 수 있습니다.

## 기억

모델은 오래 쓸 만한 선호와 프로젝트 정보를 저장합니다. 선호는 모든 곳에서, 프로젝트 정보는 같은 Git 저장소 안에서만 쓰입니다. 각 기억에는 저장한 세션이 출처로 남습니다.

기억이 쌓이기만 하지 않도록 저장할 때와 그 뒤에 모두 관리합니다.

- 선호는 2,000자, 프로젝트 정보는 저장소마다 3,000자까지입니다. 가득 차면 기존 기억을 합치거나 줄여야 새로 저장할 수 있습니다.
- 모델이 저장하려는 내용이 이미 있는 기억과 거의 같거나, "오늘", "어제"처럼 시점에 묶이거나, 커밋 해시가 들어 있거나, 네 줄을 넘으면 거절합니다. 한 차례에 세 개까지만 저장합니다. 사용자가 직접 추가할 때는 이 제한이 없습니다.
- 기억이 늘어나면 7일에 한 번까지 모델이 중복을 합치고 낡은 것을 뺍니다. 데몬이 쉬고 있을 때나 대화를 시작할 때 실행하며 구독 사용량을 조금 씁니다. 사용자가 적은 기억은 승인 없이 바꾸지 않습니다.
- 정리하면서 바뀌거나 빠진 기억은 `history`에 남아 되돌릴 수 있고, 자동 정리 기간이 지나면 완전히 삭제됩니다.

```sh
syzygy memory list
syzygy memory search 답변
syzygy memory add "간결한 답변을 선호한다"
syzygy memory edit m_900059134159 "자세한 답변을 선호한다"
syzygy memory delete m_900059134159
syzygy memory tidy                     # 지금 정리 (모델 사용)
syzygy memory history
syzygy memory restore m_6528b22edc03
```

`delete`로 삭제한 기억은 이전 버전까지 바로 사라지고, 열려 있는 대화에도 다음 메시지부터 들어가지 않습니다. 이미 오간 대화 본문은 그대로이므로 지우려면 `session delete`를 사용합니다. 비밀번호나 토큰으로 보이는 내용은 저장하지 않습니다.

## 스킬과 에이전트

`.agents` 폴더에 둔 스킬과 하위 에이전트를 자동으로 찾습니다. 작업 폴더에서 저장소 루트까지 올라가며 찾은 뒤 홈 폴더를 봅니다. 이름이 같으면 Syzygy에서 승인한 스킬, 가까운 프로젝트 폴더, 홈 폴더 순으로 하나만 씁니다.

```text
.agents/skills/review/SKILL.md     # Agent Skills 형식
.agents/agents/reviewer.md         # 이름, 설명, 쓸 도구와 지침
```

대화에서 `/이름`으로 부릅니다. `run`과 예약 작업에서도 같습니다. 설명을 보고 모델이 스스로 고르기도 합니다.

```text
> /skills                          # 쓸 수 있는 목록
> /review src/app.py               # 스킬의 지침을 메시지에 붙임
> /reviewer 이번 변경을 봐 줘         # 하위 에이전트에 맡김
```

둘의 이름이 같으면 `/skill:이름`이나 `/agent:이름`으로 구분합니다. 에이전트 파일의 `tools`에는 `read_file` 같은 Syzygy 이름과 `Read`, `Grep`, `Bash` 같은 Claude Code 이름을 모두 쓸 수 있습니다.

프로젝트의 스킬과 에이전트는 `AGENTS.md`처럼 묻지 않고 읽으므로 신뢰할 수 있는 저장소에서만 여세요. 이 파일들은 도구를 줄일 수만 있고 승인 규칙을 넓힐 수는 없습니다. `allowed-tools`는 무시합니다. 인젝션으로 보이는 내용이 있으면 읽지 않고 알립니다.

### Syzygy가 관리하는 스킬

끝난 작업에서 만든 스킬은 `SKILL.md`와 선택적인 Clojure 스크립트로 되어 있고 버전별로 보관합니다. 초안은 사용자가 승인해야 쓰입니다. 승인 뒤 파일이 바뀌면 다시 승인할 때까지 실행하지 않습니다.

```sh
syzygy skill draft s_7f6be324586f      # 끝난 작업에서 초안 생성 (모델 사용)
syzygy skill show weekly-report 1
syzygy skill approve weekly-report 1
syzygy skill improve weekly-report     # 실행 결과를 바탕으로 수정안 생성 (모델 사용)
syzygy skill rollback weekly-report
```

스크립트는 [SCI](https://github.com/babashka/sci)로 별도 JVM에서 실행합니다. 파일, 네트워크, Java 클래스에 직접 접근할 수 없고 스킬에 적힌 도구만 같은 승인 규칙에 따라 호출합니다. 힙 128MB, 도구 호출 50회, 계산 시간 30초로 제한합니다.

## 예약 작업과 데몬

예약 작업은 데몬이 실행 중일 때만 동작합니다. 데몬은 터미널을 닫아도 유지됩니다.

```sh
syzygy daemon start
syzygy daemon autostart on     # 로그인할 때 자동 시작, 끄려면 off
syzygy job add claude --schedule "0 9 * * mon-fri" --zone Asia/Seoul "오늘 할 일을 요약해 줘"
syzygy job runs j_0a33b3b9abe3
syzygy approvals
syzygy approve c_6d1d767853e9
```

`autostart`는 `config.edn`의 `:daemon {:autostart true}`를 바꾸고 `~/Library/LaunchAgents`에 등록합니다. 다음 로그인부터 적용되며 지금 실행 중인 데몬에는 영향이 없습니다. 파일을 직접 고쳤다면 켤 때는 데몬을 다시 시작해야 하고, 끌 때는 다음 로그인에 등록이 해제됩니다. macOS만 지원합니다.

일정은 `in 30m`, `at 2026-12-27T09:00`, `every 2h`, cron 다섯 자리로 적습니다. 같은 회차는 데몬을 재시작해도 한 번만 실행합니다. 꺼져 있던 동안 놓친 회차는 한 번으로 합쳐 실행하고, 24시간이 지난 것은 건너뜁니다. `--retries`는 네트워크 오류처럼 일시적인 실패이면서 바뀐 것이 없을 때만 적용합니다.

## 하위 에이전트와 MCP

모델은 독립적인 작업을 하위 에이전트에 나눠 맡길 수 있습니다. 각 하위 에이전트는 별도 세션에서 최대 3개까지 동시에 실행되며 상위 대화는 볼 수 없습니다. 다시 위임하거나 기억, 스킬, 예약을 바꾸거나 사용자에게 질문할 수도 없습니다. 상위 작업을 취소하면 함께 멈춥니다.

MCP 서버는 표준 입출력 방식만 지원합니다. 도구는 `mcp__서버__도구` 이름으로 등록되고 기본적으로 매번 승인을 받습니다. 서버에는 `PATH`와 `HOME` 같은 기본 환경 변수만 전달하므로 토큰이 필요하면 `:env`에 적습니다.

## 워크트리

`--worktree`를 붙이면 별도의 Git 워크트리에서 작업해 지금 열어 둔 파일을 건드리지 않습니다. 하위 에이전트도 파일을 고칠 때 각자 워크트리를 쓸 수 있습니다.

```sh
syzygy run claude --worktree "calc.py의 버그를 고쳐 줘"
syzygy worktree list
syzygy worktree remove 7581a8fca068    # 변경이 남아 있으면 --force 필요
```

워크트리는 `~/.syzygy-worktrees`에 현재 커밋에서 만들고 브랜치 이름은 `syzygy/ID`입니다. 커밋하지 않은 변경은 들어가지 않습니다. 작업이 끝났을 때 남길 것이 없으면 브랜치까지 바로 지우고, 변경이나 병합하지 않은 커밋이 있으면 남겨 두고 위치를 알립니다. `.gitignore`에 해당하는 파일은 남길 것으로 보지 않으므로 함께 지워집니다.

## 자동 정리

30일 동안 쓰지 않은 세션과 워크트리는 하루 한 번 자동으로 삭제합니다. 데몬이 실행 중이거나 대화를 시작할 때 확인하며, 처음 실행한 날에는 삭제하지 않습니다.

```sh
syzygy cleanup preview                 # 지울 대상만 표시
syzygy cleanup                         # 지금 정리
syzygy cleanup days 14                 # 기간 변경
syzygy cleanup off                     # 끄기, 켜려면 on
syzygy session keep s_7f6be324586f     # 이 세션은 삭제하지 않음, 취소는 unkeep
```

- 세션을 지우면 메시지, 도구 실행 이력, 이벤트, 검색 색인, 하위 에이전트의 세션, 워크트리와 브랜치를 함께 지웁니다. 그 뒤 데이터베이스를 다시 써서 파일 안에도 내용이 남지 않게 합니다.
- 같은 기간이 지난 예약 실행 기록, 끝난 예약 작업, 바뀌기 전의 기억, 거절한 스킬 초안, 데몬 로그도 지웁니다.
- 진행 이벤트는 화면 표시와 재연결에만 쓰므로 세션이 남아 있거나 자동 정리를 꺼도 30일 뒤 지웁니다. 기간은 `:event-retention-days`로 바꿉니다.
- 승인이나 답을 기다리는 세션과 잃을 변경이 있는 워크트리의 세션은 남깁니다. 기억, 승인한 스킬, 활성 예약 작업은 삭제 대상이 아닙니다.
- 파일 시스템 스냅샷이나 Time Machine 백업에 이미 들어간 내용은 지울 수 없습니다.

## 다른 클라이언트

데몬은 `127.0.0.1`에서 JSON-RPC 2.0(`POST /rpc`)과 SSE(`GET /events`)를 제공합니다. 모든 요청에 토큰이 필요하고 권한은 조회용 `read`와 조작용 `control`로 나뉩니다. 다시 연결할 때 `Last-Event-ID`를 보내면 놓친 이벤트를 순서대로 받습니다.

```sh
syzygy client add my-app --scope read   # 토큰은 한 번만 표시
syzygy attach s_7f6be324586f            # 이 인터페이스를 쓰는 터미널 클라이언트
```

## 도구 없이 한 번만 묻기

`ask`는 세션을 남기지 않고 요청 하나를 그대로 전달합니다. 선택한 공급자의 사용량을 소모할 수 있습니다. 한 줄은 인자로 전달하고, 여러 줄은 `-`로 표준 입력에서 읽습니다.

```sh
syzygy ask claude "Clojure의 atom을 한 문장으로 설명해 줘."
syzygy ask codex "순수 함수의 예시를 보여 줘."
printf '다음 문장을 영어로 번역해 줘.\n오늘은 날씨가 맑다.\n' | syzygy ask copilot -
```

Syzygy는 별도의 API 키나 로그인 토큰을 저장하지 않습니다. 자식 프로세스에서 주요 API 키 및 외부 모델 설정 환경 변수를 제외합니다. Claude Code와 Codex는 계정 로그인 여부를 확인할 수 없으면 요청을 중단합니다. Copilot은 `--model auto`를 사용합니다. 실제 이용 한도와 추가 사용료는 각 계정의 설정에 따릅니다.

프롬프트는 각 CLI의 표준 입력으로 전달합니다. [Claude Code](https://code.claude.com/docs/en/headless)는 기본 도구를 끄고, [Codex](https://developers.openai.com/codex/noninteractive/)는 읽기 전용 샌드박스로 실행합니다. [Copilot](https://docs.github.com/en/copilot/how-tos/copilot-cli/automate-copilot-cli/run-cli-programmatically)은 셸과 파일 쓰기를 거부합니다. Copilot은 대화를 항상 `~/.copilot`에 기록하므로 Syzygy는 호출마다 임시 폴더를 기록 위치로 지정하고 끝나면 지웁니다. 로그인 정보는 그대로 사용합니다.

## 확인한 범위

`syzygy verify`는 공급자마다 짧은 실제 요청을 보내고 버전, 로그인 방식, 성공 여부만 기록합니다. 2026-12-26 결과입니다.

| 공급자 | 버전 | 일반 응답 | 도구 요청 |
| --- | --- | --- | --- |
| Claude Code | 2.1.357 | 성공 | 성공 |
| Codex | 0.171.0 | 성공 | 성공 |
| GitHub Copilot | 1.0.129 | 성공 | 지원하지 않음 |

알아 둘 한계는 다음과 같습니다.

- 샌드박스는 실행 중인 명령만 제한합니다. 명령이 만든 스크립트를 나중에 직접 실행하면 제한이 없습니다. 같은 사용자가 실행한 다른 프로세스의 환경 변수를 읽는 것도 macOS에서는 막을 수 없습니다.
- macOS가 아니면 샌드박스가 없어 셸 명령마다 승인을 받습니다. MCP 서버는 샌드박스 밖에서 실행됩니다.
- 위험한 명령 차단과 프롬프트 인젝션 검사는 알려진 형태만 찾습니다.
- `kill -9`처럼 강제로 종료하면 이미 시작한 셸 명령은 계속 실행될 수 있습니다.
- 로그인 만료, 사용량 한도, 네트워크 오류의 구분은 모의 응답으로만 확인했습니다. CLI의 오류 문구가 바뀌면 일반 오류로 표시될 수 있습니다.
- MCP는 테스트용 서버로만 확인했습니다. HTTP 방식은 지원하지 않습니다.
- `web_fetch`는 JavaScript를 실행하지 않으므로 화면을 스크립트로 그리는 페이지는 내용이 비어 보일 수 있습니다.
- 기억의 중복과 시점 검사는 문장의 형태만 봅니다. 중요한 내용인지는 모델이 판단합니다.
- 자동 시작은 launchd에 직접 등록해 확인했으며 실제로 재부팅해 보지는 않았습니다.
- 직접 사용해 본 환경은 macOS(arm64)뿐입니다. 다른 플랫폼은 릴리스 과정의 자동 테스트로만 확인합니다.

## 실행 파일 지정

`SYZYGY_CLAUDE_BIN`, `SYZYGY_CODEX_BIN`, `SYZYGY_COPILOT_BIN`으로 실행 파일 경로를 지정할 수 있습니다. 기본값은 `PATH`에서 찾고, 없으면 공식 설치 스크립트가 쓰는 `~/.local/bin`에서 찾습니다. `PATH`에 오래된 Copilot CLI가 있다면 아래 방법으로 Syzygy 전용 버전을 설치할 수 있습니다. 이 버전을 `PATH`보다 먼저 사용합니다.

```sh
npm install --prefix "$HOME/.local/share/syzygy/copilot" \
  --ignore-scripts --no-save --no-package-lock @github/copilot@1.0.129
syzygy doctor copilot
```

## 개발

소스에서 실행하려면 JDK 21 이상과 [Clojure CLI](https://clojure.org/guides/install_clojure)가 필요합니다. 저장소의 `bin/syzygy`를 `~/.local/bin` 같은 곳에 심볼릭 링크로 연결해도 됩니다.

```sh
./bin/syzygy --help
clojure -M:test
clojure -M:test syzygy.agent-test syzygy.policy-test
clojure -T:build uber
java -jar target/syzygy.jar doctor
```

테스트는 공급자 응답을 모의하고 임시 폴더를 사용하므로 로그인이나 구독이 필요 없습니다. JAR에는 Clojure와 라이브러리가 포함되며 실행 시 Java가 필요합니다.

`git tag -a v0.1.0`으로 만든 태그를 푸시하면 GitHub Actions가 플랫폼마다 Java를 포함한 압축 파일을 만듭니다. 그 파일로 전체 테스트와 설치, 삭제를 확인한 뒤 체크섬과 `install.sh`를 함께 릴리스로 올립니다. 버전 번호는 태그 이름에서, 릴리스 본문은 태그 메시지에서 가져옵니다. 같은 파일을 직접 만들려면 JDK 25 이상에서 다음을 실행합니다.

```sh
clojure -T:build release :version '"0.1.0"'
```

| 네임스페이스 | 역할 |
| --- | --- |
| `cli`, `commands`, `chat`, `render` | 명령 해석, 대화 화면, 출력 |
| `provider`, `connect`, `process` | 로그인 검사, 공급자 연결, 하위 프로세스 실행과 종료 |
| `model` | 공급자별 요청 구성, 응답 해석, 오류 분류 |
| `agent`, `delegate`, `question` | 실행 루프, 승인 처리, 하위 에이전트, 사용자에게 질문 |
| `prompt`, `compact`, `guard` | 프롬프트 구성, 문맥 압축, 인젝션과 비밀 정보 검사 |
| `tool`, `tools`, `web`, `policy`, `schema`, `sandbox` | 도구 정의, 기본 도구, 웹 검색과 읽기, 권한 판단, 인자 검사, 셸 명령 격리 |
| `db`, `store`, `search` | SQLite, 세션과 이벤트, 한국어 부분 검색 |
| `memory`, `memory-tools` | 기억의 한도, 보관과 복원, 저장과 정리 도구 |
| `skill`, `skill-tools`, `script`, `script-host` | 스킬 버전 관리, 스크립트 격리 실행 |
| `discover`, `frontmatter`, `invoke` | `.agents`의 스킬과 에이전트 찾기, `/이름` 호출 |
| `worktree`, `cleanup` | 워크트리, 오래된 데이터 삭제 |
| `schedule`, `daemon`, `autostart` | 일정 계산, 회차 기록, 백그라운드 실행, 로그인 시 시작 |
| `mcp`, `server`, `attach` | MCP 연결, 클라이언트 인터페이스 |
| `home`, `runtime`, `cancel`, `verify`, `util` | 설정과 파일, 구성 요소 조립, 취소, 실제 요청 검증, 공용 함수 |

[BSD 3-Clause License](LICENSE)
