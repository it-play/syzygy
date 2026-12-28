# Syzygy

Claude Code, Codex, GitHub Copilot의 구독 계정으로 쓰는 개인용 AI 에이전트입니다. 대화와 기억은 내 컴퓨터에 저장하고, 파일을 고치거나 명령을 실행할 때는 먼저 물어봅니다.

## 설치

macOS와 Linux를 지원합니다.

```sh
curl -fsSL https://github.com/it-play/syzygy/releases/latest/download/install.sh | sh
syzygy
```

처음 실행하면 사용할 AI를 고르고 로그인한 뒤 바로 대화를 시작합니다.

## 사용법

| 명령 | 설명 |
| --- | --- |
| `syzygy` | 대화 열기 |
| `syzygy --resume ID` | 지난 대화 이어가기 |
| `syzygy run "할 일"` | 작업 하나 맡기기 |
| `syzygy session list` | 지난 대화 보기 |
| `syzygy connect` | AI 추가하거나 바꾸기 |
| `syzygy memory list` | 기억한 내용 보기 |
| `syzygy --help` | 전체 명령 보기 |

- 대화 중에 `/`를 입력하면 쓸 수 있는 명령이 나옵니다. `Esc`는 진행 중인 작업을 멈춥니다.
- `.agents` 폴더에 둔 스킬과 에이전트는 `/이름`으로 부릅니다.
- GitHub Copilot은 대화만 할 수 있고 파일이나 명령은 다루지 못합니다.
- 30일 동안 쓰지 않은 대화는 자동으로 삭제됩니다. `syzygy cleanup off`로 끌 수 있습니다.

## 업데이트와 삭제

설치 명령을 다시 실행하면 최신 버전으로 업데이트됩니다. 삭제하려면 다음을 실행합니다.

```sh
curl -fsSL https://github.com/it-play/syzygy/releases/latest/download/install.sh | sh -s -- --uninstall
```

대화와 설정은 `~/.syzygy`에 남습니다. 필요 없으면 이 폴더도 지우세요.

## 라이선스

[BSD 3-Clause License](LICENSE)
