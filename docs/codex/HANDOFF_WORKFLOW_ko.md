# SR-MA Web Platform — ChatGPT PM ↔ VS Code Codex 운영 안내

## 역할
- 현재 ChatGPT 프로젝트: 제품 정책, SR-MA 방법론, Human Finalization Governance, 요구/승인 결정. 코드를 매번 업로드하지 않음.
- VS Code Codex (Local): 로컬 Git Repository 실물 탐색, 수정, 범위 제한 테스트, Diff 검토, 짧은 작업 보고.
- Work: 다중 외부 사이트·앱 작업에 특별히 필요할 때만 사용. 현재 R/Shiny 개발에서는 기본 경로가 아님.

## 기준 상태
- 사용자 보고: `checkpoint/rc28-25-9bcd-6-3-10` Commit/Push PASS.
- 사용자 보고: Version 47 DOCX 다운로드, 저장된 Scientific QC 20건 조회, Auto-Linker 화면/AI 무재호출 PASS.
- 이 보고는 운영 기능 검증이며, 완성된 canonical auto-link 전수 검증을 의미하지 않음.
- 아직 실제 Git 안정 태그는 사용자 PC에서 생성·Push해야 함. 태그 생성 전에 HEAD와 upstream이 일치하는지 확인.

## Stable 태그 고정 후 시작
1. 프로젝트 루트에서 Stable 태그 생성 및 Push (PM 채팅에서 제공한 검사형 PowerShell 명령 사용).
2. 새 Feature 브랜치에서 시작. 예: `feature/rc28-25-9bcd-6-3-11`.
3. 이 패키지의 `AGENTS.md`는 Repository 루트에, `docs/codex/RC28_25_9BCD_6_3_11_TASK.md`는 동일 상대경로에 복사. 기존 파일이 있으면 덮어쓰지 말고 Diff를 확인.
4. VS Code의 Codex 확장 기능을 사용하여 **로컬 작업공간의 바로 그 Repository**를 열고, 아래 첫 메시지를 보냄.
5. 범위 제한 구현 및 테스트 결과만 ChatGPT 프로젝트 PM 채팅에 보고. 승인 후 별도 Commit/Push.

## Codex에 처음 보낼 메시지

```text
현재 작업공간의 AGENTS.md와 docs/codex/RC28_25_9BCD_6_3_11_TASK.md를 읽고, RC28.25.9BCD.6.3.11을 진행해줘.
먼저 실제 Git 상태와 Canonical/QC Registry 계약을 확인하고, 기존 구현을 최대한 재사용해서 필요한 부분만 수정해줘.
과거의 채팅에서 추정한 함수나 저장구조를 가정하지 마. Human Finalized 결정, 승인된 출처·버전·해시, 기존 BLOCKED QC와 DOCX를 보존해야 해.
AI API 호출, 전체 SR-MA 재실행, 불필요한 package 설치, Git commit/push, 데이터베이스 변경은 하지 마.
가능한 최소 범위의 테스트만 실행하고, 완료 후 한국어로 변경 파일·검증 결과·정말로 연구자 판단이 필요한 사항만 보고해줘.
```

## 비용 최소화 습관
- 한 번에 한 Task와 하나의 Codex 대화, 구체적 파일 범위. 지나친 자율 반복/전체 Repository 재분석을 요청하지 않음.
- 우선 저장된 QC/fixtures를 테스트; 실제 OpenAI API는 호출하지 않음.
- PM 채팅에 긴 파일·로그 전부 붙이지 않고 5~10줄 요약 + 실패한 경우 그 부분만 공유.
- ChatGPT의 프로젝트 정책을 Codex에 자동 동기화된 것으로 가정하지 않음. `AGENTS.md`와 Task 파일이 로컬 인계 근거.

## 복원 전략
- Stable 태그의 커밋은 바꾸지 않음. 개발은 반드시 별도 Feature 브랜치에서 수행.
- 기존 수정/추적 안 된 파일이 있으면 확인 후 전환. `git reset --hard`/`git clean` 금지.
- 기능 검증이 끝나지 않으면 Stable Tag를 올리지 말고 Checkpoint로 유지.
