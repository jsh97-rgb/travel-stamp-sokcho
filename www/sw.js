// 최소 서비스 워커: 홈 화면 설치(PWA) 조건을 만족시키기 위한 용도입니다.
// Shiny는 서버와 실시간으로 통신하므로 오프라인 캐시는 하지 않고 요청을 그대로 통과시킵니다.
self.addEventListener("install", () => self.skipWaiting());
self.addEventListener("activate", (e) => e.waitUntil(self.clients.claim()));
self.addEventListener("fetch", () => {});
