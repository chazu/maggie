# A job queue

Clients post expressions over HTTP; a pool of workers evaluates them.

```bash
cd examples/jobqueue
mag -m JobQueue::Main.start -- 8080
curl -d '(1 to: 100) inject: 0 into: [:a :b | a + b]' localhost:8080/jobs
curl 'localhost:8080/jobs/1?wait=1000'
```

- `Queue` holds a limited number of jobs and turns the rest away.
- `Worker` evaluates a job in a sandbox, for at most a second.
- `Service` supervises the workers and the HTTP server. Post the job `crash` to
  kill a worker: another one takes its place, and the job is tried twice more.
- `Soak` starts a service, uses it from 16 clients at once and checks every
  answer: `mag test` for two seconds, `mag -m JobQueue::Soak.start -- 3600` for an
  hour.
