BLT = ./.built
IMG = o2
CTN = my_o2


build: ${BLT}

${BLT}:
	docker build -t ${IMG} .
	@touch ${BLT}

nodaemon: build
	@if [ -n "$$(docker ps -q -f name=^${CTN}$$)" ]; then \
		echo "${CTN} is already running in the background."; \
	else \
		docker run --name ${CTN} -it --rm -p 8080:8080 ${IMG};\
	fi

run: build
	@if [ -n "$$(docker ps -q -f name=^${CTN}$$)" ]; then \
		echo "${CTN} is already running in the background."; \
	else \
		docker run -d --name ${CTN} -it --rm -p 8080:8080 ${IMG} > /dev/null 2>&1;\
		echo RUNNING... in background @ localhost:8080;\
	fi
	@open "http://localhost:8080" > /dev/null 2>&1;

clean: stop
	@if [ -n "$$(docker images -q ${IMG}:latest)" ]; then \
		docker rmi ${IMG} > /dev/null 2>&1; \
		echo "Image removed."; \
	else \
		echo "Image ${IMG} not found — nothing to clean."; \
	fi
	rm -fr ${BLT}; \

re: clean build

rerun: re run

fclean: clean
	docker system prune -f --filter label=^${CTN}$$

stop:
	@if [ -n "$$(docker ps -q -f name=^${CTN}$$)" ]; then \
		echo "Stopping container ${CTN}..."; \
		docker stop ${CTN} > /dev/null 2>&1; \
		echo "${CTN} Stopped"; \
	else \
		echo "No running container named ${CTN}"; \
	fi

.PHONY: build run nodaemon clean re rerun fclean stop