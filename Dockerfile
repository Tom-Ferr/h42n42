FROM ocaml/opam:debian-ocaml-5.2

RUN sudo apt update
RUN sudo apt install nodejs npm -y
RUN sudo apt install zlib1g-dev -y
RUN sudo apt install libgmp-dev -y
RUN sudo apt install pkg-config -y
RUN sudo apt install libsqlite3-dev -y

ENV OPAMSOLVERTIMEOUT=500
RUN opam update
RUN opam upgrade
RUN opam install -y ocsigen-start ocsipersist-sqlite-config

WORKDIR ./app
COPY ./src .

RUN /bin/bash -c 'eval $(opam env) && make'

EXPOSE 8080

CMD ["make", "test.byte"]


# docker run -it --rm -v ./src:/home/opam/app -p 8080:8080 o2
# eliom-distillery -name simple_client -template basic.ppx -y